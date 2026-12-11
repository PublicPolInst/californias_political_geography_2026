################################################################################
# California's Political Geography 2026 -- replication files
# 03_place_id_merge.R
#
# PURPOSE
#   Builds the crosswalks that assign ZIP codes, Census PUMAs, and voting
#   precincts to the report's 46 "places" (counties, groups of small counties,
#   and subdivisions of large counties; see Figure A1 in the Technical
#   Appendix). The 46 places are grouped into 8 regions for the multilevel
#   model.
#
#   The places are defined by a file that assigns every 2020 Census block group
#   to a place. Everything else is linked to places through 2020 Census blocks:
#
#        block group -> place                  (PPIC place definitions)
#        block -> ZIP Code Tabulation Area     (Census relationship file)
#        block -> PUMA, via the block's tract  (Census relationship file)
#        block -> precinct                     (Statewide Database)
#
#   Each ZIP code / PUMA / precinct is then assigned to the place that contains
#   the largest number of its blocks.
#
# INPUT (public)
#   data/public/places/2020block_ca_lean2_join/2020block_ca_lean2_join.dbf
#       Attribute table of the place shapefile: one row per 2020 block group,
#       with the place ID in `geo_new3_G` (0 = not assigned to a place).
#   data/public/places/region_to_place.csv
#       The region (1-8) that each place belongs to.
#   data/public/census/tab2010_tab2020_st06_ca.txt
#       Census 2010-to-2020 block relationship file for California. Used here
#       only as a complete list of California's 2020 blocks.
#   data/public/census/tab20_zcta520_tabblock20_ca.txt
#       Census 2020 ZCTA-to-block relationship file, California blocks only (the
#       rows of the national file tab20_zcta520_tabblock20_natl.txt whose block
#       ID begins with state FIPS code 06; see the README).
#   data/public/census/2020_Census_Tract_to_2020_PUMA.txt
#       Census 2020 tract-to-PUMA relationship file.
#   data/public/statewide_database/state_g22_sr_blk_map.csv
#   data/public/statewide_database/state_p24_sr_blk_map.csv
#   data/public/statewide_database/state_g24_sr_blk_map.csv
#       Statewide Database conversion files between 2020 blocks and the
#       precincts ("SR precincts") used to report results for the 2022 general,
#       2024 primary, and 2024 general elections.
#
# OUTPUT
#   data/derived/crosswalks/zip_to_place.csv          ZIP code -> place, region
#   data/derived/crosswalks/puma_to_place.csv         PUMA     -> place, region
#   data/derived/crosswalks/srprec_g22_to_place.csv   precinct -> place, region
#   data/derived/crosswalks/srprec_p24_to_place.csv
#   data/derived/crosswalks/srprec_g24_to_place.csv
#
# USED BY
#   04_level2_formatting.R  (precincts and PUMAs -> places)
#   05_model_runs.R         (survey respondents' ZIP codes -> places)
#   07_model_predictions.R  (Census PUMAs -> places)
#   08_model_validations.R  (survey respondents' ZIP codes -> places)
#
# WHERE THIS SHOWS UP IN THE REPORT
#   The definition of the 46 places described in "Defining political geography"
#   in the main report and mapped in Figure A1 of the Technical Appendix.
#
# HOW TO RUN
#   Run from the root of the replication folder:  Rscript syntax/03_place_id_merge.R
################################################################################

library(tidyverse)
library(foreign)

dir_public  <- "data/public"
dir_derived <- "data/derived/crosswalks"

################################################
## 1. Link every 2020 block to a place, a ZIP ##
##    code, a PUMA, and a precinct            ##
################################################

# Block groups -> places. GEOID is the 12-digit block group ID.
bg_place <- read.dbf(file.path(dir_public, "places", "2020block_ca_lean2_join",
                               "2020block_ca_lean2_join.dbf"), as.is = TRUE) %>%
  filter(geo_new3_G > 0) %>%
  distinct(GEOID, geo_new3_G)

# Every 2020 block in California. A block's 15-digit ID begins with the 12-digit
# ID of its block group, which gives the block its place. Blocks in a block
# group with no place keep a missing place ID.
blocks <- read_delim(file.path(dir_public, "census", "tab2010_tab2020_st06_ca.txt"),
                     delim = "|", col_types = cols(.default = col_character())) %>%
  distinct(STATE_2020, COUNTY_2020, TRACT_2020, BLK_2020) %>%
  mutate(block = paste0(STATE_2020, COUNTY_2020, TRACT_2020, BLK_2020),
         GEOID = str_sub(block, 1, 12)) %>%
  left_join(bg_place, by = "GEOID")

# Blocks -> ZIP Code Tabulation Areas (ZCTAs). Blocks outside any ZCTA are
# dropped from this file and so get a missing ZCTA below.
zcta <- read_delim(file.path(dir_public, "census", "tab20_zcta520_tabblock20_ca.txt"),
                   delim = "|",
                   col_types = cols_only(GEOID_TABBLOCK_20 = col_character(),
                                         GEOID_ZCTA5_20    = col_character())) %>%
  filter(!is.na(GEOID_ZCTA5_20))

# Tracts -> PUMAs
puma <- read_csv(file.path(dir_public, "census", "2020_Census_Tract_to_2020_PUMA.txt"),
                 col_types = cols(.default = col_character()))

cw <- blocks %>%
  left_join(zcta, by = c("block" = "GEOID_TABBLOCK_20")) %>%
  left_join(puma, by = c("STATE_2020" = "STATEFP", "COUNTY_2020" = "COUNTYFP",
                         "TRACT_2020" = "TRACTCE")) %>%
  dplyr::rename(zcta = GEOID_ZCTA5_20, puma = PUMA5CE)

# Blocks -> precincts. The Statewide Database files have one row for each
# block-precinct overlap; PCTBLK is the percent of the block's registered voters
# who are in that precinct. One precinct is kept for each block.
#
# NOTE: the line `block_order = order(-PCTBLK)` is kept exactly as it was run for
# the report. order() returns the positions of the sorted values rather than
# their ranks, so for a block that is split across three or more precincts the
# precinct kept is not always the one with the largest share of the block.
# Blocks that fall in one or two precincts (the great majority) are unaffected.
#
# The precinct ID built here is the 5-digit county FIPS code followed by the
# precinct number padded to 8 digits, which matches the IDs built from the vote
# and registration files in 04_level2_formatting.R.
read_block_precinct_map <- function(file) {
  read_csv(file.path(dir_public, "statewide_database", file),
           col_types = cols_only(BLOCK_KEY  = col_character(),
                                 FIPS       = col_character(),
                                 SRPREC     = col_character(),
                                 SRPREC_KEY = col_character(),
                                 PCTBLK     = col_double())) %>%
    filter(!is.na(SRPREC_KEY)) %>%
    group_by(BLOCK_KEY) %>%
    mutate(block_order = order(-PCTBLK)) %>%
    ungroup() %>%
    filter(block_order == 1) %>%
    mutate(SRPREC = str_replace(SRPREC, "\\.0", ""),
           srprec = paste0(FIPS, str_pad(SRPREC, 8, pad = "0"))) %>%
    dplyr::select(block = BLOCK_KEY, srprec)
}

cw <- cw %>%
  left_join(read_block_precinct_map("state_g22_sr_blk_map.csv") %>%
              dplyr::rename(srprec_g22 = srprec), by = "block") %>%
  left_join(read_block_precinct_map("state_p24_sr_blk_map.csv") %>%
              dplyr::rename(srprec_p24 = srprec), by = "block") %>%
  left_join(read_block_precinct_map("state_g24_sr_blk_map.csv") %>%
              dplyr::rename(srprec_g24 = srprec), by = "block")

#################################################
## 2. Assign each ZIP code, PUMA, and precinct ##
##    to the place with the most of its blocks ##
#################################################

region_to_place <- read_csv(file.path(dir_public, "places", "region_to_place.csv"),
                            col_types = "dd")

# For each unit (a ZIP code, PUMA, or precinct), count its blocks in each place
# and keep the place with the most blocks. If two places tie, both are kept.
# Blocks with no place are counted as a group of their own, so a unit that lies
# mostly outside the 46 places gets a missing place ID; the later scripts drop
# those units.
assign_to_place <- function(unit) {
  cw %>%
    filter(!is.na(.data[[unit]])) %>%
    dplyr::count(.data[[unit]], geo_new3_G, name = "place_n") %>%
    group_by(.data[[unit]]) %>%
    filter(place_n == max(place_n)) %>%
    ungroup() %>%
    dplyr::select(all_of(unit), place_id = geo_new3_G) %>%
    left_join(region_to_place, by = "place_id")
}

write_csv(assign_to_place("zcta"),       file.path(dir_derived, "zip_to_place.csv"))
write_csv(assign_to_place("puma"),       file.path(dir_derived, "puma_to_place.csv"))
write_csv(assign_to_place("srprec_g22"), file.path(dir_derived, "srprec_g22_to_place.csv"))
write_csv(assign_to_place("srprec_p24"), file.path(dir_derived, "srprec_p24_to_place.csv"))
write_csv(assign_to_place("srprec_g24"), file.path(dir_derived, "srprec_g24_to_place.csv"))
