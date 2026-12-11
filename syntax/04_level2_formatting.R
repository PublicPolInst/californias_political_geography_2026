################################################################################
# California's Political Geography 2026 -- replication files
# 04_level2_formatting.R
#
# PURPOSE
#   Builds the place-level ("level 2") file: one row for each of the 46 places,
#   with the official election results, voter registration totals, and Census
#   measures that serve as place-level predictors in the multilevel models.
#
# INPUT (public)
#   data/public/statewide_database/state_g22_sov_data_by_g22_srprec.csv
#       Statement of Vote by precinct, November 2022 general election
#   data/public/statewide_database/state_p24_sov_data_by_p24_srprec.csv
#       Statement of Vote by precinct, March 2024 primary election
#   data/public/statewide_database/state_g24_sov_data_by_g24_srprec.csv
#       Statement of Vote by precinct, November 2024 general election
#   data/public/statewide_database/state_g24_registration_by_g24_srprec.csv
#       Voter registration by precinct, November 2024 general election
#   data/public/ipums/<extract>.xml, <extract>.dat.gz
#       IPUMS USA extract of the 2024 ACS (home values). Not included: see
#       data/public/ipums/README.md for the extract and how to download it.
#   data/derived/census_weights_ca.csv       from 01_cell_weights.R
#   data/derived/crosswalks/*_to_place.csv   from 03_place_id_merge.R
#
# OUTPUT
#   data/derived/level2.csv, with these columns:
#     place_id, region   place (1-46) and region (1-8) identifiers
#     dgvote       Democratic share of the two-party vote for governor, 2022
#     abort_p1     Yes share on Proposition 1 (abortion rights), November 2022
#     pcleeporter  Lee + Porter share of the vote for U.S. Senate among
#                  Democratic candidates, March 2024 primary (see the note in
#                  section 1 on which candidates are in the denominator)
#     dpvote       Democratic share of the two-party vote for president, 2024
#     env_p4       Yes share on Proposition 4 (climate bond), November 2024
#     house_p33    Yes share on Proposition 33 (rent control), November 2024
#     totreg, demreg, repreg   registered voters: total, Democratic, Republican
#     cvap         citizen voting-age population (2024 ACS)
#     regelig, demelig, repelig   the registration totals as shares of cvap
#     home_val_md  median value of owner-occupied homes, in $100,000s (2024 ACS)
#     poor         poverty measure from the 2024 ACS (see the note in section 3)
#
# USED BY
#   05_model_runs.R, 06_model_runs_no_l2_error.R (place-level predictors)
#   07_model_predictions.R (predictors; presidential vote and CVAP for
#   Figures 2 and 3), 08_model_validations.R (CVAP for Figures C1-C10)
#
# WHERE THIS SHOWS UP IN THE REPORT
#   * The "HIERARCHICAL PARAMETERS" covariate in each table of Technical
#     Appendix B. Which predictor goes with which outcome is set in
#     05_model_runs.R.
#   * Figure 2 (2024 presidential vote by place) and Figure 3 (the same map
#     with places sized by citizen voting-age population) use dpvote and cvap.
#
# NOTE
#   In the original working files, the CVAP, home value, and registration-rate
#   columns were added to this file at the top of the model script. They are
#   built here instead so that all place-level inputs come from one script.
#
# HOW TO RUN
#   Run from the root of the replication folder:  Rscript syntax/04_level2_formatting.R
################################################################################

library(tidyverse)
library(ipumsr)
library(haven)

dir_public  <- "data/public"
dir_derived <- "data/derived"
dir_swdb    <- file.path(dir_public, "statewide_database")

# Crosswalks from 03_place_id_merge.R
read_crosswalk <- function(file) {
  read_csv(file.path(dir_derived, "crosswalks", file),
           col_types = cols(place_id = col_double(), region = col_double(),
                            .default = col_character()))
}
puma_to_place <- read_crosswalk("puma_to_place.csv")

###########################
## 1. Election results   ##
###########################

# Each block below reads a precinct-level file, builds the 13-character precinct
# ID used in the crosswalks (5-digit county FIPS code + precinct number padded
# to 8 digits), attaches the place, and sums votes to the place level.
#
#   * Precincts with no place (place_id missing) are dropped.
#   * The Statewide Database shows "***" in place of the vote counts for some
#     precincts. These are read as missing, and the filter on each file's main
#     contest drops those precincts.
#   * A few precincts are tied between two places in the crosswalk and so are
#     counted in both (hence relationship = "many-to-many" in the joins).
read_swdb <- function(file, col_types) {
  read_csv(file.path(dir_swdb, file), col_types = col_types,
           na = c("", "NA", "***"))
}

# November 2022 general election. This file identifies counties by number
# (1-58, alphabetical); county FIPS codes are the odd numbers 001-115.
vtg22 <- read_swdb("state_g22_sov_data_by_g22_srprec.csv",
                   cols_only(COUNTY = "d", SRPREC = "c",
                             GOVDEM01 = "d", GOVREP01 = "d",
                             PR_1_N = "d", PR_1_Y = "d")) %>%
  mutate(srprec_g22 = paste0("06", str_pad(COUNTY * 2 - 1, 3, pad = "0"),
                             str_pad(SRPREC, 8, pad = "0"))) %>%
  filter(GOVDEM01 + GOVREP01 > 0) %>%
  left_join(read_crosswalk("srprec_g22_to_place.csv"), by = "srprec_g22",
            relationship = "many-to-many") %>%
  filter(!is.na(place_id)) %>%
  group_by(place_id, region) %>%
  dplyr::summarize(dgvote   = sum(GOVDEM01) / (sum(GOVDEM01) + sum(GOVREP01)),
                   abort_p1 = sum(PR_1_Y) / (sum(PR_1_N) + sum(PR_1_Y)),
                   .groups = "drop")

# March 2024 primary election, U.S. Senate (full term). USSDEM03 is Barbara Lee
# and USSDEM07 is Katie Porter. Only precincts with votes recorded on
# Proposition 1 are used.
#
# NOTE: the denominator is kept exactly as it was run for the report. It sums
# USSDEM01 through USSDEM09, the first nine of the eleven Democratic candidates
# in the file. It therefore leaves out USSDEM10 (John Rose) and USSDEM11 (Adam
# Schiff), so `pcleeporter` is the Lee + Porter share of the votes cast for
# Democratic candidates other than Schiff and Rose.
vtp24 <- read_swdb("state_p24_sov_data_by_p24_srprec.csv",
                   cols_only(FIPS = "c", SRPREC = "c", PR_1_N = "d",
                             USSDEM01 = "d", USSDEM02 = "d", USSDEM03 = "d",
                             USSDEM04 = "d", USSDEM05 = "d", USSDEM06 = "d",
                             USSDEM07 = "d", USSDEM08 = "d", USSDEM09 = "d")) %>%
  mutate(srprec_p24 = paste0(FIPS, str_pad(SRPREC, 8, pad = "0")),
         lee     = USSDEM03,
         porter  = USSDEM07,
         sendtot = USSDEM01 + USSDEM02 + USSDEM03 + USSDEM04 + USSDEM05 + USSDEM06 +
           USSDEM07 + USSDEM08 + USSDEM09) %>%
  filter(PR_1_N > 0) %>%
  left_join(read_crosswalk("srprec_p24_to_place.csv"), by = "srprec_p24",
            relationship = "many-to-many") %>%
  filter(!is.na(place_id)) %>%
  group_by(place_id, region) %>%
  dplyr::summarize(pcleeporter = (sum(lee) + sum(porter)) / sum(sendtot),
                   .groups = "drop")

# November 2024 general election
vtg24 <- read_swdb("state_g24_sov_data_by_g24_srprec.csv",
                   cols_only(FIPS = "c", SRPREC = "c",
                             PRSDEM01 = "d", PRSREP01 = "d",
                             PR_4_N = "d", PR_4_Y = "d",
                             PR_33_N = "d", PR_33_Y = "d")) %>%
  mutate(srprec_g24 = paste0(FIPS, str_pad(SRPREC, 8, pad = "0"))) %>%
  filter(PRSDEM01 + PRSREP01 > 0) %>%
  left_join(read_crosswalk("srprec_g24_to_place.csv"), by = "srprec_g24",
            relationship = "many-to-many") %>%
  filter(!is.na(place_id)) %>%
  group_by(place_id, region) %>%
  dplyr::summarize(dpvote    = sum(PRSDEM01) / (sum(PRSDEM01) + sum(PRSREP01)),
                   env_p4    = sum(PR_4_Y) / (sum(PR_4_Y) + sum(PR_4_N)),
                   house_p33 = sum(PR_33_Y) / (sum(PR_33_Y) + sum(PR_33_N)),
                   .groups = "drop")

###########################
## 2. Voter registration ##
###########################

# November 2024 general election
rgg24 <- read_swdb("state_g24_registration_by_g24_srprec.csv",
                   cols_only(FIPS = "c", SRPREC = "c", TOTREG_R = "d",
                             DEM = "d", REP = "d")) %>%
  mutate(srprec_g24 = paste0(FIPS, str_pad(SRPREC, 8, pad = "0"))) %>%
  filter(TOTREG_R > 0) %>%
  left_join(read_crosswalk("srprec_g24_to_place.csv"), by = "srprec_g24",
            relationship = "many-to-many") %>%
  filter(!is.na(place_id)) %>%
  group_by(place_id, region) %>%
  dplyr::summarize(totreg = sum(TOTREG_R),
                   demreg = sum(DEM),
                   repreg = sum(REP),
                   .groups = "drop")

###########################
## 3. Census measures    ##
###########################

census <- read_csv(file.path(dir_derived, "census_weights_ca.csv"),
                   col_types = cols(.default = col_double())) %>%
  mutate(puma = str_pad(PUMA, 5, pad = "0")) %>%
  left_join(puma_to_place, by = "puma")

# NOTE: `poor` is kept exactly as it was run for the report. `poverty` is family
# income as a ratio of the poverty level, so `poverty == 1` picks out adults
# whose family income is exactly 100 percent of the poverty level, and `poor` is
# the unweighted share of adults in each place who meet that condition. It is
# used only in two of the comparison models in 06_model_runs_no_l2_error.R.
census_poor <- census %>%
  group_by(place_id, region) %>%
  dplyr::summarize(poor = mean(poverty == 1, na.rm = TRUE), .groups = "drop")

# Citizen voting-age population (CVAP): the weighted number of adult citizens
census_cvap <- census %>%
  filter(cit2 == 1) %>%
  group_by(place_id) %>%
  dplyr::summarize(cvap = sum(perwt), .groups = "drop")

# Median home value of owner-occupied homes, in $100,000s, from the IPUMS
# extract (the same extract that 01_cell_weights.R reads; see
# data/public/ipums/README.md). VALUEH == 9999999 is the IPUMS code for "not
# applicable."
#
# NOTE: this is kept exactly as it was run for the report. The extract has one
# record per person, so a home appears once for each person who lives in it,
# and each record is weighted by the household weight. The result is the
# median, across people who live in owner-occupied homes, of the value of the
# home they live in. It is not the median across homes, which is why the
# extract must have one record per person.
ipums_ddi <- list.files(file.path(dir_public, "ipums"), pattern = "\\.xml$",
                        full.names = TRUE)
if (length(ipums_ddi) != 1) {
  stop("Expected the .xml and .dat.gz files of one IPUMS extract in ",
       "data/public/ipums/, but found ", length(ipums_ddi), " .xml files. ",
       "See data/public/ipums/README.md.")
}
ddi <- read_ipums_ddi(ipums_ddi)
census_housing <- read_ipums_micro(ddi) %>%
  zap_labels() %>%
  filter(OWNERSHP == 1, VALUEH != 9999999, STATEFIP == 6) %>%
  mutate(puma = str_pad(PUMA, 5, pad = "0")) %>%
  left_join(puma_to_place, by = "puma") %>%
  group_by(place_id) %>%
  dplyr::summarize(home_val_md = median(rep(VALUEH, HHWT)) / 100000, .groups = "drop")

###########################
## 4. Combine and save   ##
###########################

l2 <- vtg22 %>%
  inner_join(vtp24, by = c("place_id", "region")) %>%
  inner_join(vtg24, by = c("place_id", "region")) %>%
  inner_join(rgg24, by = c("place_id", "region")) %>%
  inner_join(census_poor, by = c("place_id", "region")) %>%
  inner_join(census_cvap, by = "place_id") %>%
  inner_join(census_housing, by = "place_id") %>%
  # Official registration as a share of the citizen voting-age population
  mutate(regelig = totreg / cvap,
         demelig = demreg / cvap,
         repelig = repreg / cvap) %>%
  arrange(place_id)

write_csv(l2, file.path(dir_derived, "level2.csv"))
