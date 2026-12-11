################################################################################
# California's Political Geography 2026 -- replication files
# 01_cell_weights.R
#
# PURPOSE
#   Formats the Census microdata used for poststratification (the "P" in MRP).
#   Reads the IPUMS extract of the 2024 American Community Survey (ACS), keeps
#   California adults, and codes the same demographic dummies that are used as
#   individual-level predictors in the survey models.
#
# INPUT (public, but not included)
#   data/public/ipums/<extract>.xml       IPUMS USA extract codebook (DDI)
#   data/public/ipums/<extract>.dat.gz    IPUMS USA extract, 2024 ACS 1-year
#
#   IPUMS does not allow its data to be redistributed without permission, so
#   the extract is not included in these files. data/public/ipums/README.md
#   describes the extract and how to download it (free, after registering with
#   IPUMS).
#
# OUTPUT
#   data/derived/census_weights_ca.csv    one row per California adult in the ACS
#       (not included in these files either: it is IPUMS data in recoded form)
#
# USED BY
#   04_level2_formatting.R   (citizen voting-age population, poverty measure)
#   07_model_predictions.R   (poststratification cells; Figures D1-D3)
#
# WHERE THIS SHOWS UP IN THE REPORT
#   Technical Appendix A ("we use the set of parameters from the model to
#   generate predicted probabilities in IPUMS 2024 ACS data, and then collapse
#   the IPUMS data to the place level using the weights provided by IPUMS").
#
# HOW TO RUN
#   Run from the root of the replication folder:  Rscript syntax/01_cell_weights.R
################################################################################

library(tidyverse)
library(ipumsr)
library(haven)

dir_public  <- "data/public"
dir_derived <- "data/derived"

# Find the IPUMS extract. Its codebook (the .xml file) tells ipumsr how to read
# the fixed-width data file, which must sit in the same folder.
ipums_ddi <- list.files(file.path(dir_public, "ipums"), pattern = "\\.xml$",
                        full.names = TRUE)
if (length(ipums_ddi) != 1) {
  stop("Expected the .xml and .dat.gz files of one IPUMS extract in ",
       "data/public/ipums/, but found ", length(ipums_ddi), " .xml files. ",
       "See data/public/ipums/README.md.")
}
ddi <- read_ipums_ddi(ipums_ddi)

census <- read_ipums_micro(ddi) %>%
  zap_labels() %>%
  # California (state FIPS 06) adults only
  filter(AGE >= 18, STATEFIP == 6) %>%
  mutate(
    # Non-Hispanic white
    nhw           = as.integer(HISPAN == 0 & RACE == 1),
    # Family income as a ratio of the federal poverty level (POVERTY is in
    # percent of the poverty level, top-coded at 501)
    poverty       = POVERTY / 100,
    # Education: some college (no four-year degree) and college graduate
    educ_sc       = as.integer(EDUC >= 7 & EDUC <= 9),
    educ_collgrad = as.integer(EDUC > 9),
    # Citizen (born a citizen or naturalized)
    cit2          = as.integer(CITIZEN < 3),
    # Lives in an owner-occupied home
    own           = as.integer(OWNERSHP == 1),
    # Age groups (18-34 is the omitted category)
    age_35_44     = as.integer(AGE >= 35 & AGE <= 44),
    age_45_plus   = as.integer(AGE >= 45),
    female        = as.integer(SEX == 2)
  ) %>%
  # Keep only what the later scripts use. PUMA is the geographic identifier that
  # links each person to one of the 46 places; perwt is the IPUMS person weight.
  dplyr::select(year = YEAR, PUMA, perwt = PERWT, POVERTY, poverty,
                nhw, female, own, cit2, age_35_44, age_45_plus,
                educ_sc, educ_collgrad)

write_csv(census, file.path(dir_derived, "census_weights_ca.csv"))
