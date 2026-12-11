################################################################################
# California's Political Geography 2026 -- replication files
# 02_formatting_cumulative_file.R
#
# PURPOSE
#   Extracts the survey respondents and questions used in the report from the
#   cumulative PPIC Statewide Survey file.
#
#   *** THE SURVEY DATA CANNOT BE RELEASED PUBLICLY AND ARE NOT INCLUDED IN  ***
#   *** THIS FOLDER. This script documents how the analysis file was built.  ***
#   *** It will run only for someone with access to the two files below.     ***
#
# INPUT (restricted -- not included)
#   data/restricted/all.agg_thru 2025.sav   cumulative PPIC Statewide Survey
#                                           file, all surveys through 2025
#   data/restricted/2025.10.28.sav          the October 2025 survey on its own
#                                           (source of that survey's ZIP codes;
#                                           see below)
#
# OUTPUT (restricted -- not included)
#   data/restricted/pol_geog_surveys.rds    respondent-level analysis file
#
# USED BY
#   05_model_runs.R, 08_model_validations.R
#
# WHERE THIS SHOWS UP IN THE REPORT
#   The surveys kept here are the ones named in the SOURCES lines of the
#   tables in Technical Appendix B: the 21 PPIC Statewide Surveys fielded from
#   November 2022 through December 2025. Each question was asked in only some
#   of those surveys, which is why the sample size differs from table to table.
#
# HOW TO RUN
#   Run from the root of the replication folder:
#     Rscript syntax/02_formatting_cumulative_file.R
################################################################################

library(tidyverse)
library(haven)

dir_restricted <- "data/restricted"

# Variables kept from the cumulative file ---------------------------------------
#
#   Identifiers and weight
#     year, surveyid   survey year and survey ID (the field date, as YYYYMMDD)
#     CaseID, PPICID   respondent identifiers
#     zip, xzip        respondent ZIP code. `zip` (numeric) is filled in for
#                      surveys through June 2024 and `xzip` (character) for
#                      surveys from July 2024 on; 05_model_runs.R combines them.
#     weight           PPIC Statewide Survey weight
#
#   Demographics (individual-level predictors in the models)
#     age, race, educ, sex, ownrent, usnative
#
#   Party and ideology
#     regvote          registered to vote
#     party            party of registration
#     strongd, strongr strength of Democratic / Republican identification
#     indlean          party that independents lean toward
#     ideology         liberal-conservative self-placement
#     apptrump         approval of President Trump
#
#   Issues
#     typegov2         prefers larger government with higher taxes, more services
#     immggood         immigrants are a benefit or a burden to California
#     emmstate         favors state action on climate change, apart from federal
#     abrtlegl         abortion should be legal or illegal
#
#   Affordability and the economy
#     usgoodtm         good or bad economic times ahead for the United States
#     wry$bill         how often worries about paying bills
#     haffprob         housing affordability a problem in respondent's area
#     wry$hous         how often worries about the cost of housing
keep_vars <- c("year", "surveyid", "CaseID", "PPICID", "xzip", "zip", "weight",
               "age", "race", "educ", "ownrent", "sex", "usnative",
               "regvote", "party", "strongd", "strongr", "indlean", "ideology",
               "apptrump", "typegov2", "immggood", "emmstate", "abrtlegl",
               "usgoodtm", "wry$bill", "haffprob", "wry$hous")

# The cumulative file is very large, so only the needed columns are read.
d <- read_sav(file.path(dir_restricted, "all.agg_thru 2025.sav"),
              col_select = all_of(keep_vars))

# The ZIP code field for the October 2025 survey (surveyid 20251028) is taken
# from that survey's own data file rather than from the cumulative file.
d1025 <- read_sav(file.path(dir_restricted, "2025.10.28.sav")) %>%
  dplyr::select(surveyid, CaseID, PPICID, xzip)

d2 <- d %>%
  # Surveys from November 2022 onward: the online surveys used in the report.
  filter(surveyid >= 20221109) %>%
  left_join(d1025, by = c("surveyid", "CaseID", "PPICID"), suffix = c("", "_fix")) %>%
  mutate(xzip = ifelse(surveyid %in% 20251028, as.character(xzip_fix), xzip)) %>%
  dplyr::select(all_of(keep_vars))

saveRDS(d2, file.path(dir_restricted, "pol_geog_surveys.rds"))
