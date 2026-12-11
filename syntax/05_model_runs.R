################################################################################
# California's Political Geography 2026 -- replication files
# 05_model_runs.R
#
# PURPOSE
#   Estimates the multilevel regression models behind every survey-based
#   estimate in the report (the "MR" in MRP), and computes the statewide survey
#   percentages quoted in the report text.
#
#   Each of the 16 outcomes is a 0/1 variable modeled with a Bayesian multilevel
#   logit in brms (equations 2, 2a, and 2b in Technical Appendix A):
#
#     outcome ~ individual-level demographics
#               + place-level predictor(s)
#               + (1 | region/place_id)
#
#   where (1 | region/place_id) gives every region, and every place within a
#   region, its own intercept.
#
#   *** THE SURVEY DATA CANNOT BE RELEASED PUBLICLY AND ARE NOT INCLUDED IN  ***
#   *** THIS FOLDER. The fitted models are not included either, because a    ***
#   *** brms model object stores the data it was estimated on.               ***
#
# INPUT
#   data/restricted/pol_geog_surveys.rds     from 02_formatting_cumulative_file.R
#                                            (restricted -- not included)
#   data/derived/level2.csv                  from 04_level2_formatting.R
#   data/derived/crosswalks/zip_to_place.csv from 03_place_id_merge.R
#
# OUTPUT (restricted -- not included)
#   output/models/model_<outcome>.rds        one fitted brms model per outcome
#   data/restricted/pol_geog_model_data.rds  the respondent-level estimation
#                                            file, reused by
#                                            06_model_runs_no_l2_error.R
#
# WHERE THIS SHOWS UP IN THE REPORT
#   * Technical Appendix B, Tables B1-B16: one table per model (formatted by
#     09_appendix_table_formatting.R). The table for each outcome is listed in
#     section 3 below.
#   * Figures 4-17 of the main report: the maps drawn by 07_model_predictions.R
#     from these models.
#   * Statewide percentages quoted in the text of the main report: section 5.
#
# HOW TO RUN
#   Run from the root of the replication folder:
#     Rscript syntax/05_model_runs.R
#
#   The models take several hours in total; the registration, party, and
#   ideology models, which use every survey, account for most of that. To run
#   in the background from a terminal window, send the output to a log file and
#   end the command with "&". On a Mac, putting "caffeinate -i" in front keeps
#   the computer from going to sleep before the models finish:
#     caffeinate -i Rscript syntax/05_model_runs.R > output/models/model_runs_log.txt 2>&1 &
#
#   No random-number seed was set when the models were estimated for the
#   report, so re-estimated models will differ from the published ones by a
#   small amount of simulation error.
################################################################################

library(tidyverse)
library(srvyr)
library(brms)
library(haven)
options(mc.cores = parallel::detectCores() - 1)

dir_restricted <- "data/restricted"
dir_derived    <- "data/derived"
dir_models     <- "output/models"

#################################
## 1. Code the survey responses ##
#################################

# Outcomes are coded TRUE/FALSE. Unless noted otherwise, "don't know" and
# "prefer not to answer" count as FALSE and respondents who were not asked the
# question are missing (NA) and drop out of that outcome's model.

d <- readRDS(file.path(dir_restricted, "pol_geog_surveys.rds")) %>%
  mutate(
    zip2 = parse_number(xzip),

    ## Party and ideology
    # Registered to vote
    reg   = regvote == 1,
    # Ideology: somewhat or very conservative; somewhat or very liberal
    con   = ideology == 4 | ideology == 5,
    lib   = ideology == 1 | ideology == 2,
    # Independents (registered voters who are not registered with either major
    # party: another party, decline-to-state/independent, or unsure of party)
    # who say they are closer to the Republican Party (repln), closer to the
    # Democratic Party (demln), or closer to neither / don't know (pind)
    repln = party >= 3 & party <= 5 & indlean == 1 & reg,
    demln = party >= 3 & party <= 5 & indlean == 2 & reg,
    pind  = party >= 3 & party <= 5 & (indlean == 3 | indlean == 8) & reg,
    # Approves of President Trump, and approves and is registered to vote
    trump_app     = apptrump == 1,
    trump_app_reg = trump_app & reg,

    ## Issues
    # Prefers higher taxes and a state government that provides more services
    big_gov       = typegov2 == 1,
    # Immigrants are a benefit to California
    immg_ben      = immggood == 1,
    # Favors California making its own policies on global warming
    climate_state = emmstate == 1,
    # Abortion should be legal in all or most cases
    abort_legal   = abrtlegl %in% c(1, 2),

    ## Affordability and the economy
    # Expects bad times financially in the U.S. in the next 12 months
    bad_times     = usgoodtm == 2,
    # Worries about paying bills every day or almost every day
    worry_bills   = `wry$bill` %in% c(1, 2),
    # Housing affordability is a big problem in respondent's part of California
    housing_prob  = haffprob == 1,
    # Worries about the cost of housing every day or almost every day
    worry_house   = `wry$hous` %in% c(1, 2),

    ## Demographics (the individual-level predictors)
    female        = sex == 2,
    age_35_44     = age == 3,
    age_45_plus   = age >= 4 & age != 9,
    educ_sc       = (educ == 3 | educ == 6) & educ != 9,   # some college
    educ_collgrad = (educ == 4 | educ == 5) & educ != 9,   # college graduate
    nhw           = race == 4,                             # non-Hispanic white
    own           = ownrent == 1,                          # homeowner
    cit2          = usnative < 3                           # U.S. citizen
  )

d <- d %>%
  mutate(
    # Missing values on these variables are set to FALSE
    reg   = ifelse(is.na(reg), F, reg),
    con   = ifelse(is.na(con), F, con),
    lib   = ifelse(is.na(lib), F, lib),
    repln = ifelse(is.na(repln), F, repln),
    demln = ifelse(is.na(demln), F, demln),
    pind  = ifelse(is.na(pind), F, pind),
    age_35_44     = ifelse(is.na(age_35_44), F, age_35_44),
    age_45_plus   = ifelse(is.na(age_45_plus), F, age_45_plus),
    educ_sc       = ifelse(is.na(educ_sc), F, educ_sc),
    educ_collgrad = ifelse(is.na(educ_collgrad), F, educ_collgrad),
    nhw   = ifelse(is.na(nhw), F, nhw),
    cit2  = ifelse(is.na(cit2), F, cit2),
    # Trump approval among the registered is missing if approval was not asked
    trump_app_reg = ifelse(is.na(trump_app), NA, trump_app_reg),
    # ZIP code: `zip` is filled in for surveys through June 2024 and `xzip`
    # for surveys from July 2024 on
    zip = ifelse(is.na(zip), zip2, zip),
    # Economic outlook uses only the surveys fielded from February 2025 on
    bad_times   = ifelse(surveyid < 20250226, NA, bad_times),
    # These three outcomes were coded with %in%, which turns "not asked" into
    # FALSE, so respondents who were not asked are set back to missing
    abort_legal = ifelse(is.na(abrtlegl), NA, abort_legal),
    worry_bills = ifelse(is.na(`wry$bill`), NA, worry_bills),
    worry_house = ifelse(is.na(`wry$hous`), NA, worry_house),
    # Registered as a Republican; registered as a Democrat. (Party of
    # registration is asked only of those who say they are registered.)
    rep = party %in% 2,
    dem = party %in% 1,
    # Education-by-age interactions
    sc_35_44         = age_35_44 & educ_sc,
    sc_45_plus       = age_45_plus & educ_sc,
    collgrad_35_44   = age_35_44 & educ_collgrad,
    collgrad_45_plus = age_45_plus & educ_collgrad
  )

##############################################
## 2. Attach places and place-level predictors ##
##############################################

l2 <- read_csv(file.path(dir_derived, "level2.csv"),
               col_types = cols(.default = col_double()))

zip_to_place <- read_csv(file.path(dir_derived, "crosswalks", "zip_to_place.csv"),
                         col_types = "ddd")

# Respondents whose ZIP code is missing or is not assigned to one of the 46
# places are dropped. Three ZIP codes are tied between two places in the
# crosswalk; respondents in those ZIP codes are counted in both places (hence
# relationship = "many-to-many").
d <- d %>%
  left_join(zip_to_place, by = c("zip" = "zcta"),
            relationship = "many-to-many") %>%
  left_join(l2, by = c("place_id", "region")) %>%
  filter(zip >= 9000, !is.na(place_id)) %>%
  arrange(place_id, region, surveyid)

saveRDS(d, file.path(dir_restricted, "pol_geog_model_data.rds"))

#############################
## 3. Model specifications ##
#############################

# One entry per model:
#   level1  the outcome
#   level2  the place-level predictor(s), from data/derived/level2.csv
#   ad      adapt_delta, the sampler setting that was raised model by model
#           until the model converged without divergent transitions
#
#                                                               Appendix  Report
#                                                               table     figure
vars <- list(
  list(level1 = "reg",           level2 = c("regelig"),     ad = 0.99),      # B1   6, 7, 8*
  list(level1 = "dem",           level2 = c("demelig"),     ad = 0.9999),    # B2   6, 7*
  list(level1 = "rep",           level2 = c("repelig"),     ad = 0.98),      # B3   6, 7*
  list(level1 = "demln",         level2 = c("pcleeporter"), ad = 0.97),      # B4   6
  list(level1 = "repln",         level2 = c("dpvote"),      ad = 0.99),      # B5   7
  list(level1 = "lib",           level2 = c("dpvote"),      ad = 0.99),      # B6   4
  list(level1 = "con",           level2 = c("dpvote"),      ad = 0.99),      # B7   5
  list(level1 = "trump_app_reg", level2 = c("dpvote"),      ad = 0.999),     # B8   8
  list(level1 = "big_gov",       level2 = c("dgvote"),      ad = 0.99),      # B9   9
  list(level1 = "immg_ben",      level2 = c("dpvote"),      ad = 0.9999),    # B10  10
  list(level1 = "climate_state", level2 = c("dpvote", "env_p4"), ad = 0.999),# B11  11
  list(level1 = "abort_legal",   level2 = c("abort_p1"),    ad = 0.999999),  # B12  12
  list(level1 = "bad_times",     level2 = c("dpvote"),      ad = 0.97),      # B13  13
  list(level1 = "worry_bills",   level2 = c("home_val_md"), ad = 0.999),     # B14  14
  list(level1 = "housing_prob",  level2 = c("home_val_md"), ad = 0.999),     # B15  15, 16
  list(level1 = "worry_house",   level2 = c("home_val_md"), ad = 0.999)      # B16  17
)
# * The registration models are not mapped on their own. They supply the
#   denominators for Figures 6-8: independents are the registered voters who
#   are not registered Democrats or Republicans (reg - dem - rep), and Trump
#   approval is shown as a share of registered voters. See
#   07_model_predictions.R.

# Outcomes that are defined only for registered voters. These models are
# estimated on citizens only and leave out the citizenship predictor.
reg_outcomes <- c("reg", "dem", "rep", "repln", "demln", "trump_app_reg")

# Individual-level predictors, the same in every model
rhs_lvl1 <- paste(c("female", "nhw", "own", "age_35_44", "age_45_plus",
                    "educ_sc", "educ_collgrad", "sc_35_44", "sc_45_plus",
                    "collgrad_35_44", "collgrad_45_plus"), collapse = " + ")

#######################
## 4. Run the models ##
#######################

for (i in seq_along(vars)) {

  outcome  <- vars[[i]][["level1"]]
  regmodel <- outcome %in% reg_outcomes

  # Respondents who were asked the question (citizens only for the
  # registration-based outcomes)
  d.sub <- d %>% filter(!is.na(.data[[outcome]]))
  if (regmodel) {
    d.sub <- filter(d.sub, cit2)
  }

  rhs_lvl2 <- paste(vars[[i]][["level2"]], collapse = " + ")
  f <- as.formula(paste0(outcome, " ~ ",
                         rhs_lvl1, ifelse(regmodel, "", " + cit2"), " + ",
                         rhs_lvl2, " + (1 | region/place_id)"))

  # 4 chains of 6,000 iterations each, the first 2,000 of which are warmup;
  # every 16th draw is kept, for 1,000 posterior draws per model.
  m <- brm(formula = f,
           data = d.sub,
           family = bernoulli(link = "logit"),
           chains = 4, cores = 4,
           control = list(adapt_delta = vars[[i]][["ad"]], max_treedepth = 12),
           warmup = 2000, iter = 6000, refresh = 10, thin = 16)

  saveRDS(m, file.path(dir_models, paste0("model_", outcome, ".rds")))

}

###########################################################
## 5. Statewide survey percentages quoted in the report  ##
###########################################################

# These are weighted percentages from the pooled surveys (PPIC Statewide Survey
# weight), not model estimates. They use the same respondents as the models:
# everyone whose ZIP code could be assigned to a place.

# "The Politics of Independents": among registered independents, the shares
# who lean Democratic, lean Republican, and lean toward neither party
d %>% filter(!is.na(weight), demln | pind | repln, reg) %>%
  as_survey(weight = weight) %>%
  dplyr::summarize(demln = survey_mean(demln, na.rm = T, vartype = NULL),
                   repln = survey_mean(repln, na.rm = T, vartype = NULL),
                   pind  = survey_mean(pind, na.rm = T, vartype = NULL))

# "Ideology": shares who are liberal and conservative
d %>% filter(!is.na(weight)) %>%
  as_survey(weight = weight) %>%
  dplyr::summarize(lib = survey_mean(lib, na.rm = T, vartype = NULL),
                   con = survey_mean(con, na.rm = T, vartype = NULL))

# "Issues and Predispositions": shares who prefer a larger government, see
# immigrants as a benefit, favor state action on climate change, and think
# abortion should be legal in all or most cases
d %>% filter(!is.na(weight)) %>%
  as_survey(weight = weight) %>%
  dplyr::summarize(big_gov = survey_mean(big_gov, na.rm = T, vartype = NULL),
                   immg_ben = survey_mean(immg_ben, na.rm = T, vartype = NULL),
                   climate_state = survey_mean(climate_state, na.rm = T, vartype = NULL),
                   abort_legal = survey_mean(abort_legal, na.rm = T, vartype = NULL))

# "Affordability and the Economy": shares who expect bad economic times, worry
# about paying bills, say housing is a big problem, and worry about the cost of
# housing
d %>% filter(!is.na(weight)) %>%
  as_survey(weight = weight) %>%
  dplyr::summarize(bad_times = survey_mean(bad_times, na.rm = T, vartype = NULL),
                   worry_bills = survey_mean(worry_bills, na.rm = T, vartype = NULL),
                   housing_prob = survey_mean(housing_prob, na.rm = T, vartype = NULL),
                   worry_house = survey_mean(worry_house, na.rm = T, vartype = NULL))
