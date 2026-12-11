################################################################################
# California's Political Geography 2026 -- replication files
# 06_model_runs_no_l2_error.R
#
# PURPOSE
#   Estimates the simpler comparison models used in Technical Appendix C: the
#   same logit models as in 05_model_runs.R but WITHOUT the region and place
#   error terms. In these models a place's estimate comes only from its
#   demographics and its place-level predictor(s); nothing lets a place differ
#   from what those predictors imply. Comparing them with the full models shows
#   how much the place and region terms move each place's estimate.
#
#   *** THE SURVEY DATA CANNOT BE RELEASED PUBLICLY AND ARE NOT INCLUDED IN  ***
#   *** THIS FOLDER. The fitted models are not included either, because a    ***
#   *** brms model object stores the data it was estimated on.               ***
#
# INPUT (restricted -- not included)
#   data/restricted/pol_geog_model_data.rds   from 05_model_runs.R (survey
#                                             responses with places and
#                                             place-level predictors attached)
#
# OUTPUT (restricted -- not included)
#   output/models/model_<outcome>_nol2.rds    one fitted brms model per outcome
#
# WHERE THIS SHOWS UP IN THE REPORT
#   Technical Appendix C, Figures C1-C5 (vertical axis: "Model prediction
#   without place-level error term"). The figures are drawn by
#   08_model_validations.R from the place estimates that
#   07_model_predictions.R computes from these models.
#
# HOW TO RUN
#   Run from the root of the replication folder, after 05_model_runs.R:
#     Rscript syntax/06_model_runs_no_l2_error.R
#   To run in the background on a Mac without letting the computer sleep:
#     caffeinate -i Rscript syntax/06_model_runs_no_l2_error.R > output/models/model_runs_no_l2_error_log.txt 2>&1 &
#
#   As with the main models, no random-number seed was set, so re-estimated
#   models will differ from the originals by a small amount of simulation error.
################################################################################

library(tidyverse)
library(brms)
library(haven)
options(mc.cores = parallel::detectCores() - 1)

dir_restricted <- "data/restricted"
dir_models     <- "output/models"

d <- readRDS(file.path(dir_restricted, "pol_geog_model_data.rds"))

# Model specifications. These are the same as in 05_model_runs.R (outcome,
# place-level predictors, adapt_delta) except for the four economic outcomes
# marked below.
#
# NOTE: the four marked models are kept exactly as they were run for the
# report. Their place-level predictors differ from those of the corresponding
# full models in 05_model_runs.R (shown in the comments), so for these four
# outcomes Figure C5 compares models that differ in their place-level
# predictors as well as in the place and region error terms.
vars <- list(
  list(level1 = "reg",           level2 = c("regelig"),     ad = 0.99),
  list(level1 = "dem",           level2 = c("demelig"),     ad = 0.9999),
  list(level1 = "rep",           level2 = c("repelig"),     ad = 0.98),
  list(level1 = "demln",         level2 = c("pcleeporter"), ad = 0.97),
  list(level1 = "repln",         level2 = c("dpvote"),      ad = 0.99),
  list(level1 = "lib",           level2 = c("dpvote"),      ad = 0.99),
  list(level1 = "con",           level2 = c("dpvote"),      ad = 0.99),
  list(level1 = "trump_app_reg", level2 = c("dpvote"),      ad = 0.999),
  list(level1 = "big_gov",       level2 = c("dgvote"),      ad = 0.99),
  list(level1 = "immg_ben",      level2 = c("dpvote"),      ad = 0.9999),
  list(level1 = "climate_state", level2 = c("dpvote", "env_p4"), ad = 0.999),
  list(level1 = "abort_legal",   level2 = c("abort_p1"),    ad = 0.999999),
  list(level1 = "bad_times",     level2 = c("dpvote", "poor"), ad = 0.97),            # full model: dpvote
  list(level1 = "worry_bills",   level2 = c("dpvote", "poor"), ad = 0.999),           # full model: home_val_md
  list(level1 = "housing_prob",  level2 = c("house_p33", "home_val_md"), ad = 0.999), # full model: home_val_md
  list(level1 = "worry_house",   level2 = c("house_p33", "home_val_md"), ad = 0.999)  # full model: home_val_md
)

# Outcomes that are defined only for registered voters. These models are
# estimated on citizens only and leave out the citizenship predictor.
reg_outcomes <- c("reg", "dem", "rep", "repln", "demln", "trump_app_reg")

# Individual-level predictors, the same in every model
rhs_lvl1 <- paste(c("female", "nhw", "own", "age_35_44", "age_45_plus",
                    "educ_sc", "educ_collgrad", "sc_35_44", "sc_45_plus",
                    "collgrad_35_44", "collgrad_45_plus"), collapse = " + ")

for (i in seq_along(vars)) {

  outcome  <- vars[[i]][["level1"]]
  regmodel <- outcome %in% reg_outcomes

  d.sub <- d %>% filter(!is.na(.data[[outcome]]))
  if (regmodel) {
    d.sub <- filter(d.sub, cit2)
  }

  # Same formula as the full model, minus "(1 | region/place_id)"
  rhs_lvl2 <- paste(vars[[i]][["level2"]], collapse = " + ")
  f <- as.formula(paste0(outcome, " ~ ",
                         rhs_lvl1, ifelse(regmodel, "", " + cit2"), " + ",
                         rhs_lvl2))

  m <- brm(formula = f,
           data = d.sub,
           family = bernoulli(link = "logit"),
           chains = 4, cores = 4,
           control = list(adapt_delta = vars[[i]][["ad"]], max_treedepth = 12),
           warmup = 2000, iter = 6000, refresh = 10, thin = 16)

  saveRDS(m, file.path(dir_models, paste0("model_", outcome, "_nol2.rds")))

}
