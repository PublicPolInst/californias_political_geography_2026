################################################################################
# California's Political Geography 2026 -- replication files
# 08_model_validations.R
#
# PURPOSE
#   Draws the model comparison figures in Technical Appendix C. Each figure
#   plots, for the 46 places, the full MRP estimate (horizontal axis) against
#   a simpler estimate (vertical axis):
#
#     Figures C1-C5    the estimate from the model without place and region
#                      error terms (06_model_runs_no_l2_error.R)
#     Figures C6-C10   the weighted survey mean for the place, with no model
#
#   Each panel reports the root mean squared error (RMSE) between the two.
#
#   *** Figures C6-C10 need the survey data, which CANNOT BE RELEASED         ***
#   *** PUBLICLY and are not included in this folder.                         ***
#
# INPUT
#   output/estimates/survey_by_place.csv     from 07_model_predictions.R
#   data/derived/level2.csv                  from 04_level2_formatting.R
#   data/derived/crosswalks/zip_to_place.csv from 03_place_id_merge.R
#   data/restricted/pol_geog_surveys.rds     from 02_formatting_cumulative_file.R
#                                            (restricted -- not included)
#
# OUTPUT
#   output/figures/   (each figure is saved as .jpg and .svg)
#
#   APPENDIX FIGURE                                         FILE IN output/figures/
#   Figure C1   Registration rate, vs. no error terms       mrp_v_nol2_reg
#   Figure C2   Independent leaners, vs. no error terms     mrp_v_nol2_leaners
#   Figure C3   Political variables, vs. no error terms     mrp_v_nol2_political
#   Figure C4   Issue variables, vs. no error terms         mrp_v_nol2_issues
#   Figure C5   Economic variables, vs. no error terms      mrp_v_nol2_economics
#   Figure C6   Registration rate, vs. unmodeled data       mrp_v_unmod_reg
#   Figure C7   Independent leaners, vs. unmodeled data     mrp_v_unmod_leaners
#   Figure C8   Political variables, vs. unmodeled data     mrp_v_unmod_political
#   Figure C9   Issue variables, vs. unmodeled data         mrp_v_unmod_issues
#   Figure C10  Economic variables, vs. unmodeled data      mrp_v_unmod_economics
#
# HOW TO RUN
#   Run from the root of the replication folder:  Rscript syntax/08_model_validations.R
################################################################################

library(tidyverse)
library(srvyr)
library(haven)   # needed to work with the labelled survey variables

dir_restricted <- "data/restricted"
dir_derived    <- "data/derived"
dir_estimates  <- "output/estimates"
dir_figures    <- "output/figures"

var_names <- c("reg", "dem", "rep", "demln", "repln", "trump_app_reg",
               "lib", "con", "big_gov", "immg_ben", "climate_state", "abort_legal",
               "bad_times", "worry_bills", "housing_prob", "worry_house")

################################################
## 1. Unmodeled survey estimates, by place    ##
################################################

# The survey responses are coded as in 05_model_runs.R, with one difference:
# here each outcome is coded so that its weighted mean is the share reported in
# the figures. For example, party of registration is missing for respondents
# who are not registered, so that its mean is a share of registered voters, and
# the leaner variables are missing for everyone but independents.

d <- readRDS(file.path(dir_restricted, "pol_geog_surveys.rds")) %>%
  mutate(cit2 = usnative < 3) %>%
  mutate(zip2 = parse_number(xzip),
         reg = regvote == 1,
         con = ifelse(!cit2, NA, ideology == 4 | ideology == 5),
         lib = ifelse(!cit2, NA, ideology == 1 | ideology == 2),
         repst = ifelse(!cit2, NA, party == 2 & strongr == 1),
         demst = ifelse(!cit2, NA, party == 1 & strongd == 1),
         repln = ifelse(!cit2, NA, party >= 3 & party <= 5 & indlean == 1 & reg),
         demln = ifelse(!cit2, NA, party >= 3 & party <= 5 & indlean == 2 & reg),
         trump_app = apptrump == 1,
         trump_app_reg = trump_app & reg,
         big_gov = typegov2 == 1,
         immg_ben = immggood == 1,
         housing_prob = haffprob == 1,
         climate_state = emmstate == 1,
         abort_legal = abrtlegl %in% c(1, 2),
         bad_times = usgoodtm == 2,
         worry_bills = `wry$bill` %in% c(1, 2),
         worry_house = `wry$hous` %in% c(1, 2))

d <- d %>%
  mutate(
    # Registration, ideology: citizens only
    reg = ifelse(is.na(reg) & cit2, F, ifelse(!cit2, NA, reg)),
    con = ifelse(is.na(con) & cit2, F, con),
    lib = ifelse(is.na(lib) & cit2, F, lib),
    # Leaners: independents only
    repln = ifelse(party < 3 | party > 5, NA, repln),
    demln = ifelse(party < 3 | party > 5, NA, demln),
    # Trump approval: registered voters who were asked the question
    trump_app_reg = ifelse(is.na(trump_app) | !reg, NA, trump_app_reg),
    cit2 = ifelse(is.na(cit2), F, cit2),
    zip = ifelse(is.na(zip), zip2, zip),
    # Economic outlook: surveys fielded from February 2025 on
    bad_times = ifelse(surveyid < 20250226, NA, bad_times),
    # Not asked = missing
    abort_legal = ifelse(is.na(abrtlegl), NA, abort_legal),
    worry_bills = ifelse(is.na(`wry$bill`), NA, worry_bills),
    worry_house = ifelse(is.na(`wry$hous`), NA, worry_house))

# Party of registration: registered voters only
d <- d %>%
  mutate(repwk = party == 2 & !repst,
         demwk = party == 1 & !demst) %>%
  mutate(rep = repst | repwk,
         dem = demst | demwk) %>%
  mutate(rep = ifelse(!reg, NA, rep),
         dem = ifelse(!reg, NA, dem))

# Attach places and keep respondents who have a place and a survey weight
zip_to_place <- read_csv(file.path(dir_derived, "crosswalks", "zip_to_place.csv"),
                         col_types = "ddd")

d <- d %>%
  left_join(zip_to_place, by = c("zip" = "zcta"), relationship = "many-to-many") %>%
  filter(zip >= 9000, !is.na(place_id), !is.na(weight))

# Weighted mean and standard error of each outcome in each place
d.agg <- d %>%
  as_survey_design(weight = weight) %>%
  group_by(place_id) %>%
  dplyr::summarize(across(all_of(var_names), ~ survey_mean(.x, na.rm = T)))

################################################
## 2. Model-based estimates, by place         ##
################################################

# The same shares, from the full models and from the models without place and
# region error terms ("_nol2"). The registration rate is a share of adult
# citizens; party registration and Trump approval are shares of registered
# voters; leaners are shares of independents (registered voters who are not
# registered as Democrats or Republicans).
estimates <- read_csv(file.path(dir_estimates, "survey_by_place.csv"),
                      show_col_types = FALSE) %>%
  dplyr::select(place_id,
                all_of(paste0(var_names, "")),      all_of(paste0(var_names, "_se")),
                all_of(paste0(var_names, "_nol2")), all_of(paste0(var_names, "_nol2_se"))) %>%
  mutate(indoth = reg - dem - rep,
         dem = dem / reg,
         rep = rep / reg,
         trump_app_reg = trump_app_reg / reg,
         indoth_nol2 = reg_nol2 - dem_nol2 - rep_nol2,
         dem_nol2 = dem_nol2 / reg_nol2,
         rep_nol2 = rep_nol2 / reg_nol2,
         trump_app_reg_nol2 = trump_app_reg_nol2 / reg_nol2) %>%
  mutate(demln = demln / indoth,
         repln = repln / indoth,
         demln_nol2 = demln_nol2 / indoth_nol2,
         repln_nol2 = repln_nol2 / indoth_nol2) %>%
  dplyr::select(-indoth, -indoth_nol2)

estimates <- left_join(estimates, d.agg, by = "place_id", suffix = c("", "_svy"))
names(estimates) <- str_replace(names(estimates), "_se_svy", "_svy_se")

################################################
## 3. One row per place and outcome           ##
################################################

l2 <- read_csv(file.path(dir_derived, "level2.csv"),
               col_types = cols(.default = col_double()))

pol_vars   <- c("reg", "dem", "rep", "demln", "repln", "trump_app_reg", "lib", "con")
issue_vars <- c("big_gov", "immg_ben", "climate_state", "abort_legal")
econ_vars  <- c("bad_times", "worry_bills", "housing_prob", "worry_house")

var_labels <- c(reg = "Registration rate",
                dem = "Democratic registration rate",
                rep = "Republican registration rate",
                demln = "Democratic leaners",
                repln = "Republican leaners",
                trump_app_reg = "Trump approval: registered adults",
                lib = "Liberal",
                con = "Conservative",
                big_gov = "Size of government",
                immg_ben = "Immigrants a benefit",
                climate_state = "CA climate action",
                abort_legal = "Abortion",
                bad_times = "Bad economic times",
                worry_bills = "Worry about bills",
                housing_prob = "Housing a problem",
                worry_house = "Worry about housing")

# Reshape to one row per place and outcome, with columns
#   estimate, se            full MRP model
#   estimate_nol2, se_nol2  model without place and region error terms
#   estimate_svy, se_svy    unmodeled survey mean
comparison <- estimates %>%
  rename_with(~ paste0(.x, "_estimate"),
              .cols = -c(place_id, ends_with("_se"))) %>%
  pivot_longer(cols = -place_id,
               names_to = c("variable", ".value"),
               names_pattern = "^(.*)_(estimate|se)$") %>%
  extract(variable,
          into = c("variable", "suffix"),
          regex = "^(.*?)(?:_(nol2|svy))?$",
          remove = FALSE) %>%
  mutate(suffix = if_else(is.na(suffix) | suffix == "", "", paste0("_", suffix))) %>%
  pivot_wider(id_cols = c(place_id, variable),
              names_from = suffix,
              values_from = c(estimate, se),
              names_glue = "{.value}{suffix}") %>%
  mutate(var_type = case_when(variable %in% pol_vars ~ "politics",
                              variable %in% issue_vars ~ "issues",
                              variable %in% econ_vars ~ "economics"),
         variable = factor(var_labels[variable], levels = var_labels)) %>%
  left_join(dplyr::select(l2, place_id, cvap), by = "place_id") %>%
  # Root mean squared error between the MRP estimate and each alternative
  group_by(variable) %>%
  mutate(rmse_nol2 = sqrt(mean((estimate - estimate_nol2)^2)),
         rmse_svy  = sqrt(mean((estimate - estimate_svy)^2))) %>%
  ungroup()

################################################
## 4. Figures C1-C10                          ##
################################################

# Scatterplot of the full MRP estimate against an alternative estimate, with
# 95% intervals in both directions, a 45-degree line, and the RMSE.
#   data        the outcomes to plot (one panel per outcome if more than one)
#   alt         "nol2" (model without error terms) or "svy" (unmodeled data)
#   title       plot title
#   file_name   name of the saved file, without extension
#   size_label  legend title for the point sizes
#   reg_axes    TRUE fixes both axes at 0.6-1 (used for the registration rate)
comparison_plot <- function(data, alt, title, file_name,
                            size_label = "Log CVAP", reg_axes = FALSE) {
  data <- data %>%
    mutate(alt_estimate = .data[[paste0("estimate_", alt)]],
           alt_se       = .data[[paste0("se_", alt)]],
           rmse         = .data[[paste0("rmse_", alt)]])

  p <- data %>%
    ggplot(aes(x = estimate, y = alt_estimate)) +
    geom_errorbar(aes(ymin = alt_estimate - 1.96 * alt_se,
                      ymax = alt_estimate + 1.96 * alt_se),
                  color = "black") +
    geom_errorbarh(aes(xmin = estimate - 1.96 * se,
                       xmax = estimate + 1.96 * se),
                   color = "black") +
    geom_point(aes(size = log(cvap)),
               shape = 21,
               color = "orange") +
    geom_abline(intercept = 0, slope = 1, color = "red") +
    labs(x = "Full MRP estimate",
         y = ifelse(alt == "nol2", "Model prediction without place-level error term",
                    "Unmodeled data"),
         size = size_label) +
    geom_text(aes(x = Inf, y = -Inf,
                  label = paste0("RMSE = ", round(rmse, 3))),
              hjust = 1.3, vjust = -2, size = 5) +
    ggtitle(title)

  if (reg_axes) {
    p <- p +
      scale_x_continuous(limits = c(0.6, 1)) +
      scale_y_continuous(limits = c(0.6, 1))
  }
  if (n_distinct(data$variable) > 1) {
    p <- p + facet_wrap(~variable)
  }

  ggsave(file.path(dir_figures, paste0(file_name, ".jpg")), plot = p,
         width = 10.7, height = 3.95)
  ggsave(file.path(dir_figures, paste0(file_name, ".svg")), plot = p,
         width = 10.7, height = 3.95)
}

reg_rate  <- filter(comparison, variable %in% "Registration rate")
leaners   <- filter(comparison, variable %in% c("Democratic leaners", "Republican leaners"))
political <- filter(comparison, var_type %in% "politics",
                    !variable %in% c("Registration rate", "Democratic leaners",
                                     "Republican leaners"))
issues    <- filter(comparison, var_type %in% "issues")
economics <- filter(comparison, var_type %in% "economics")

## Figures C1-C5: full MRP vs. models without place and region error terms
comparison_plot(reg_rate, "nol2", reg_axes = TRUE, file_name = "mrp_v_nol2_reg",
                title = "Registration rates: Models with and without place-level error term")
comparison_plot(leaners, "nol2", file_name = "mrp_v_nol2_leaners",
                title = "Independent leaners: Models with and without place-level error term")
comparison_plot(political, "nol2", file_name = "mrp_v_nol2_political",
                title = "Political variables: Models with and without place-level error term")
comparison_plot(issues, "nol2", file_name = "mrp_v_nol2_issues",
                title = "Issue variables: Models with and without place-level error term")
comparison_plot(economics, "nol2", file_name = "mrp_v_nol2_economics",
                title = "Economic variables: Models with and without place-level error term")

## Figures C6-C10: full MRP vs. unmodeled survey means
comparison_plot(reg_rate, "svy", reg_axes = TRUE, file_name = "mrp_v_unmod_reg",
                size_label = "log(cvap)",
                title = "Registration rates: MRP vs. unmodeled data")
comparison_plot(leaners, "svy", file_name = "mrp_v_unmod_leaners",
                title = "Independent leaners: MRP vs. unmodeled data")
comparison_plot(political, "svy", file_name = "mrp_v_unmod_political",
                title = "Political variables: MRP vs. unmodeled data")
comparison_plot(issues, "svy", file_name = "mrp_v_unmod_issues",
                title = "Issue variables: MRP vs. unmodeled data")
comparison_plot(economics, "svy", file_name = "mrp_v_unmod_economics",
                title = "Economic variables: MRP vs. unmodeled data")
