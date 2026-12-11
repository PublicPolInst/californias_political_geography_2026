################################################################################
# California's Political Geography 2026 -- replication files
# 09_appendix_table_formatting.R
#
# PURPOSE
#   Formats the results of the 16 multilevel models as the tables in Technical
#   Appendix B. Each table reports, for every model parameter, the posterior
#   mean ("Coefficient Estimate"), the 95% interval, the effective sample size
#   ("Effective N"), and the R-hat convergence statistic, followed by the
#   number of survey respondents the model was estimated on ("Total N").
#
# INPUT (restricted -- not included; see the README)
#   output/models/model_<outcome>.rds   from 05_model_runs.R
#
# OUTPUT
#   output/tables/table_B1_reg.txt ... table_B16_worry_house.txt
#       One tab-delimited file per table, ready to paste into a document.
#       The tables are also printed to the console.
#
#   APPENDIX TABLE                                                   OUTCOME
#   Table B1   Registered voter                                      reg
#   Table B2   Democratic registered voter                           dem
#   Table B3   Republican registered voter                           rep
#   Table B4   Independent leaning Democratic                        demln
#   Table B5   Independent leaning Republican                        repln
#   Table B6   Liberal                                               lib
#   Table B7   Conservative                                          con
#   Table B8   Trump approval among registered voters                trump_app_reg
#   Table B9   Favors larger government with higher taxes and
#              more services                                         big_gov
#   Table B10  Immigrants are a benefit                              immg_ben
#   Table B11  Favors California state action on climate change      climate_state
#   Table B12  Abortion should be mostly or entirely legal           abort_legal
#   Table B13  Bad economic times expected in the next year          bad_times
#   Table B14  Worries about paying bills                            worry_bills
#   Table B15  Housing a big problem in area                         housing_prob
#   Table B16  Worries about paying housing costs                    worry_house
#
# HOW TO RUN
#   Run from the root of the replication folder:
#     Rscript syntax/09_appendix_table_formatting.R
################################################################################

library(brms)
library(dplyr)
library(stringr)
library(tibble)

dir_models <- "output/models"
dir_tables <- "output/tables"

# Row labels. The first group are the individual-level predictors; the second
# group are the place-level predictors, labeled as in the appendix tables.
# (regelig, demelig, and repelig are the official registration totals -- all
# registered voters, Democrats, and Republicans -- each divided by the place's
# citizen voting-age population; see 04_level2_formatting.R.)
name_map <- c(
  "femaleTRUE"           = "Female",
  "nhwTRUE"              = "Non-Hispanic white",
  "ownTRUE"              = "Homeowner",
  "age_35_44TRUE"        = "Age 35-44",
  "age_45_plusTRUE"      = "Age 45 and older",
  "educ_scTRUE"          = "Some college",
  "educ_collgradTRUE"    = "College graduate",
  "sc_35_44TRUE"         = "Some college X Age 35-44",
  "sc_45_plusTRUE"       = "Some college X Age 45 and older",
  "collgrad_35_44TRUE"   = "College graduate X Age 35-44",
  "collgrad_45_plusTRUE" = "College graduate X Age 45 and older",
  "cit2TRUE"             = "Citizen",
  "regelig"     = "Official place registration rate",
  "demelig"     = "Official Democratic registration as a share of registered",
  "repelig"     = "Official Republican registration as a share of registered",
  "pcleeporter" = "Lee/Porter share of Senate vote (Primary 2024)",
  "dpvote"      = "Democratic share of presidential vote (Fall 2024)",
  "dgvote"      = "Democratic share of 2022 gubernatorial vote",
  "env_p4"      = "Yes vote on Proposition 4 (Fall 2024)",
  "abort_p1"    = "Yes vote on Proposition 1 (Fall 2022)",
  "home_val_md" = "Median home value in area"
)

# Builds the table for one fitted model.
#   fit                 a brms model from 05_model_runs.R
#   hierarchical_start  the name of the model's first place-level predictor;
#                       rows from this predictor on are listed under
#                       "HIERARCHICAL PARAMETERS"
make_brms_table <- function(fit, hierarchical_start) {

  draws <- as.data.frame(fit)

  # Keep the regression coefficients (b_...) and the standard deviations of the
  # region and place intercepts (sd_...__Intercept)
  vars_keep <- names(draws)[
    str_detect(names(draws), "^b_") |
      str_detect(names(draws), "^sd_.*__Intercept$")
  ]

  # Posterior mean and 95% interval of each parameter
  s <- lapply(vars_keep, function(v) {
    x <- draws[[v]]
    data.frame(
      variable = v,
      Estimate = mean(x, na.rm = TRUE),
      l95 = as.numeric(stats::quantile(x, 0.025, na.rm = TRUE)),
      u95 = as.numeric(stats::quantile(x, 0.975, na.rm = TRUE)),
      stringsAsFactors = FALSE
    )
  }) |>
    bind_rows()

  # Convergence diagnostics: R-hat and (bulk) effective sample size
  diag_tbl <- posterior::summarise_draws(posterior::as_draws_df(fit)) |>
    as.data.frame() |>
    dplyr::select(variable, rhat, ess_bulk) |>
    dplyr::rename(Rhat = rhat, ESS = ess_bulk)

  out <- s |>
    left_join(diag_tbl, by = "variable") |>
    mutate(raw_name = case_when(
      variable == "b_Intercept" ~ "Intercept",
      str_detect(variable, "^b_") ~ str_remove(variable, "^b_"),
      TRUE ~ variable
    ))

  # Coefficients in the order they appear in the model formula
  fixef_names <- c("Intercept", rownames(brms::fixef(fit)))

  fixed_part <- out |>
    filter(str_detect(variable, "^b_")) |>
    mutate(order = match(raw_name, fixef_names)) |>
    arrange(order)

  random_part <- out |>
    filter(str_detect(variable, "^sd_.*__Intercept$"))

  intercept_row <- filter(fixed_part, raw_name == "Intercept")
  other_fixed   <- filter(fixed_part, raw_name != "Intercept")

  if (!hierarchical_start %in% other_fixed$raw_name) {
    stop("hierarchical_start was not found among the fixed-effect parameter names.")
  }

  # Split the coefficients into individual-level and place-level predictors
  split_idx <- match(hierarchical_start, other_fixed$raw_name)
  individual_rows         <- other_fixed[seq_len(split_idx - 1), , drop = FALSE]
  hierarchical_fixed_rows <- other_fixed[split_idx:nrow(other_fixed), , drop = FALSE]

  translate_names <- function(x) {
    out <- unname(name_map[x])
    out[is.na(out)] <- x[is.na(out)]
    out
  }

  intercept_row           <- mutate(intercept_row, Parameter = "Intercept")
  individual_rows         <- mutate(individual_rows, Parameter = translate_names(raw_name))
  hierarchical_fixed_rows <- mutate(hierarchical_fixed_rows, Parameter = translate_names(raw_name))

  random_part <- random_part |>
    mutate(Parameter = case_when(
      str_detect(variable, "^sd_region__Intercept$") ~ "Region standard deviation",
      str_detect(variable, "^sd_region:place_id__Intercept$") ~ "Place standard deviation",
      TRUE ~ "sd(Intercept)"
    ))

  header_row <- function(label) {
    tibble(Parameter = label, Estimate = NA_real_, l95 = NA_real_, u95 = NA_real_,
           ESS = NA_real_, Rhat = NA_real_)
  }

  bind_rows(
    intercept_row,
    header_row("INDIVIDUAL-LEVEL PARAMETERS"),
    individual_rows,
    header_row("HIERARCHICAL PARAMETERS"),
    hierarchical_fixed_rows,
    random_part
  ) |>
    transmute(
      Parameter,
      Estimate = ifelse(is.na(Estimate), NA, sprintf("%.2f", Estimate)),
      `95% CI` = ifelse(is.na(l95) | is.na(u95), NA,
                        sprintf("[% .2f, % .2f]", l95, u95)),
      ESS  = ifelse(is.na(ESS), NA, as.character(round(ESS))),
      Rhat = ifelse(is.na(Rhat), NA, sprintf("%.2f", Rhat))
    ) |>
    # Number of respondents the model was estimated on
    bind_rows(tibble(Parameter = "Total N", Estimate = as.character(nobs(fit))))
}

# The models, in table order, with each model's first place-level predictor
vars <- list(
  list(table = "B1",  level1 = "reg",           level2 = "regelig"),
  list(table = "B2",  level1 = "dem",           level2 = "demelig"),
  list(table = "B3",  level1 = "rep",           level2 = "repelig"),
  list(table = "B4",  level1 = "demln",         level2 = "pcleeporter"),
  list(table = "B5",  level1 = "repln",         level2 = "dpvote"),
  list(table = "B6",  level1 = "lib",           level2 = "dpvote"),
  list(table = "B7",  level1 = "con",           level2 = "dpvote"),
  list(table = "B8",  level1 = "trump_app_reg", level2 = "dpvote"),
  list(table = "B9",  level1 = "big_gov",       level2 = "dgvote"),
  list(table = "B10", level1 = "immg_ben",      level2 = "dpvote"),
  list(table = "B11", level1 = "climate_state", level2 = "dpvote"),
  list(table = "B12", level1 = "abort_legal",   level2 = "abort_p1"),
  list(table = "B13", level1 = "bad_times",     level2 = "dpvote"),
  list(table = "B14", level1 = "worry_bills",   level2 = "home_val_md"),
  list(table = "B15", level1 = "housing_prob",  level2 = "home_val_md"),
  list(table = "B16", level1 = "worry_house",   level2 = "home_val_md")
)

for (v in vars) {
  m   <- readRDS(file.path(dir_models, paste0("model_", v$level1, ".rds")))
  tab <- make_brms_table(fit = m, hierarchical_start = v$level2)

  # Tab-delimited text, with blanks for the empty cells of the header rows
  tab_lines <- c(paste(names(tab), collapse = "\t"),
                 apply(tab, 1, function(x) paste(ifelse(is.na(x), "", x), collapse = "\t")))

  cat("\nTable ", v$table, ": ", v$level1, "\n", sep = "")
  cat(tab_lines, sep = "\n")
  writeLines(tab_lines, file.path(dir_tables,
                                  paste0("table_", v$table, "_", v$level1, ".txt")))
}
