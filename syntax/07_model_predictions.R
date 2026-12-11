################################################################################
# California's Political Geography 2026 -- replication files
# 07_model_predictions.R
#
# PURPOSE
#   Turns the fitted models into place-level estimates (the poststratification
#   step, the "P" in MRP) and draws the report's figures.
#
#   For each model, the script predicts the probability of the outcome for
#   every type of adult in every place (the "cells" of the 2024 ACS), then
#   averages those predictions within each place, weighting each cell by the
#   number of adults it represents. This is done for each of the 1,000
#   posterior draws; the place estimate is the mean across draws and its
#   standard error is the standard deviation across draws.
#
# INPUT
#   output/models/model_<outcome>.rds        from 05_model_runs.R
#   output/models/model_<outcome>_nol2.rds   from 06_model_runs_no_l2_error.R
#       (restricted -- not included; see the README)
#   data/derived/census_weights_ca.csv       from 01_cell_weights.R
#       (not included: it is built from the IPUMS extract, which must be
#       downloaded first; see data/public/ipums/README.md)
#   data/derived/crosswalks/puma_to_place.csv  from 03_place_id_merge.R
#   data/derived/level2.csv                  from 04_level2_formatting.R
#   data/public/places/2020block_ca_lean2_join/   place boundaries (shapefile)
#   data/public/places/place_names.csv       place names
#   data/public/other/place_estimates_housing_prob_2020.csv
#       place estimates of "housing a big problem" from the 2020 edition of the
#       report (for Figure 16)
#   data/public/other/ca_dpres_by_region_1968_2024.csv
#       Democratic share of the two-party presidential vote by region,
#       1968-2024 (for Figure 1)
#
# OUTPUT
#   output/estimates/survey_by_place.csv
#       MRP estimate and standard error for every model, by place, plus the
#       place-level file. Columns ending in "_nol2" are from the comparison
#       models without place and region error terms.
#   output/estimates/pol_geog_figures_data.csv
#       The place-level values mapped in Figures 2-17.
#   output/estimates/map_data_educ_inc.csv
#       The place-level values mapped in Figures D1-D3.
#   output/figures/   (each figure is saved as .jpg and .svg)
#
#   REPORT FIGURE                                            FILE IN output/figures/
#   Figure 1   Presidential vote by region, 1968-2024        ca_dpres_by_region_1968_2024
#   Figure 2   2024 presidential vote by place               map_dpvote
#   Figure 3   Figure 2, places sized by citizen population  map_dpvote_cartogram
#   Figure 4   Liberal                                       map_lib
#   Figure 5   Conservative                                  map_con
#   Figure 6   Independents leaning Democratic               map_demlnpc2
#   Figure 7   Independents leaning Republican               map_replnpc2
#   Figure 8   Trump approval among registered voters        map_trump_app_reg2
#   Figure 9   Prefer a larger government                    map_big_gov
#   Figure 10  Immigrants are a benefit                      map_immg_ben
#   Figure 11  Favor state action on climate change          map_climate_state
#   Figure 12  Abortion should be legal                      map_abort_legal
#   Figure 13  Bad economic times ahead                      map_bad_times
#   Figure 14  Worry about paying bills                      map_worry_bills
#   Figure 15  Housing a big problem                         map_housing_prob
#   Figure 16  Change in "housing a big problem" since 2020  comparison_housing_prob
#   Figure 17  Worry about the cost of housing               map_worry_house
#   Technical Appendix
#   Figure D1  College graduates                             map_collgrad
#   Figure D2  Lower income                                  map_low_inc
#   Figure D3  Higher income                                 map_hi_inc
#
#   The published figures may differ cosmetically (fonts, colors, layout) from
#   the files this script writes.
#
# HOW TO RUN
#   Run from the root of the replication folder:  Rscript syntax/07_model_predictions.R
#
#   Only section 2 needs the fitted models. Without them, every figure can
#   still be drawn from the copy of output/estimates/survey_by_place.csv that
#   is included in this folder: run section 1, skip section 2 and in its place
#   run
#     place_estimates <- read_csv("output/estimates/survey_by_place.csv")
#   and then run sections 3-7. (Section 1 needs census_weights_ca.csv, so
#   download the IPUMS extract and run 01_cell_weights.R first.)
################################################################################

library(tidyverse)
library(brms)
library(sf)
library(scales)
library(cowplot)
library(cartogram)

dir_public    <- "data/public"
dir_derived   <- "data/derived"
dir_models    <- "output/models"
dir_estimates <- "output/estimates"
dir_figures   <- "output/figures"

#####################################
## 1. Poststratification cells     ##
#####################################

l2 <- read_csv(file.path(dir_derived, "level2.csv"),
               col_types = cols(.default = col_double()))

puma_to_place <- read_csv(file.path(dir_derived, "crosswalks", "puma_to_place.csv"),
                          col_types = "cdd")

census <- read_csv(file.path(dir_derived, "census_weights_ca.csv"),
                   col_types = cols(.default = col_double())) %>%
  mutate(puma = str_pad(PUMA, 5, pad = "0")) %>%
  left_join(puma_to_place, by = "puma")

# One row per combination of place and the demographic predictors used in the
# models; n is the number of adults the cell represents (the sum of the IPUMS
# person weights). The place-level predictors are attached to every cell.
cells <- census %>%
  mutate(female        = female == 1,
         nhw           = nhw == 1,
         age_35_44     = age_35_44 == 1,
         age_45_plus   = age_45_plus == 1,
         educ_sc       = educ_sc == 1,
         educ_collgrad = educ_collgrad == 1,
         cit2          = cit2 == 1,
         own           = own == 1,
         sc_35_44         = educ_sc & age_35_44,
         sc_45_plus       = educ_sc & age_45_plus,
         collgrad_35_44   = educ_collgrad & age_35_44,
         collgrad_45_plus = educ_collgrad & age_45_plus) %>%
  group_by(place_id, region, female, nhw, age_35_44, age_45_plus, educ_sc,
           educ_collgrad, sc_35_44, sc_45_plus, collgrad_35_44,
           collgrad_45_plus, own, cit2) %>%
  dplyr::summarize(n = sum(perwt), .groups = "drop") %>%
  left_join(l2, by = c("place_id", "region")) %>%
  arrange(place_id)

#####################################
## 2. Place estimates              ##
#####################################

outcomes <- c("reg", "dem", "rep", "demln", "repln", "lib", "con",
              "trump_app_reg", "big_gov", "immg_ben", "climate_state",
              "abort_legal", "bad_times", "worry_bills", "housing_prob",
              "worry_house")

# The full models, then the comparison models without place/region error terms
model_names <- c(outcomes, paste0(outcomes, "_nol2"))

# Outcomes that are defined only for registered voters. Their models were
# estimated on citizens only, with no citizenship predictor. Their estimates
# are computed over adult citizens only, so they are shares of adult citizens.
#
# NOTE: this is kept exactly as it was run for the report. The citizen-only
# restriction is applied by matching on the model's name, so it applies to the
# six full models listed here but not to their "_nol2" counterparts; the
# "_nol2" estimates for these six outcomes are averages over all adults.
reg_outcomes <- c("reg", "dem", "rep", "repln", "demln", "trump_app_reg")

predict_by_place <- function(model_name, data) {
  print(model_name)
  m <- readRDS(file.path(dir_models, paste0("model_", model_name, ".rds")))
  if (model_name %in% reg_outcomes) {
    data <- filter(data, cit2)
  }
  # Predicted probability for every cell (columns) in every posterior draw (rows)
  var_hat <- posterior_epred(m, newdata = data, allow_new_levels = F)
  # Weighted average of the cells within each place, draw by draw
  p <- model.matrix(~ factor(data$place_id) - 1)
  colnames(p) <- 1:46
  wp  <- p * as.vector(data$n)
  num <- var_hat %*% wp
  den <- rep(1, ncol(var_hat)) %*% wp
  var_hat_w <- sweep(num, 2, den, "/")
  # Mean and standard deviation across draws
  tibble(place_id = 1:46,
         est = apply(var_hat_w, 2, mean),
         se  = apply(var_hat_w, 2, sd)) %>%
    dplyr::rename("{model_name}" := est, "{model_name}_se" := se)
}

place_estimates <- lapply(model_names, predict_by_place, cells) %>%
  reduce(left_join, by = "place_id") %>%
  left_join(l2, by = "place_id")

write_csv(place_estimates, file.path(dir_estimates, "survey_by_place.csv"))

#####################################
## 3. Map data                     ##
#####################################

# 2020 estimates of "housing a big problem," for the change map in Figure 16
housing_2020 <- read_csv(file.path(dir_public, "other",
                                   "place_estimates_housing_prob_2020.csv"),
                         show_col_types = FALSE) %>%
  dplyr::select(place_id, housing_prob_2020 = housing_prob)

# Education and income from the 2024 ACS, for Figures D1-D3: college graduates,
# adults with family incomes at or below 200 percent of the poverty level, and
# adults with family incomes above 500 percent of the poverty level, each as a
# weighted share of all adults.
educ_inc <- census %>%
  group_by(place_id) %>%
  dplyr::summarize(educ_collgrad = weighted.mean(educ_collgrad, w = perwt),
                   low_inc = weighted.mean(POVERTY <= 200, w = perwt),
                   hi_inc  = weighted.mean(POVERTY > 500, w = perwt))

# Place boundaries: the shapefile has one polygon per block group, so block
# groups are merged into places (n is the number of block groups in the place).
# The place estimates are then attached, along with the shares that are
# computed from more than one model:
#   indoth          independents: registered voters who are not registered as
#                   Democrats or Republicans
#   demlnpc2        Democratic-leaning independents as a share of independents
#   replnpc2        Republican-leaning independents as a share of independents
#   trump_app_reg2  Trump approvers as a share of registered voters
place_lines <- st_read(file.path(dir_public, "places", "2020block_ca_lean2_join",
                                 "2020block_ca_lean2_join.shp")) %>%
  dplyr::rename(place_id = geo_new3_G) %>%
  filter(!place_id == 0) %>%
  group_by(place_id) %>%
  tally() %>%
  left_join(place_estimates, by = "place_id") %>%
  left_join(read_csv(file.path(dir_public, "places", "place_names.csv"),
                     show_col_types = FALSE), by = "place_id") %>%
  mutate(indoth         = reg - dem - rep,
         demlnpc2       = demln / indoth,
         replnpc2       = repln / indoth,
         trump_app_reg2 = trump_app_reg / reg) %>%
  left_join(housing_2020, by = "place_id") %>%
  mutate(housing_prob_change = housing_prob - housing_prob_2020) %>%
  left_join(educ_inc, by = "place_id")

# The values behind the figures
place_lines %>%
  st_drop_geometry() %>%
  dplyr::select(place_id, place_name, dpvote, cvap, lib, con, demlnpc2, replnpc2,
                trump_app_reg2, big_gov, immg_ben, climate_state, abort_legal,
                bad_times, worry_bills, housing_prob, housing_prob_change,
                worry_house) %>%
  write_csv(file.path(dir_estimates, "pol_geog_figures_data.csv"))

place_lines %>%
  st_drop_geometry() %>%
  dplyr::select(place_id, place_name, n, educ_collgrad, low_inc, hi_inc) %>%
  write_csv(file.path(dir_estimates, "map_data_educ_inc.csv"))

# Close-ups of the Bay Area and Los Angeles for the map insets
bay_bbox <- sf::st_bbox(c(xmin = -123.2, xmax = -121.5, ymin = 37.0, ymax = 38.5),
                        crs = st_crs(place_lines))
la_bbox  <- sf::st_bbox(c(xmin = -119.0, xmax = -117.5, ymin = 33.5, ymax = 34.9),
                        crs = st_crs(place_lines))
bay_sf <- sf::st_crop(place_lines, bay_bbox)
la_sf  <- sf::st_crop(place_lines, la_bbox)

#####################################
## 4. Mapping functions            ##
#####################################

# Color scales. Survey and Census maps use a binned "plasma" scale; the
# presidential vote maps use a binned red-white-blue scale centered at 50%.
plasma_scale <- function(lim, brk) {
  scale_fill_viridis_b(limits = lim, breaks = brk, name = NULL, option = "plasma",
                       na.value = "grey75",
                       labels = scales::percent_format(accuracy = 1))
}

vote_scale <- function() {
  scale_fill_steps2(low = "red", mid = "white", high = "darkblue", midpoint = 0.5,
                    breaks = seq(0.3, 0.9, by = 0.1), limits = c(0.3, 0.9),
                    labels = scales::percent_format(accuracy = 1),
                    name = "Democratic share")
}

# Where the statewide map and the two insets sit on the page (x, y, width,
# height, as shares of the page), and the size of the saved file in inches.
layouts <- list(
  square = list(main = c(0.25, 0.08, 0.75, 0.90), bay = c(0, 0.38, 0.3, 0.4),
                la = c(0.2, 0, 0.3, 0.4), width = 7, height = 7),
  wide   = list(main = c(0.22, 0.08, 0.75, 0.90), bay = c(0.21, 0.38, 0.3, 0.4),
                la = c(0.28, 0, 0.3, 0.4), width = 10.7, height = 3.95)
)

save_figure <- function(plot, name, width, height) {
  ggsave(file.path(dir_figures, paste0(name, ".jpg")), plot = plot,
         width = width, height = height)
  ggsave(file.path(dir_figures, paste0(name, ".svg")), plot = plot,
         width = width, height = height)
}

# Draws a statewide map of `outcome` with Bay Area and Los Angeles insets and
# saves it as <file_name>.jpg and <file_name>.svg.
#   fill_scale  a function that returns the color scale
#   layout      "square" or "wide" (see `layouts`)
mapper <- function(outcome, fill_scale, file_name = paste0("map_", outcome),
                   layout = "square") {
  lay <- layouts[[layout]]

  p_main <- place_lines %>%
    ggplot(aes(fill = .data[[outcome]])) +
    geom_sf(color = "white", linetype = 1, lwd = 0.25) +
    fill_scale() +
    theme_void() +
    theme(plot.margin = margin(0, 0, 0, 0))

  inset <- function(data, title) {
    data %>%
      ggplot(aes(fill = .data[[outcome]])) +
      geom_sf(color = "white", linetype = 1, lwd = 0.25) +
      fill_scale() +
      labs(title = title) +
      theme_void() +
      theme(legend.position = "none",
            plot.title = element_text(hjust = 0.5))
  }

  p <- ggdraw() +
    draw_plot(p_main, x = lay$main[1], y = lay$main[2],
              width = lay$main[3], height = lay$main[4]) +
    draw_plot(inset(bay_sf, "Bay Area"), x = lay$bay[1], y = lay$bay[2],
              width = lay$bay[3], height = lay$bay[4]) +
    draw_plot(inset(la_sf, "Los Angeles"), x = lay$la[1], y = lay$la[2],
              width = lay$la[3], height = lay$la[4])

  save_figure(p, file_name, lay$width, lay$height)
  print(paste0(file_name, " is done"))
}

##############################################
## 5. Figures 1-3: presidential vote        ##
##############################################

# Figure 1: Democratic share of the two-party presidential vote by region,
# 1968-2024. The 2024 values are the regional percentages quoted in the text.
p <- read_csv(file.path(dir_public, "other", "ca_dpres_by_region_1968_2024.csv"),
              show_col_types = FALSE)[, -1] %>%
  ggplot(aes(x = year, y = dpvote, color = regions)) +
  geom_line(linewidth = 1) +
  labs(y = "Presidential Vote", x = "") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_x_continuous(breaks = seq(1968, 2024, by = 4))
save_figure(p, "ca_dpres_by_region_1968_2024", width = 18.2, height = 6.65)

# Figure 2: 2024 presidential vote by place
mapper("dpvote", vote_scale, layout = "wide")

# Figure 3: the same map with each place resized in proportion to its citizen
# voting-age population (a cartogram)
carto_map <- place_lines %>%
  st_transform(5070) %>%
  cartogram_cont(weight = "cvap", itermax = 10)

p <- carto_map %>%
  ggplot(aes(fill = dpvote)) +
  geom_sf(color = "white", linetype = 1, lwd = 0.25) +
  vote_scale() +
  theme_void()
save_figure(p, "map_dpvote_cartogram", width = 10.7, height = 3.95)

##############################################
## 6. Figures 4-17: survey estimates        ##
##############################################

# Each map shows the estimated share of adults in each place, except where
# noted. `lim` and `brk` are the limits and bin edges of the color scale.
survey_maps <- list(
  list(outcome = "lib",            lim = c(0.1, 0.6), brk = seq(0.1, 0.6, by = 0.1)),  # Figure 4
  list(outcome = "con",            lim = c(0.1, 0.6), brk = seq(0.1, 0.6, by = 0.1)),  # Figure 5
  list(outcome = "demlnpc2",       lim = c(0, 0.7),   brk = seq(0, 0.6, by = 0.1)),    # Figure 6 (share of independents)
  list(outcome = "replnpc2",       lim = c(0, 0.7),   brk = seq(0, 0.6, by = 0.1)),    # Figure 7 (share of independents)
  list(outcome = "trump_app_reg2", lim = c(0.1, 0.6), brk = seq(0.1, 0.6, by = 0.1)),  # Figure 8 (share of registered voters)
  list(outcome = "big_gov",        lim = c(0.2, 0.7), brk = seq(0.2, 0.7, by = 0.1)),  # Figure 9
  list(outcome = "immg_ben",       lim = c(0.4, 0.9), brk = seq(0.4, 0.9, by = 0.1)),  # Figure 10
  list(outcome = "climate_state",  lim = c(0.4, 0.9), brk = seq(0.4, 0.9, by = 0.1)),  # Figure 11
  list(outcome = "abort_legal",    lim = c(0.4, 0.9), brk = seq(0.4, 0.9, by = 0.1)),  # Figure 12
  list(outcome = "bad_times",      lim = c(0.5, 1),   brk = seq(0.5, 1, by = 0.1)),    # Figure 13
  list(outcome = "worry_bills",    lim = c(0, 0.5),   brk = seq(0, 0.5, by = 0.1)),    # Figure 14
  list(outcome = "housing_prob",   lim = c(0.4, 0.9), brk = seq(0.4, 0.9, by = 0.1)),  # Figure 15
  list(outcome = "worry_house",    lim = c(0, 0.5),   brk = seq(0, 0.5, by = 0.1))     # Figure 17
)

for (v in survey_maps) {
  mapper(v$outcome, function() plasma_scale(v$lim, v$brk))
}

# Figure 16: change in the share saying housing is a big problem, 2026
# estimate minus the estimate in the 2020 edition of the report
mapper("housing_prob_change",
       function() plasma_scale(c(-0.2, 0.2), seq(-0.2, 0.2, by = 0.1)),
       file_name = "comparison_housing_prob")

########################################################
## 7. Figures D1-D3: education and income (appendix)  ##
########################################################

census_scale <- function() plasma_scale(c(0.1, 0.7), seq(0.1, 0.7, by = 0.1))

mapper("educ_collgrad", census_scale, file_name = "map_collgrad", layout = "wide")  # Figure D1
mapper("low_inc",       census_scale, layout = "wide")                              # Figure D2
mapper("hi_inc",        census_scale, layout = "wide")                              # Figure D3
