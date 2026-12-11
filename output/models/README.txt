FITTED MODELS -- NOT INCLUDED

The fitted brms models are not included because each model object stores the
respondent-level survey data it was estimated on, and those data cannot be
released publicly.

The scripts write and read these files here:

  model_<outcome>.rds          Full multilevel models
                               (written by syntax/05_model_runs.R)
  model_<outcome>_nol2.rds     Comparison models without place and region
                               error terms
                               (written by syntax/06_model_runs_no_l2_error.R)

for these 16 outcomes: reg, dem, rep, demln, repln, lib, con, trump_app_reg,
big_gov, immg_ben, climate_state, abort_legal, bad_times, worry_bills,
housing_prob, worry_house.

Everything computed from the models that appears in the report is included:
the place estimates (output/estimates), the figures (output/figures), and the
model tables (output/tables).
