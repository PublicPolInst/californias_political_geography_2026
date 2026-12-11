RESTRICTED DATA -- NOT INCLUDED

The PPIC Statewide Survey respondent-level data used in the report cannot be
released publicly, so this folder is empty.

With access to the survey data, the scripts expect these files here:

  all.agg_thru 2025.sav        Cumulative PPIC Statewide Survey file, all
                               surveys through 2025
                               (input to syntax/02_formatting_cumulative_file.R)
  2025.10.28.sav               October 2025 PPIC Statewide Survey
                               (input to syntax/02_formatting_cumulative_file.R)

and write these files here:

  pol_geog_surveys.rds         The surveys and questions used in the report
                               (written by syntax/02_formatting_cumulative_file.R)
  pol_geog_model_data.rds      The same respondents with places and place-level
                               predictors attached (written by
                               syntax/05_model_runs.R)
