# California's Political Geography 2026: replication files

These files reproduce the analysis in

> Eric McGhee, with research support from Jennifer Paluch. *California's Political Geography 2026.* Public Policy Institute of California, August 2026.
> Report: <https://www.ppic.org/publication/californias-political-geography/>
> Technical Appendix: <https://www.ppic.org/wp-content/uploads/0826emr-appendix.pdf>

The report estimates public opinion in 46 "places" in California (counties, groups of small counties, and subdivisions of large counties) using multilevel regression and poststratification (MRP). Survey responses from the PPIC Statewide Survey are modeled as a function of respondents' demographics and the place they live in, and the models are then used to predict opinion for the adult population of each place as measured by the 2024 American Community Survey.

## What is and is not included

**The PPIC Statewide Survey respondent-level data cannot be released publicly and are not in this folder.** The scripts that use the survey data are included in full, so that every step of how the data were formatted and modeled is documented, but they will run only for someone who has the survey files.

The fitted models are not included either, because a fitted `brms` model stores the survey data it was estimated on.

**The Census microdata come from IPUMS USA, which does not allow its data to be redistributed without permission, so they are not in this folder either.** They are free to download: `data/public/ipums/README.md` describes the one extract that is needed and how to get it.

Everything else is here:

| | Included? | Notes |
|---|---|---|
| All code | Yes | `syntax/` |
| Public input data (Census Bureau geography, Statewide Database, place definitions) | Yes | `data/public/` |
| IPUMS extract of the 2024 American Community Survey | **No** | to be downloaded into `data/public/ipums/`; see the README in that folder |
| Files built from public data alone | Yes, with one exception | `data/derived/`; can be rebuilt with scripts 01, 03, and 04. The exception is `census_weights_ca.csv`, the person-level file that script 01 builds from the IPUMS extract. |
| Survey data | **No** | would go in `data/restricted/` |
| Fitted models | **No** | would go in `output/models/` |
| Place-level estimates from the models | Yes | `output/estimates/` |
| Figures and model tables | Yes | `output/figures/`, `output/tables/` |

Without the survey data, but with the IPUMS extract, you can rebuild the public inputs (scripts 01, 03, 04) and redraw Figures 1-17 and D1-D3 from the included place-level estimates (script 07; its header explains how to skip the one section that needs the fitted models). With the survey data as well you can run everything.

## Folder layout

```
replication/
  README.md
  syntax/                 the nine scripts, numbered in the order they run
  data/
    public/               public input data, as downloaded
      census/             Census Bureau geographic relationship files
      ipums/              IPUMS USA extract of the 2024 American Community Survey
                          (not included; the README there says how to get it)
      statewide_database/ precinct-level election results and registration
      places/             definitions of the 46 places (shapefile, names, regions)
      other/              regional presidential vote, 1968-2024; 2020 report estimates
    restricted/           survey data (not included)
    derived/              files built by scripts 01, 03, and 04 (the file that
                          script 01 builds is not included)
  output/
    models/               fitted models (not included)
    estimates/            place-level estimates and the data behind the figures
    figures/              every figure, as .jpg and .svg
    tables/               Technical Appendix tables B1-B16, tab-delimited
```

## The scripts

Run the scripts in numerical order from the root of this folder (the folder that contains this README), for example `Rscript syntax/01_cell_weights.R`. Each script begins with a header that lists its inputs, its outputs, and the part of the report it produces.

| Script | What it does | Needs survey data? |
|---|---|---|
| `01_cell_weights.R` | Formats the 2024 ACS microdata used for poststratification | No (needs the IPUMS extract) |
| `02_formatting_cumulative_file.R` | Extracts the surveys and questions used in the report from the cumulative PPIC Statewide Survey file | **Yes** |
| `03_place_id_merge.R` | Builds the crosswalks from ZIP codes, PUMAs, and precincts to the 46 places | No |
| `04_level2_formatting.R` | Builds the place-level file: election results, registration, and Census measures for each place | No (needs the IPUMS extract) |
| `05_model_runs.R` | Estimates the 16 multilevel models; computes the statewide percentages quoted in the text | **Yes** |
| `06_model_runs_no_l2_error.R` | Estimates the 16 comparison models without place and region error terms | **Yes** |
| `07_model_predictions.R` | Poststratifies the models to get place estimates; draws Figures 1-17 and D1-D3 | Needs the fitted models for the estimates (section 2); the figures can be drawn from the included estimates. Needs the file that script 01 builds from the IPUMS extract. |
| `08_model_validations.R` | Draws the model comparison figures, C1-C10 | **Yes** (the unmodeled survey means in Figures C6-C10 are computed from the survey data) |
| `09_appendix_table_formatting.R` | Formats the model results as Tables B1-B16 | Needs the fitted models |

Before running script 01, download the IPUMS extract described in `data/public/ipums/README.md` and put its two files in `data/public/ipums/`.

Scripts 05 and 06 are the slow ones. In test runs on a 14-core laptop, a full model took 3 to 6 minutes when it had about 6,000 respondents and about 22 minutes when it had about 34,000 (seven of the 16 models are that large), so expect script 05 to take a few hours. The comparison models in script 06 took a minute or two each. Both scripts can be run in the background from a terminal. On a Mac, `caffeinate -i` keeps the computer awake until they finish:

```
caffeinate -i Rscript syntax/05_model_runs.R > output/models/model_runs_log.txt 2>&1 &
```

## Where each result in the report comes from

### Main report

| Report | Content | Produced by | Output file |
|---|---|---|---|
| Figure 1 | Presidential vote by region, 1968-2024 | `07_model_predictions.R`, section 5 | `output/figures/ca_dpres_by_region_1968_2024` |
| Figure 2 | 2024 presidential vote by place | 07, section 5 | `map_dpvote` |
| Figure 3 | Figure 2 with places sized by citizen voting-age population | 07, section 5 | `map_dpvote_cartogram` |
| Figure 4 | Liberal | 07, section 6 | `map_lib` |
| Figure 5 | Conservative | 07, section 6 | `map_con` |
| Figure 6 | Independents who lean Democratic | 07, section 6 | `map_demlnpc2` |
| Figure 7 | Independents who lean Republican | 07, section 6 | `map_replnpc2` |
| Figure 8 | Trump approval among registered voters | 07, section 6 | `map_trump_app_reg2` |
| Figure 9 | Prefer a larger government | 07, section 6 | `map_big_gov` |
| Figure 10 | Immigrants are a benefit | 07, section 6 | `map_immg_ben` |
| Figure 11 | Favor state action on climate change | 07, section 6 | `map_climate_state` |
| Figure 12 | Abortion should be legal | 07, section 6 | `map_abort_legal` |
| Figure 13 | Bad economic times ahead | 07, section 6 | `map_bad_times` |
| Figure 14 | Worry about paying bills | 07, section 6 | `map_worry_bills` |
| Figure 15 | Housing a big problem | 07, section 6 | `map_housing_prob` |
| Figure 16 | Change in "housing a big problem" since the 2020 report | 07, section 6 | `comparison_housing_prob` |
| Figure 17 | Worry about the cost of housing | 07, section 6 | `map_worry_house` |

The numbers behind Figures 2-17 are in `output/estimates/pol_geog_figures_data.csv`; statements in the text about particular places (for example, which places have the highest or lowest values) come from that file. The published figures may differ cosmetically (fonts, colors, layout) from the files the scripts write.

Numbers quoted in the text of the report:

| Report section | Statistic | Value in the report | Source |
|---|---|---|---|
| Party and Ideology | Democratic share of the major-party presidential vote in 2024, by region | 74% Bay Area, 67% Los Angeles, 56% central and south coast, 49% interior | the 2024 rows of `data/public/other/ca_dpres_by_region_1968_2024.csv` (the data plotted in Figure 1) |
| Ideology | Liberal; conservative | 32%; 25% | `05_model_runs.R`, section 5 |
| The Politics of Independents | Independents who lean Democratic, lean neither way, lean Republican | 35%, 43%, 22% | 05, section 5 |
| Taxing and Spending | Prefer a larger government | 45% | 05, section 5 |
| Immigration | Immigrants are a benefit | 68% | 05, section 5 |
| Climate Change | Support state action on climate change | 65% | 05, section 5 |
| Abortion | Abortion should be legal in all or most cases | 70% | 05, section 5 |
| Economic Outlook | Bad economic times ahead | "three-quarters" (74%) | 05, section 5 |
| Overall Expenses | Worry about paying bills | "about two in ten" (22%) | 05, section 5 |
| Housing | Housing is a big problem | "about seven in ten" (71%) | 05, section 5 |
| Housing | Worry about the cost of housing | 27% | 05, section 5 |

Section 5 of script 05 prints these percentages to the console (or to the log file, if the script is run in the background). They are weighted percentages from the pooled surveys, not model estimates. A few other numbers in the text are not computed by these scripts: the statewide presidential vote (60 percent Democratic), the share of voters registered as independents (23 percent), and Trump's statewide approval in individual surveys come from official election and registration statistics and from published PPIC Statewide Survey results.

### Technical Appendix

| Appendix | Content | Produced by | Output file |
|---|---|---|---|
| Appendix A | The model and the poststratification | `05_model_runs.R` (model), `07_model_predictions.R`, sections 1-2 (poststratification) | |
| Figure A1 | Key to the 46 places | Not produced by these scripts. The place boundaries are in `data/public/places/`. | |
| Tables B1-B16 | Results of the 16 models | `09_appendix_table_formatting.R` | `output/tables/table_B1_reg.txt` ... `table_B16_worry_house.txt` |
| Figures C1-C5 | MRP estimates vs. models without place and region error terms | `06_model_runs_no_l2_error.R` (models), `08_model_validations.R` (figures) | `output/figures/mrp_v_nol2_*` |
| Figures C6-C10 | MRP estimates vs. unmodeled survey means | `08_model_validations.R` | `output/figures/mrp_v_unmod_*` |
| Figures D1-D3 | College graduates, lower income, higher income | `07_model_predictions.R`, section 7 | `map_collgrad`, `map_low_inc`, `map_hi_inc` |

The models, the appendix table each one fills, and the report figure each one feeds:

| Outcome (variable name) | Place-level predictor | Table | Figure |
|---|---|---|---|
| Registered to vote (`reg`) | Official registration as a share of citizen voting-age population | B1 | denominator for 6, 7, 8 |
| Registered Democrat (`dem`) | Official Democratic registration as a share of CVAP | B2 | denominator for 6, 7 |
| Registered Republican (`rep`) | Official Republican registration as a share of CVAP | B3 | denominator for 6, 7 |
| Independent leaning Democratic (`demln`) | Lee/Porter share of 2024 primary Senate vote (see note 1 below) | B4 | 6 |
| Independent leaning Republican (`repln`) | Democratic share of 2024 presidential vote | B5 | 7 |
| Liberal (`lib`) | Democratic share of 2024 presidential vote | B6 | 4 |
| Conservative (`con`) | Democratic share of 2024 presidential vote | B7 | 5 |
| Approves of Trump and registered (`trump_app_reg`) | Democratic share of 2024 presidential vote | B8 | 8 |
| Prefers larger government (`big_gov`) | Democratic share of 2022 gubernatorial vote | B9 | 9 |
| Immigrants a benefit (`immg_ben`) | Democratic share of 2024 presidential vote | B10 | 10 |
| Favors state climate action (`climate_state`) | Democratic share of 2024 presidential vote; Yes on Proposition 4 (2024) | B11 | 11 |
| Abortion should be legal (`abort_legal`) | Yes on Proposition 1 (2022) | B12 | 12 |
| Bad economic times ahead (`bad_times`) | Democratic share of 2024 presidential vote | B13 | 13 |
| Worries about bills (`worry_bills`) | Median home value | B14 | 14 |
| Housing a big problem (`housing_prob`) | Median home value | B15 | 15, 16 |
| Worries about housing costs (`worry_house`) | Median home value | B16 | 17 |

## Data sources

### Public data (in `data/public/`)

| File(s) | Source |
|---|---|
| `ipums/` (**not included**) | IPUMS USA extract of the 2024 American Community Survey 1-year sample, one record per person: state, PUMA, age, sex, race, Hispanic origin, citizenship, education, poverty status, housing tenure, house value, and the person and household weights. `data/public/ipums/README.md` gives the exact samples, variables, and settings. <https://usa.ipums.org/usa/> |
| `census/tab2010_tab2020_st06_ca.txt` | Census Bureau 2010-to-2020 block relationship file for California. <https://www2.census.gov/geo/docs/maps-data/data/rel2020/t10t20/TAB2010_TAB2020_ST06.zip> |
| `census/tab20_zcta520_tabblock20_ca.txt` | Census Bureau 2020 ZCTA-to-block relationship file, **California rows only**. The national file is over 1 GB, so only the rows whose block ID begins with state FIPS code 06 are kept here; the header and columns are unchanged. National file: <https://www2.census.gov/geo/docs/maps-data/data/rel2020/zcta520/tab20_zcta520_tabblock20_natl.txt> |
| `census/2020_Census_Tract_to_2020_PUMA.txt` | Census Bureau 2020 tract-to-PUMA relationship file. <https://www2.census.gov/geo/docs/maps-data/data/rel2020/2020_Census_Tract_to_2020_PUMA.txt> |
| `statewide_database/state_g22_*`, `state_p24_*`, `state_g24_*` | Statewide Database (University of California, Berkeley): Statement of Vote by precinct, registration by precinct, and precinct-to-2020-block conversion files for the November 2022 general, March 2024 primary, and November 2024 general elections. <https://statewidedatabase.org/> |
| `places/2020block_ca_lean2_join/` | PPIC's definition of the 46 places: a shapefile of 2020 Census block groups, each assigned to a place (field `geo_new3_G`). |
| `places/place_names.csv`, `places/region_to_place.csv` | The name of each place and the region (1-8) it belongs to. |
| `other/ca_dpres_by_region_1968_2024.csv` | Democratic share of the two-party presidential vote in four regions of California, 1968-2024, compiled from county-level election returns. |
| `other/place_estimates_housing_prob_2020.csv` | Place-level estimates of the share saying housing is a big problem, from the 2020 edition of this report (McGhee 2020, *California's Political Geography 2020*). |

IPUMS asks users to cite the data and does not allow it to be redistributed without permission, which is why the extract is not included. The citation is: Steven Ruggles, Sarah Flood, Matthew Sobek, et al. *IPUMS USA: Version 16.0* [dataset]. Minneapolis, MN: IPUMS, 2025. <https://doi.org/10.18128/D010.V16.0>

### Restricted data (not included)

The PPIC Statewide Survey, 21 surveys fielded from November 2022 through December 2025. The surveys are conducted online by Ipsos using its KnowledgePanel; Technical Appendix A describes the methodology. `data/restricted/README.txt` lists the files the scripts expect.

## Software

The files were checked with R 4.4.3 and these packages: brms 2.22.0, rstan 2.32.7, tidyverse 2.0.0 (dplyr 1.1.4, ggplot2 3.5.2, readr 2.1.5, tidyr 1.3.1), srvyr 1.3.0, haven 2.5.4, ipumsr 0.8.1, sf 1.0-20, cowplot 1.1.3, cartogram 0.3.0, scales 1.3.0, foreign 0.8-88, posterior 1.6.0, and svglite 2.1.3 (for saving .svg files). `brms` needs a working Stan installation (rstan) and a C++ compiler.

## Notes for replicators

The scripts reproduce the analysis as it was run for the report. A few details of the code are worth knowing about when comparing it with the description in the Technical Appendix. Each is also marked with a `NOTE` in the script where it occurs.

1. **Lee/Porter share of the Senate vote** (`04_level2_formatting.R`). The place-level predictor in Table B4 is the votes for Barbara Lee and Katie Porter in the March 2024 Senate primary divided by the votes for the first nine of the eleven Democratic candidates in the Statewide Database file. The denominator leaves out Adam Schiff and John Rose, so the measure is the Lee + Porter share of votes for Democrats other than Schiff and Rose.
2. **Registration-based outcomes.** Models of registration, party registration, independents' leanings, and Trump approval among the registered are estimated on citizens only, and their place estimates are averages over adult citizens only (`07_model_predictions.R`). The quantities mapped in Figures 6-8 are ratios of these place estimates (for example, Democratic-leaning independents divided by all independents), computed from the posterior means.
3. **Comparison models** (`06_model_runs_no_l2_error.R`, Figures C1-C5). For four outcomes (bad economic times, worry about bills, housing a big problem, worry about housing costs) the comparison model's place-level predictors differ from those of the full model. For the six registration-based outcomes, the comparison models' place estimates are averages over all adults rather than adult citizens; this changes the RMSEs in Figures C1-C3 by 0.001 or less.
4. **`poor`** (`04_level2_formatting.R`) is the share of adults whose family income is exactly 100 percent of the poverty level. It is used only in two of the comparison models.
5. **Median home value** (`04_level2_formatting.R`), the place-level predictor in Tables B14-B16, is computed from person records: a home is counted once for each person who lives in it. It is the median, across people who live in owner-occupied homes, of the value of their home, not the median across homes. Across the 46 places the two are correlated at 0.995, and their ratio ranges from 0.93 to 1.13. This is why the IPUMS extract must have one record per person.
6. **Blocks split across precincts** (`03_place_id_merge.R`). For blocks split across three or more precincts, the precinct the block is assigned to is not always the one with the largest share of the block. This affects 0.1 to 0.3 percent of blocks.
7. **Ties.** Three ZIP codes, and 8 to 11 precincts in each election, have equal numbers of blocks in two places and are counted in both.
8. **Random seed.** No random-number seed was set when the models were estimated, so re-estimated models will differ from the published ones by a small amount of simulation error. When three of the full models (registration, Trump approval, and bad economic times ahead) were re-estimated as a check, their coefficients were within 0.1 posterior standard deviations of the published ones, and their place estimates were within 0.4 percentage points of the published ones (0.1 on average). The poststratification step has no random component: given the fitted models, the place estimates reproduce exactly.
9. **Surveys.** The models use all 21 surveys from November 2022 through December 2025, including April 2025.
