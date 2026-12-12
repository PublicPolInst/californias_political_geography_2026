# IPUMS extract of the 2024 American Community Survey (not included)

The scripts use person-level records from the 2024 American Community Survey (ACS), obtained from IPUMS USA. IPUMS does not allow its data to be redistributed without permission, so the extract is not included in these files. It is free to download from <https://usa.ipums.org/> after registering.

Three scripts depend on it:

| Script | What it takes from the extract |
|---|---|
| `01_cell_weights.R` | Reads the extract and writes `data/derived/census_weights_ca.csv`, one row per California adult. That file is not included here either, because it is IPUMS data in recoded form. |
| `04_level2_formatting.R` | Reads the extract for home values, and `census_weights_ca.csv` for the citizen voting-age population. |
| `07_model_predictions.R` | Reads `census_weights_ca.csv` for the poststratification and for Figures D1-D3. |

## The extract to request

| Setting | What to choose |
|---|---|
| Sample | **2024 ACS** (the 1-year sample), and no other sample |
| Data structure | **Rectangular (person)**: one record per person. This is the default. |
| Data format | **Fixed-width text (.dat)**. This is the default. |
| Variables | The 11 variables in the table below |
| Cases (optional) | California only. See step 5. |

Variables to select:

| Variable | IPUMS label | Record type | What the scripts use it for |
|---|---|---|---|
| `STATEFIP` | State (FIPS code) | Household | Keeping California (code 06) |
| `PUMA` | Public Use Microdata Area | Household | Assigning each person to one of the 46 places |
| `OWNERSHP` | Ownership of dwelling (tenure) | Household | Homeowner; owner-occupied homes |
| `VALUEH` | House value | Household | Median home value in each place |
| `SEX` | Sex | Person | Female |
| `AGE` | Age | Person | Keeping adults (18 and older); age groups |
| `RACE` | Race | Person | Non-Hispanic white |
| `HISPAN` | Hispanic origin | Person | Non-Hispanic white |
| `CITIZEN` | Citizenship status | Person | Citizen |
| `EDUC` | Educational attainment | Person | Some college; college graduate |
| `POVERTY` | Poverty status | Person | Family income relative to the poverty level |

IPUMS preselects a set of technical variables for every extract: `YEAR`, `SAMPLE`, `SERIAL`, `CBSERIAL`, `HHWT`, `CLUSTER`, `STRATA`, `GQ`, `PERNUM`, and `PERWT`. Leave them in the data cart, because the scripts use three of them: `YEAR`, `PERWT` (the person weight), and `HHWT` (the household weight). IPUMS also adds the detailed versions of some variables (for example `RACED` and `EDUCD`); the scripts do not use them. Extra variables in the extract do no harm.

## Steps

1. Register or log in at <https://usa.ipums.org/>.
2. Choose **Get Data**, then **Select Samples**. Clear the samples that are ticked by default and tick only **2024 ACS**.
3. Add the 11 variables in the table above to your data cart.
4. View the cart and choose **Create data extract**. Leave the data structure as **Rectangular (person)** and the data format as **Fixed-width text (.dat)**.
5. Optional: use **Select cases** to keep only California (`STATEFIP` = California). The scripts drop the other states in any case, and the download is about a tenth of the size.
6. Submit the extract. When IPUMS reports that it is ready, download two files from the list of your extracts: the **data file** (ending in `.dat.gz`) and the **DDI codebook** (ending in `.xml`). Some browsers open the codebook instead of saving it; if that happens, right-click the link and save it.
7. Put both files in this folder (`data/public/ipums/`). Keep the names IPUMS gave them, such as `usa_00001.dat.gz` and `usa_00001.xml`: the codebook records the name of its data file. There is no need to unzip the data file.

The scripts look for the one `.xml` file in this folder, so keep only one extract here.

## Notes

- **One extract instead of two.** The report used two extracts of this sample, both created in March 2026: one with the person characteristics and one with home values. They contain the same 3,422,888 person records in the same order, so a single extract with all the variables gives the same results. This was checked: from a single extract that combines the two, scripts 01 and 04 reproduce exactly the files used for the report, with or without the California restriction in step 5.
- **The structure must be Rectangular (person).** Script 04 computes the median home value from person records (see the note in that script), so an extract with one record per household gives different values.
- **Later revisions.** IPUMS occasionally revises its data. An extract created later could differ from the March 2026 extracts if the 2024 ACS sample has been revised.

## Citation

Steven Ruggles, Sarah Flood, Matthew Sobek, et al. *IPUMS USA: Version 16.0* [dataset]. Minneapolis, MN: IPUMS, 2025. <https://doi.org/10.18128/D010.V16.0>
