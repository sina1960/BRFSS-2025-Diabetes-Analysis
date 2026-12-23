# Data source

This project uses the 2025 Behavioral Risk Factor Surveillance System (BRFSS) public-use dataset, provided by the Centers for Disease Control and Prevention (CDC).

## Downloading the data

1. Visit the [CDC 2025 BRFSS annual data and documentation page](https://www.cdc.gov/brfss/annual_data/annual_2025.html).
2. Download the combined landline and cell phone dataset in SAS Transport (XPT) format.
3. Extract the downloaded archive and locate `LLCP2025.XPT`.
4. Place the XPT file in the project folder, next to `analysis_final.R`.
5. Follow the analysis instructions in [README.md](README.md).

The original dataset is not intended to be uploaded to this repository. Download it directly from the CDC instead. The project's exported tables and figures contain aggregate results rather than individual survey records.

## Dataset used in this study

| Property | Value |
| --- | --- |
| BRFSS release | 2025 |
| Original file name | `LLCP2025.XPT` |
| File size (bytes) | 799,971,280 |
| Number of records | 356,158 |
| Variables imported into R | 12 |
| MD5 checksum | `063a906ece21942d182a36f4e56a2b05` |

These details were recorded during the analysis in [input_summary.csv](results_final/input_summary.csv). The full 2025 release includes some interviews from 2026.

To confirm that the downloaded data match the original input file, run the following in R from the project folder:

```r
file.info("LLCP2025.XPT")$size
tools::md5sum("LLCP2025.XPT")
```

If the size or checksum differs, check the release version and file before running the analysis.

## Variables used

| BRFSS variable | Role in this project |
| --- | --- |
| DIABETE4 | Diagnosed diabetes outcome |
| INCOME3 | Household income |
| EDUCA | Education level |
| _AGEG5YR | Age group |
| SEXVAR | Sex |
| _RACEGR3 | Race/ethnicity |
| _LLCPWT | Final survey weight |
| _STSTR | Sampling stratum |
| _PSU | Primary sampling unit |
| _STATE | Geographic eligibility |
| IYEAR | Interview year |
| DISPCODE | Response disposition (nonresponse audit) |

The full coding and reference categories are documented in the [project data dictionary](results_final/data_dictionary.csv). The official CDC codebook should be used alongside the project dictionary.

## Study population

The primary analysis excludes Guam and Puerto Rico. Participants with valid diabetes responses are included in the descriptive sample (349,623 records). The regression sample contains 273,287 complete cases for the outcome and five covariates.

For the primary outcome, DIABETE4 code 1 is classified as diagnosed diabetes, codes 2, 3 and 4 as noncases, and code 7, code 9 and missing responses are excluded. A restricted definition using codes 1 versus 3 is examined in the sensitivity analysis.

More details are available in [sample_flow.csv](results_final/sample_flow.csv) and [analysis_notes.txt](results_final/analysis_notes.txt).

## Data use and acknowledgment

This is an independent secondary analysis of publicly available survey data. No new participant data were collected. The project does not publish individual respondent records. The CDC is acknowledged as the original data source; the interpretations are those of the project author, Seyedsina Emami Meybodi.
