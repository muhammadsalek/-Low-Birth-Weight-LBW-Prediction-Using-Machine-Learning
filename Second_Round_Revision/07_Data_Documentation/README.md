# Data Documentation

## Data Sources

This study uses secondary data from the following nationally
representative surveys:

- Bangladesh Demographic and Health Survey (BDHS), 2022
- Nepal Demographic and Health Survey (NDHS), 2022

## Analytical Datasets

### Bangladesh

| Dataset | Description |
|---------|-------------|
| Bangladesh_Descriptive_Clean.dta | Cleaned analytical dataset |
| Bangladesh_with_IPW.dta | Dataset containing inverse probability weights |
| bd_smd_pre.dta | Pre-weighting covariate balance statistics |

### Nepal

| Dataset | Description |
|---------|-------------|
| Nepal_Descriptive_Clean.dta | Cleaned analytical dataset |
| Nepal_with_IPW.dta | Dataset containing inverse probability weights |
| nepal_smd_pre.dta | Pre-weighting covariate balance statistics |

## Analytical Sample

| Country | Eligible | Included | Excluded |
|---------|---------:|---------:|---------:|
| Bangladesh | 4,971 | 3,192 | 1,779 |
| Nepal | 2,829 | 2,269 | 560 |
| Total | 7,800 | 5,461 | 2,339 |

## Data Access

Individual-level DHS datasets are not distributed through
this revision directory.

Researchers should obtain authorized access to the original
datasets directly from the DHS Program.

https://dhsprogram.com/data/

## Data Reproduction

The analytical datasets can be reconstructed using the
country-specific preprocessing and selection bias scripts
provided in the following directories:

- [Data Cleaning](../01_Data_Cleaning/)
- [Selection Bias Analysis](../02_Selection_Bias/)

## File Format

The analytical datasets are stored locally in Stata (.dta)
format and used for subsequent statistical and machine-learning
analyses in Stata and R.
