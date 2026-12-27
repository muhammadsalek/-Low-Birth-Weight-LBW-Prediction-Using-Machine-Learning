
# Predicting Low Birth Weight in Bangladesh and Nepal Using Explainable Machine Learning: Evidence from DHS Data

## Second-Round Revision

This directory contains the revised analytical scripts, statistical
outputs, supplementary materials, and reproducibility documentation
developed during the second round of manuscript revision.

## Study Overview

This cross-sectional study evaluates machine-learning approaches
for low birth weight (LBW) prediction using the 2022 Bangladesh
and Nepal Demographic and Health Surveys (DHS).

### Analytical Sample

| Country | Eligible births | Included | Excluded |
|---------|----------------:|---------:|---------:|
| Bangladesh | 4,971 | 3,192 | 1,779 |
| Nepal | 2,829 | 2,269 | 560 |
| Total | 7,800 | 5,461 | 2,339 |

Low birth weight was defined as birth weight below 2,500 grams.

## Repository Structure

| Directory | Description |
|-----------|-------------|
| [01_Data_Cleaning](01_Data_Cleaning/) | Country-specific data cleaning and preprocessing |
| [02_Selection_Bias](02_Selection_Bias/) | Missing birth weight assessment and IPW diagnostics |
| [03_Machine_Learning](03_Machine_Learning/) | Model development, validation and evaluation |
| [04_Visualization](04_Visualization/) | Figure generation and visualization |
| [05_Main_Results](05_Main_Results/) | Main manuscript tables and figures |
| [06_Supplementary_Materials](06_Supplementary_Materials/) | Supplementary analyses, tables and figures |
| [07_Data_Documentation](07_Data_Documentation/) | Data access and variable documentation |
| [08_Reproducibility](08_Reproducibility/) | Computational workflow and software environment |

## Methodological Updates

### 1. Selection Bias Assessment

- Survey-weighted comparisons of included and excluded births
- Covariate balance assessment
- Inverse probability weighting (IPW)
- Effective sample size estimation
- Weight truncation sensitivity analysis
- Love plots and weight distribution diagnostics

### 2. Prediction Models

Five algorithms were evaluated independently in each country.

- Logistic Regression (LR)
- Decision Tree (DT)
- Random Forest (RF)
- Support Vector Machine (SVM)
- Extreme Gradient Boosting (XGBoost)

### 3. Model Development and Validation

- Stratified 80:20 training and test partition
- Repeated stratified five-fold cross-validation
- Five cross-validation repetitions
- Training-fold majority-class downsampling
- Out-of-fold probability recalibration
- Training-derived classification thresholds
- Independent held-out test evaluation

### 4. Model Performance Assessment

- Accuracy
- Sensitivity and specificity
- Positive and negative predictive values
- F1-score
- Balanced accuracy
- Geometric mean
- ROC-AUC
- Precision-recall AUC
- Brier score
- Log loss
- Calibration intercept and slope
- Decile-based calibration
- Decision curve analysis

### 5. Statistical Comparisons

- Paired DeLong tests
- Benjamini–Hochberg adjustment
- Bonferroni adjustment
- 95% confidence intervals
- Bootstrap-based uncertainty estimation

### 6. Explainable Machine Learning

- SHapley Additive exPlanations (SHAP)
- Global feature importance
- SHAP beeswarm plots
- Individual-level waterfall plots

### 7. Sensitivity Analyses

- Boruta feature selection using training data
- Comparison of unresampled and downsampled models
- Supplementary SMOTE class-distribution assessment
- IPW weight truncation analysis

## Software

- R
- RStudio
- Stata

## Data Availability

The study uses secondary data from the Demographic and Health
Surveys (DHS) Program.

Researchers interested in reproducing the analysis should obtain
the relevant country-specific datasets through the DHS Program.

https://dhsprogram.com/data/

Individual-level DHS datasets are excluded from this revision
directory.

## Interpretation

The findings represent exploratory predictive associations derived
from cross-sectional survey data. Feature importance estimates do
not establish causal relationships.

The models require further prospective evaluation and external
validation before clinical application.

## Revision Status

Second-round manuscript revision.

## Research Contact

**Md Salek Miah**

Department of Statistics  
Shahjalal University of Science and Technology  
Sylhet, Bangladesh

Email: saleksta@gmail.com

ORCID: https://orcid.org/0009-0005-5973-461X

GitHub: https://github.com/muhammadsalek
