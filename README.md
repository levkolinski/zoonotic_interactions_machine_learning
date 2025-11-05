# Zoonotic Predictors LASSO Analysis

This repository contains R scripts for processing demographic, health, and animal interaction survey data, and for identifying predictors of influenza-like illness (ILI) and severe acute respiratory infection (SARI) symptoms using a least-absolute shrinkage and selection operator (LASSO) regression. Inspired by:

Li H, Mendelsohn E, Zong C, Zhang W, Hagan E, Wang N, Li S, Yan H, Huang H, Zhu G, Ross N, Chmura A, Terry P, Fielder M, Miller M, Shi Z, Daszak P. Human-animal interactions and bat coronavirus spillover potential among rural residents in Southern China. Biosaf Health. 2019 Sep;1(2):84-90. doi: 10.1016/j.bsheal.2019.10.004. Epub 2019 Nov 9. PMID: 32501444; PMCID: PMC7148670.

---

## Justification

In resource-limited and remote contexts, people commonly interact with domesticated, peri-domesticated, and wild animals in ways that may increase risk for zoonotic disease transmission. We use a machine learning LASSO regression to identify a suite of zoonotic predictors of ILI and SARI symptoms.


## Repository Structure

- `loading_data_for_ml.R`  
  Loads and cleans the survey data, performs feature engineering, and creates derived variables such as:
  - House quality index (`house_sol`) from wall, roof, and floor materials to represent one dimension of wealth  
  - Commercial goods index (`commercial_goods`)  to represent another dimension of wealth
  - High-risk exposure counts and binary indicators  
  - Employment and school-level coding  
  - Disease outcomes: ILI and SARI

- `zoonotic_predictors_LASSO.R`  
  Performs LASSO regression using the processed data to identify predictors of:
  - Influenza-like illness (ILI)  
  - Severe acute respiratory infection (SARI)  
  - Combined ILI or SARI outcomes  

  Includes:
  - Cross-validation to select the optimal lambda  
  - Bootstrap resampling to assess variable selection stability  
  - Calculation of odds ratios from LASSO coefficients  
  - Visualization of selected predictors with odds ratios

---

## Requirements

- R (version ≥ 4.4)  
- Packages: `tidyverse`, `glmnet`, `here`, `broom`, `brms`

Install missing packages with:

```r
install.packages(c("tidyverse", "glmnet", "here", "broom", "brms"))
```
---

## Disclaimer

These scripts use privately available datasets and are part of ongoing research. 


