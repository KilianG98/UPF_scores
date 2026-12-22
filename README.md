# Beyond total ultra-processed food intake: distinct consumption profiles and risks of cancer, cardiometabolic disease and mortality

**Author:** Kilian Gandolf

**Last edited:** 01.10.2026

**DOI:** *(to be added)*

**System requirements:** Windows 11 Version 25H2, RStudio 2026.05.0+218, R 4.4.1, Stata/SE 18.0

Required packages are listed at the top of each script. If not installed, these must first be installed to your R library.
Packages are available for download from a CRAN repository. Any additional functions required to run the scripts (i.e. those not in an R package) are provided in the script named “X_analysis_functions.R”.

**Run Time:**
All scripts in this folder should take less than 10 minutes to run on a normal desktop computer.

**Data availability:**
This repository contains code used for data preparation, cleaning, and analyses.
Data used for this analysis is sensitive and cannot be provided here. For information on how to submit an application for gaining access to EPIC data and/or biospecimens, please follow the instructions at http://epic.iarc.fr/access/index.php. UK Biobank is an open access resource. Bona fide researchers can apply to use the UK Biobank dataset by registering and applying at http://ukbiobank.ac.uk/register-apply/.

All R packages used in the analyses are publicly available. As the study data cannot be made publicly available, users may consult the documentation and vignettes of the R packages used, which provide guidance and, where available, example datasets that can be used to test the code.

---

## Data Preparation & Cleaning

**`1_Modifizierte_UPF_Subgroups_KR.do`**

**Stata script used to define the ultra-processed food (UPF) subgroups.**

**`2_dietscore.R`**

**Calculates dietary scores based on the baseline nutritional data.**

**`3_orc.R`**

**Generates the obesity-related cancers (ORC) variable.**

**`4_cleaning.R`**

**Performs the final data cleaning steps and prepares the analysis dataset.**
*   **Inputs:** `"UKB_data_all3.rds"` (Dataset with added variables for ORC, dietscore, and UPF subgroups).
*   **Outputs:** `"working_file3.rds"` (Cleaned dataset with exclusion criteria applied and unnecessary variables removed).

**`5_0_subgroups_main.R`**

**Performs residual energy adjustment of UPF subgroups and creates quartiles.**
*   **Inputs:** `"working_file3.rds"` (Cleaned dataset).
*   **Outputs:** `"working_file_w_SG3.rds"` (Main dataset with quartiles of energy-adjusted subgroups).

**`5_1_subgroups_crude.R`** *(for sensitivity analysis)*

**Generates quartiles without residual energy adjustment.**
*   **Inputs:** `"working_file3.rds"` (Cleaned dataset).
*   **Outputs:** `"working_file_w_SG3_crude.rds"` (Dataset containing quartiles of crude subgroups).

**`5_2_lag_time.R`** *(for sensitivity analysis)*

**Generates the file required for lag-time analysis.**
*   **Inputs:** `"working_file_w_SG3.rds"` (Main dataset).
*   **Outputs:** `"working_file_w_SG3_lag.rds"` (Dataset with lag time implemented).

---

## Analysis

**`6_main_analysis.R`**

**Performs the primary statistical analyses.**
*   **Inputs:** `"working_file_w_SG3.rds"` (Main dataset), `"X_analysis_functions.R"` (Functions used in the script).
*   **Outputs:** `"table_weights.csv"` (All weights for all outcomes), `"table_hr_sg.csv"` (Hazard ratios for each subgroup and outcome), `"table_HR_Cind.csv"` (Hazard ratios and C-indices for both scores).

**`7_validation.R`**

**Runs cross-validation.**
*   **Inputs:** `"working_file_w_SG3.rds"` (Main dataset), `"X_analysis_functions.R"` (Functions used in the script), `"filtered_hr_results_validation.rds"` (Hazard ratios/beta values derived in the other cohort).
*   **Outputs:** `"HR_Cind_crossvalidation.csv"` (Hazard ratios and C-indices for the weighted score in the cross-validation).

**`8_sensitivity.R`**

**Performs sensitivity analyses by alternating between datasets, exposure variables, and adjustments.**
*   **Inputs:** `"X_analysis_functions.R"`, `"working_file_w_SG3.rds"`, `"working_file_w_SG3_lag.rds"`, or `"working_file_w_SG3_crude.rds"` (Depending on the target analysis).
*   **Outputs:** `"table_weights_[suffix].csv"` and `"table_HR_cind_[suffix].csv"` (Suffix depending the type of sensitivity analysis).


**`X_analysis_functions.R`**

**Contains statistical helper functions sourced by the analysis scripts.**
