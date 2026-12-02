
# Association Between Diabetes and Functional Limitations Among U.S. Adults Aged 65 and Older: The Modifying Role of Vigorous Physical Activity, 2024

## Project Description

This project examines the association between diabetes and functional limitation and evaluates whether vigorous physical activity modifies this association among U.S. adults aged 65 years and older.

The analysis uses data from the 2024 National Health and Aging Trends Study (NHATS), Round 14, Public Use Final Release Version 2.

## Files Included

- `ada_code.R`: R script used for data preparation and statistical analysis.
- `README.md`: Project description and instructions for reproducing the analysis.

The NHATS dataset is not included in this repository in accordance with NHATS data-use restrictions. The dataset can be obtained from https://www.nhats.org/nhats.

## What the Code Does

- Imports the NHATS dataset.
- Recodes exposure, outcome, effect modifier, and confounding variables.
- Constructs the physical capacity score and binary functional limitation outcome.
- Assesses missing data and identifies the complete-case analytical sample.
- Accounts for survey weights, stratification, and clustering.
- Generates descriptive statistics.
- Performs unadjusted and adjusted survey-weighted logistic regression analyses.
- Assesses model assumptions and diagnostics.
- Conducts sensitivity analysis for potentially influential observations.
- Tests effect modification by vigorous physical activity.

## How to Run the Code

1. Download or clone this repository to your computer.
2. Obtain the NHATS Round 14 Sample Person dataset, Public Use Final Release Version 2, from the NHATS website.
3. Open `ada_code.R` in RStudio.
4. Install the required R packages.
5. Specify the dataset location and working directory as needed.
6. Run the R script from beginning to end.

## Author
- Name: Dureti Garoma
- Course: COURSE NAME  
- Date: December 2026
