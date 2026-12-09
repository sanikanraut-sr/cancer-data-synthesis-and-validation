# Synthetic Cancer Data Generation and Validation

## Project Overview

This independent data analysis project demonstrates the use of R for exploring, preparing, generating and validating synthetic healthcare data.

The project uses **The Simulacrum v2.1.0**, an existing synthetic cancer dataset, to explore patient-level data characteristics and develop a pilot synthetic data generation workflow.

The aim is to demonstrate practical skills in data manipulation, exploratory data analysis, data quality assessment, synthetic data generation and statistical validation.

## Objectives

- Explore and profile a large synthetic cancer dataset.
- Assess data completeness, missingness patterns and categorical distributions.
- Prepare an analytical dataset by selecting relevant variables and excluding direct and linkage identifiers.
- Generate a pilot synthetic dataset using R.
- Compare the original and generated synthetic datasets to assess statistical similarity.

## Tools and Technologies

- **R**
- **synthpop** – synthetic data generation
- **dplyr** and **tidyr** – data manipulation
- **ggplot2** – data visualisation
- **RStudio** – development environment

## Project Workflow

| Stage | Activity |
|---|---|
| 01 | Dataset exploration and profiling |
| 02 | Data quality assessment |
| 03 | Data preparation and variable selection |
| 04 | Synthetic data generation |
| 05 | Statistical validation and comparison |

## Synthetic Data Generation

A pilot dataset containing **100,000 synthetic records** was generated using the `synthpop` R package (version 1.9.3).

The selected variables were:

- Gender
- Ethnicity
- Vital status

The synthesis workflow used sampling and classification and regression tree (CART) methods, with a fixed random seed to support reproducibility.

## Validation Approach

The validation workflow compares the source and generated synthetic datasets through:

- Marginal distributions of individual variables.
- Pairwise distributions between selected variables.
- Missingness patterns.
- Rare category representation.
- Total variation distance (TVD) as a measure of distributional difference.

Validation results are documented in the repository's output tables and figures.

## Repository Structure

```text
├── scripts/
│   ├── 01_dataset_exploration.R
│   ├── 02_data_quality.R
│   ├── 03_prepare_data.R
│   ├── 04_generate_synthetic_data.R
│   └── 05_validate_synthetic_data.R
├── documentation/
├── outputs/
│   ├── tables/
│   ├── figures/
│   └── logs/
├── README.md
└── .gitignore
```

## Reproducibility

The R scripts are organised into sequential stages. Run them in numerical order after obtaining the source dataset and placing the required CSV files in the appropriate local data directory.

The original dataset and generated data files are not included in this repository. Users must obtain the source dataset separately and follow its applicable terms of use.

## Limitations

- The source dataset is already synthetic; this project does not use real patient-level NHS records.
- The pilot focuses on three selected categorical variables and is not a comprehensive representation of all cancer data characteristics.
- Statistical similarity does not establish privacy protection or guarantee against disclosure risk.
- Further assessment would be required before considering the generated data suitable for any specific research use.

## Acknowledgement

The source data used in this project is The Simulacrum v2.1.0. Please refer to the dataset provider's documentation and terms for further information.
