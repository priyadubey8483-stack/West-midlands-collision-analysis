# UK Road Traffic Accident Analysis: West Midlands Collision Severity

**Author:** Priya Ashok Dubey
**Module:** 7005SCN - Data Analytics and Artificial Intelligence
**Project:** CW2 Project Report and Artefact

## Overview

This project investigates the factors associated with the severity of road
traffic collisions in the West Midlands region, using official UK Department
for Transport Road Safety Data (STATS19) for 2023-2025.

## Repository Structure

```
west-midlands-collision-analysis/
├── data_processing/
│   └── process_data.R       # Filters national STATS19 data to West Midlands
│                             # (police_force == 20) and merges Collisions,
│                             # Vehicles and Casualties datasets
├── analysis/
│   └── eda_analysis.R       # Exploratory data analysis, chart generation,
│                             # and chi-square statistical testing
├── modelling/
│   ├── model_building_vehicles.R  # Joins the Vehicles file, then fits the logistic
│   │                               # regression baseline + Random Forest primary model,
│   │                               # with class-imbalance correction and a threshold table
│   └── model_charts.R             # Charts 11-14 (confusion matrix, ROC, threshold
│                                   # trade-off, feature importance); run after the model script
└── shiny_app/
    ├── app.R                # Interactive R Shiny dashboard (the artefact),
    │                         # including a live "Severity Prediction" tab
    ├── rf_model.rds         # Trained Random Forest model (used by app.R)
    └── log_model.rds        # Trained logistic regression model (used by app.R)
```

## Data Source

Raw data is **not included in this repository** due to file size, but is
freely available from the UK government's official open data portal:

- UK Department for Transport, Road Safety Data (STATS19):
  https://www.gov.uk/government/statistics/road-safety-data

Download the **Collisions**, **Vehicles** and **Casualties** CSV files for
2023, 2024 and 2025, and place them in a `raw_data_in/` folder (named
`collision_2023.csv`, `vehicle_2023.csv`, `casualty_2023.csv`, etc.) before
running `data_processing/process_data.R`.

## How to Run

1. Install required R packages:
   ```r
   install.packages(c("dplyr", "readr", "purrr", "ggplot2", "scales", "shiny", "DT",
                       "randomForest", "pROC"))
   ```
2. Run `data_processing/process_data.R` to produce the cleaned, merged dataset.
3. Run `analysis/eda_analysis.R` to reproduce the charts and statistical tests.
4. Place `west_midlands_collisions_clean.csv` and `west_midlands_vehicles_clean.csv`
   in your working directory, then run `modelling/model_building_vehicles.R` to retrain
   the logistic regression and Random Forest models (this regenerates `rf_model.rds`,
   `log_model.rds` and `threshold_tradeoff.csv`). Run `modelling/model_charts.R` in the
   same R session to regenerate the model charts.
5. Run the dashboard: place `west_midlands_collisions_clean.csv` in the
   `shiny_app/` folder (alongside the included `rf_model.rds` and `log_model.rds`),
   then run `shiny::runApp("shiny_app")`. The dashboard's "Severity Prediction" tab
   loads these model files directly to generate live predictions from user-selected
   scenario inputs.

## Ethics

This project uses only secondary, publicly available, anonymised government
data. No primary data collection or human participants were involved.
