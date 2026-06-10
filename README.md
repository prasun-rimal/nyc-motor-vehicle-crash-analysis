# NYC Motor Vehicle Crash Analysis

An R-based data science project analyzing recent police-reported motor vehicle collisions across New York City.

This project studies crash patterns, injury risk, contributing factors, vehicle types, spatial crash locations, and injury prediction using the NYC Open Data Motor Vehicle Collisions - Crashes dataset.

---

## Project Overview

Motor vehicle collisions are a major urban safety issue. This project analyzes recent NYC crash records to answer questions such as:

* Which boroughs have the highest crash counts?
* Which boroughs have the highest injury-crash rates?
* When do crashes occur most frequently?
* Which contributing factors are most common and most injury-associated?
* Which vehicle types are associated with higher injury rates?
* Can injury outcome be predicted using crash descriptors?
* Where are crashes and fatal crashes spatially concentrated?

The project uses R for data cleaning, visualization, descriptive statistics, inferential statistics, predictive modeling, and spatial analysis.

---

## Project Status

This repository is a completed local data science project. The raw NYC Open Data CSV is not committed because of file size, but the repository includes generated tables and figures so reviewers can inspect the findings immediately.

The analysis can be reproduced locally by downloading the raw crash CSV, placing it in `data/`, and running `Rscript run_all.R`.

---

## Dataset

The analysis uses the NYC Open Data Motor Vehicle Collisions - Crashes dataset.

The working dataset contained:

* 187,082 crash records
* 29 original columns
* Records from January 1, 2024 through February 15, 2026
* Crash date, crash time, borough, injuries, fatalities, contributing factors, vehicle types, latitude, and longitude

The raw CSV is not included in this repository because it is a large public dataset. See `data/README.md` for download and setup instructions.

---

## Key Findings

* Brooklyn had the highest recorded crash count among known boroughs.
* Brooklyn and the Bronx had the highest injury-crash rates, both around 44%.
* Crash counts peaked in the late afternoon and early evening, especially around 4 PM and 5 PM.
* Friday had the highest daily crash count.
* Failure to Yield Right-of-Way had the highest injury-crash rate among major contributing factor groups.
* Bike and motorcycle crash records had the highest injury-crash rates among vehicle groups.
* Logistic regression outperformed the majority-class baseline for injury prediction.
* Spatial analysis found valid coordinates for about 94.23% of records, enabling crash-location mapping.

---

## Research Questions

| # | Question | Method |
| -: | --- | --- |
| 1 | Which boroughs have the highest crash counts? | Frequency table and borough bar chart |
| 2 | Which boroughs have the highest injury-crash rates? | Grouped proportions and rate chart |
| 3 | At what hours do crashes occur most often? | Hourly counts and line graph |
| 4 | How do crashes differ by day of week and weekend status? | Day counts, weekday/weekend summaries, heatmap |
| 5 | How has crash frequency changed over time? | Monthly time-series summaries |
| 6 | What are the overall injury and fatal crash rates? | Severity counts, rates, confidence intervals |
| 7 | Is injury outcome associated with borough? | Chi-square test and proportional chart |
| 8 | Which contributing factors are most common and highest risk? | Factor counts, rates, chi-square test |
| 9 | Which vehicle types are most common and highest risk? | Vehicle counts, rates, chi-square test |
| 10 | Can injury outcome be predicted from crash descriptors? | Majority baseline and logistic regression |

---

## Modeling Results

The project uses logistic regression to predict whether a crash resulted in injury or fatality.

| Model                   | Accuracy | Precision | Recall | Specificity | F1 Score |   AUC |
| ----------------------- | -------: | --------: | -----: | ----------: | -------: | ----: |
| Majority-Class Baseline |   55.40% |       N/A |  0.00% |     100.00% |      N/A |   N/A |
| Logistic Regression     |   63.16% |    66.74% | 34.68% |      86.09% |   45.64% | 0.673 |

The logistic regression model improved overall accuracy and achieved an AUC of 0.673. However, recall was lower than precision, meaning the model still missed many injury crashes. This suggests that routine crash descriptors contain useful predictive signal, but additional variables and stronger models would be needed for production-level injury prediction.

---

## Visualizations

### Injury-Crash Rate by Borough

![Injury-Crash Rate by Borough](figures/figure2_injury_rate_by_borough.png)

### Crash Counts by Borough

![Crash Counts by Borough](figures/figure1_crashes_by_borough.png)

### Crash Counts by Hour

![Crash Counts by Hour](figures/figure3_crashes_by_hour.png)

### Injury-Crash Rate by Vehicle Type

![Injury-Crash Rate by Vehicle Type](figures/figure13_vehicle_injury_rate.png)

### Logistic Regression Confusion Matrix

![Logistic Regression Confusion Matrix](figures/figure16_logistic_confusion_matrix.png)

### ROC Curve

![ROC Curve](figures/figure17_logistic_roc_curve.png)

### NYC Crash Hotspot Map

![NYC Crash Hotspot Map](figures/figure18_crash_hotspot_map.png)

### Fatal Crash Locations

![Fatal Crash Locations Across NYC](figures/figure20_fatal_crash_locations.png)

---

## Methods

The project includes the following analysis methods:

* Data cleaning and feature engineering
* Descriptive statistics
* Borough-level crash comparisons
* Hourly, daily, weekday/weekend, and monthly time analysis
* Injury and fatality rate analysis
* Confidence intervals for selected proportions
* Chi-square tests of independence
* Logistic regression classification
* Model evaluation using accuracy, precision, recall, specificity, F1 score, ROC curve, and AUC
* Spatial crash mapping using latitude and longitude

---

## Tech Stack

* **Language:** R
* **Core Packages:** tidyverse, dplyr, ggplot2, readr, janitor, lubridate, scales
* **Modeling:** logistic regression, pROC
* **Visualization:** ggplot2
* **Output:** CSV tables and PNG figures

---

## Project Structure

```text
nyc-motor-vehicle-crash-analysis/
│
├── README.md
├── .gitignore
│
├── data/
│   └── README.md
│
├── scripts/
│   ├── 01_original_analysis.R
│   ├── 02_model_evaluation_upgrade.R
│   └── 03_spatial_analysis_upgrade.R
│
├── figures/
│   ├── figure1_crashes_by_borough.png
│   ├── figure3_crashes_by_hour.png
│   ├── figure13_vehicle_injury_rate.png
│   ├── figure16_logistic_confusion_matrix.png
│   ├── figure17_logistic_roc_curve.png
│   ├── figure18_crash_hotspot_map.png
│   └── figure20_fatal_crash_locations.png
│
├── tables/
│   ├── q10_model_performance_upgraded.csv
│   ├── q10_logistic_confusion_matrix.csv
│   ├── q10_logistic_roc_curve_points.csv
│   └── spatial_coordinate_coverage_summary.csv
│
├── requirements.R
└── run_all.R
```

---

## How to Reproduce

1. Clone the repository.

2. Download the NYC Open Data Motor Vehicle Collisions - Crashes dataset.

3. Save the raw CSV in the `data/` folder using this exact filename:

```text
Motor_Vehicle_Collisions_-_Crashes_20260218.csv
```

4. Run the full reproducible workflow:

```bash
Rscript run_all.R
```

The full workflow installs required R packages if needed, runs the original analysis, then runs the upgraded model-evaluation and spatial-analysis scripts.

Optional: run scripts individually:

```bash
Rscript scripts/01_original_analysis.R
Rscript scripts/02_model_evaluation_upgrade.R
Rscript scripts/03_spatial_analysis_upgrade.R
```

The scripts generate figures in `figures/` and summary tables in `tables/`.

---

## Data Availability

The repository includes generated figures, summary tables, upgraded model outputs, and spatial-analysis outputs.

The raw crash CSV is not included because it is a large public dataset. It can be downloaded from NYC Open Data and placed in the `data/` folder using the filename listed above.

---

## Limitations

This project analyzes recorded police-reported crashes, not every possible traffic conflict or near-miss event. Missing values, reporting practices, and inconsistent category labels can affect the dataset.

The predictive model should be interpreted as a first-stage analytical model, not a production safety prediction system. Important factors such as collision angle, speed at impact, road design, lighting, weather, and traffic volume were not included in the simplified modeling dataset.

The February 2026 data is incomplete because the dataset ended on February 15, 2026.

---

## Future Work

Future improvements could include:

* Adding random forest or gradient boosting models
* Comparing model performance using cross-validation
* Creating interactive crash maps
* Adding borough population, traffic volume, or road mileage normalization
* Separating pedestrian, cyclist, and motorist injury outcomes
* Linking crashes to weather, road geometry, or street design data
* Building a dashboard for interactive filtering

---

## Author

**Prasun Rimal**
B.S. Mathematics and B.S. Computer Science
St. Joseph's University, New York
