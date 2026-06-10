# Data

This project uses the NYC Open Data Motor Vehicle Collisions - Crashes dataset:

https://data.cityofnewyork.us/Public-Safety/Motor-Vehicle-Collisions-Crashes/h9gi-nx95

The raw CSV file is not included in this repository because it is a large public dataset.

To reproduce the full analysis, download the dataset from NYC Open Data and save it in this folder using this exact filename:

Motor_Vehicle_Collisions_-_Crashes_20260218.csv

The original project used a working file containing 187,082 crash records from January 1, 2024 through February 15, 2026.

The analysis outputs generated from the dataset are included in the tables/ and figures/ folders.

After placing the CSV in this folder, run the full workflow from the project root:

```bash
Rscript run_all.R
```
