source("requirements.R")

data_path <- file.path(
  "data",
  "Motor_Vehicle_Collisions_-_Crashes_20260218.csv"
)

if (!file.exists(data_path)) {
  stop(
    "Raw crash CSV not found. Download it from NYC Open Data and save it as: ",
    data_path
  )
}

scripts <- c(
  "scripts/01_original_analysis.R",
  "scripts/02_model_evaluation_upgrade.R",
  "scripts/03_spatial_analysis_upgrade.R"
)

for (script in scripts) {
  message("\nRunning ", script)
  status <- system2("Rscript", c(script, data_path))
  if (!identical(status, 0L)) {
    stop("Script failed: ", script)
  }
}

message("\nAnalysis complete. Outputs are saved in figures/ and tables/.")
