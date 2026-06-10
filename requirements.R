required_packages <- c(
  "tidyverse",
  "dplyr",
  "ggplot2",
  "readr",
  "janitor",
  "lubridate",
  "scales",
  "pROC"
)

missing_packages <- required_packages[
  !required_packages %in% rownames(installed.packages())
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

invisible(required_packages)
