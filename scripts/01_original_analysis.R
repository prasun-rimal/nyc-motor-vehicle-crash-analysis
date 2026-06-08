# COM 245 Final Project
# NYC Motor Vehicle Collisions - Crashes

# SECTION 1. SETUP

# -----------------------------
# 1. Install missing packages only
# -----------------------------
required_packages <- c("tidyverse", "janitor", "lubridate", "scales")

missing_packages <- required_packages[
  !required_packages %in% installed.packages()[, "Package"]
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

# -----------------------------
# 2. Load packages
# -----------------------------
library(tidyverse)
library(janitor)
library(lubridate)
library(scales)

# -----------------------------
# 3. Choose the CSV file manually
# -----------------------------
cat("Select your Motor_Vehicle_Collisions_-_Crashes_20260218.csv file from the Data folder.\n")

data_path <- file.choose()

if (!file.exists(data_path)) {
  stop("CSV file was not found. Please run the code again and select the correct CSV file.")
}

# -----------------------------
# 4. Automatically set the project folder
#    Assumes the CSV is inside a folder named Data
# -----------------------------
data_folder <- dirname(data_path)
project_folder <- dirname(data_folder)

setwd(project_folder)

cat("Project folder set to:\n")
cat(getwd(), "\n\n")

# -----------------------------
# 5. Create output folders if needed
# -----------------------------
if (!dir.exists("Figures")) {
  dir.create("Figures")
}

if (!dir.exists("Tables")) {
  dir.create("Tables")
}

# -----------------------------
# 6. Set graph theme
# -----------------------------
theme_set(theme_minimal(base_size = 12))

# -----------------------------
# 7. Load the dataset
# -----------------------------
crashes_raw <- read_csv(data_path, show_col_types = FALSE)

# Optional alias in case later code uses the name collisions
collisions <- crashes_raw

# -----------------------------
# 8. Confirm successful setup
# -----------------------------
cat("Data loaded successfully.\n")
cat("Number of rows:", nrow(crashes_raw), "\n")
cat("Number of columns:", ncol(crashes_raw), "\n")
cat("Figures will be saved in:", file.path(getwd(), "Figures"), "\n")
cat("Tables will be saved in:", file.path(getwd(), "Tables"), "\n")


# SECTION 2. DATA INSPECTION


cat("\nDataset dimensions:\n")
print(dim(crashes_raw))

cat("\nColumn names:\n")
print(names(crashes_raw))

cat("\nPreview of data types:\n")
glimpse(crashes_raw)

missing_summary <- tibble(
  variable = names(crashes_raw),
  missing_n = colSums(is.na(crashes_raw)),
  missing_pct = colSums(is.na(crashes_raw)) / nrow(crashes_raw)
) %>%
  arrange(desc(missing_n))

cat("\nMissing values by column:\n")
print(missing_summary)

write_csv(missing_summary, "Tables/missing_summary.csv")

cat("\nQuick peek at crash date values:\n")
print(head(crashes_raw$`CRASH DATE`))

cat("\nQuick peek at crash time values:\n")
print(head(crashes_raw$`CRASH TIME`))



# SECTION 3. DATA CLEANING AND FEATURE ENGINEERING


crashes_clean <- crashes_raw %>%
  clean_names() %>%
  mutate(
    crash_date = mdy(crash_date),
    
    # crash_time is already imported correctly as a time column
    crash_hour = hour(crash_time),
    crash_minute = minute(crash_time),
    
    year = year(crash_date),
    month_num = month(crash_date),
    month = month(crash_date, label = FALSE, abbr = FALSE),
    
    day_name = wday(crash_date, label = TRUE, abbr = FALSE),
    day_name = factor(
      as.character(day_name),
      levels = c("Sunday", "Monday", "Tuesday", "Wednesday",
                 "Thursday", "Friday", "Saturday")
    ),
    
    day_of_week = as.numeric(day_name),
    
    weekend = if_else(
      day_name %in% c("Saturday", "Sunday"),
      "Weekend",
      "Weekday"
    ),
    
    rush_hour = if_else(
      crash_hour %in% c(7, 8, 9, 16, 17, 18),
      "Rush Hour",
      "Non-Rush Hour"
    ),
    
    time_period = case_when(
      crash_hour >= 0  & crash_hour < 6  ~ "Overnight",
      crash_hour >= 6  & crash_hour < 12 ~ "Morning",
      crash_hour >= 12 & crash_hour < 18 ~ "Afternoon",
      crash_hour >= 18 & crash_hour <= 23 ~ "Evening",
      TRUE ~ NA_character_
    ),
    
    time_period = factor(
      time_period,
      levels = c("Overnight", "Morning", "Afternoon", "Evening")
    ),
    
    season = case_when(
      month_num %in% c(12, 1, 2) ~ "Winter",
      month_num %in% c(3, 4, 5)  ~ "Spring",
      month_num %in% c(6, 7, 8)  ~ "Summer",
      month_num %in% c(9, 10, 11) ~ "Fall",
      TRUE ~ NA_character_
    ),
    
    season = factor(
      season,
      levels = c("Winter", "Spring", "Summer", "Fall")
    ),
    
    borough = if_else(
      is.na(borough) | borough == "",
      "Unknown",
      borough
    ),
    
    zip_code = as.character(zip_code),
    
    contributing_factor_vehicle_1 = if_else(
      is.na(contributing_factor_vehicle_1) | contributing_factor_vehicle_1 == "",
      "Unspecified",
      contributing_factor_vehicle_1
    ),
    
    vehicle_type_code_1 = if_else(
      is.na(vehicle_type_code_1) | vehicle_type_code_1 == "",
      "Unknown",
      vehicle_type_code_1
    ),
    
    injury_binary = if_else(
      number_of_persons_injured > 0 | number_of_persons_killed > 0,
      1,
      0
    ),
    
    fatal_binary = if_else(
      number_of_persons_killed > 0,
      1,
      0
    ),
    
    severity = case_when(
      number_of_persons_killed > 0 ~ "Fatal",
      number_of_persons_injured > 0 ~ "Injury",
      TRUE ~ "No Injury"
    ),
    
    severity = factor(
      severity,
      levels = c("No Injury", "Injury", "Fatal")
    )
  ) %>%
  filter(
    !is.na(crash_date),
    !is.na(crash_hour),
    crash_hour >= 0,
    crash_hour <= 23
  )

cat("\nCleaned dataset dimensions:\n")
print(dim(crashes_clean))

if (nrow(crashes_clean) == 0) {
  stop("crashes_clean has 0 rows. Check date/time parsing before continuing.")
}

cat("\nDate range after cleaning:\n")
print(range(crashes_clean$crash_date, na.rm = TRUE))



# SECTION 3B. CATEGORY GROUPING


top_factors <- crashes_clean %>%
  filter(contributing_factor_vehicle_1 != "Unspecified") %>%
  count(contributing_factor_vehicle_1, sort = TRUE) %>%
  slice_head(n = 8) %>%
  pull(contributing_factor_vehicle_1)

top_vehicles <- crashes_clean %>%
  filter(vehicle_type_code_1 != "Unknown") %>%
  count(vehicle_type_code_1, sort = TRUE) %>%
  slice_head(n = 8) %>%
  pull(vehicle_type_code_1)

crashes_clean <- crashes_clean %>%
  mutate(
    factor_group = case_when(
      contributing_factor_vehicle_1 == "Unspecified" ~ "Unspecified",
      contributing_factor_vehicle_1 %in% top_factors ~ contributing_factor_vehicle_1,
      TRUE ~ "Other Known Factors"
    ),
    vehicle_group = case_when(
      vehicle_type_code_1 == "Unknown" ~ "Unknown",
      vehicle_type_code_1 %in% top_vehicles ~ vehicle_type_code_1,
      TRUE ~ "Other Known Vehicles"
    )
  )

cat("\nTop grouped contributing factors:\n")
print(crashes_clean %>% count(factor_group, sort = TRUE))

cat("\nTop grouped vehicle types:\n")
print(crashes_clean %>% count(vehicle_group, sort = TRUE))



# SECTION 4. ANALYSIS SUBSETS


crashes_known_borough <- crashes_clean %>%
  filter(borough != "Unknown")

crashes_known_factor <- crashes_clean %>%
  filter(factor_group != "Unspecified")

crashes_known_vehicle <- crashes_clean %>%
  filter(vehicle_group != "Unknown")

crashes_model_known <- crashes_clean %>%
  filter(
    borough != "Unknown",
    factor_group != "Unspecified",
    vehicle_group != "Unknown"
  )

subset_summary <- tibble(
  dataset = c(
    "crashes_clean",
    "crashes_known_borough",
    "crashes_known_factor",
    "crashes_known_vehicle",
    "crashes_model_known"
  ),
  rows = c(
    nrow(crashes_clean),
    nrow(crashes_known_borough),
    nrow(crashes_known_factor),
    nrow(crashes_known_vehicle),
    nrow(crashes_model_known)
  )
)

cat("\nSubset size summary:\n")
print(subset_summary)

write_csv(subset_summary, "Tables/subset_summary.csv")



# SECTION 4B. REPORT OVERVIEW TABLES


overall_summary <- crashes_clean %>%
  summarize(
    total_crashes = n(),
    total_injuries = sum(number_of_persons_injured, na.rm = TRUE),
    total_deaths = sum(number_of_persons_killed, na.rm = TRUE),
    injury_crash_rate = mean(injury_binary, na.rm = TRUE),
    fatal_crash_rate = mean(fatal_binary, na.rm = TRUE),
    start_date = min(crash_date, na.rm = TRUE),
    end_date = max(crash_date, na.rm = TRUE)
  )

cat("\nOverall summary:\n")
print(overall_summary)

severity_summary <- crashes_clean %>%
  count(severity) %>%
  mutate(proportion = n / sum(n))

cat("\nSeverity summary:\n")
print(severity_summary)

borough_overview_all <- crashes_clean %>%
  count(borough, sort = TRUE) %>%
  mutate(proportion = n / sum(n))

cat("\nBorough overview (all records):\n")
print(borough_overview_all)

factor_overview_all <- crashes_clean %>%
  count(factor_group, sort = TRUE) %>%
  mutate(proportion = n / sum(n))

cat("\nFactor overview (all records):\n")
print(factor_overview_all)

vehicle_overview_all <- crashes_clean %>%
  count(vehicle_group, sort = TRUE) %>%
  mutate(proportion = n / sum(n))

cat("\nVehicle overview (all records):\n")
print(vehicle_overview_all)

write_csv(overall_summary, "Tables/overall_summary.csv")
write_csv(severity_summary, "Tables/severity_summary.csv")
write_csv(borough_overview_all, "Tables/borough_overview_all.csv")
write_csv(factor_overview_all, "Tables/factor_overview_all.csv")
write_csv(vehicle_overview_all, "Tables/vehicle_overview_all.csv")

cat("\nSections 1 to 4 completed successfully.\n")
cat("You now have:\n")
cat("- crashes_raw\n")
cat("- crashes_clean\n")
cat("- crashes_known_borough\n")
cat("- crashes_known_factor\n")
cat("- crashes_known_vehicle\n")
cat("- crashes_model_known\n")
cat("- summary tables for the report\n")



# SECTION 5. QUESTIONS 1 TO 6: DESCRIPTIVE ANALYSIS


if (!dir.exists("Figures")) dir.create("Figures")
if (!dir.exists("Tables")) dir.create("Tables")


# Q1. Which boroughs have the highest crash counts?
# Dataset: crashes_known_borough


borough_counts <- crashes_known_borough %>%
  count(borough, sort = TRUE)

print(borough_counts)
write_csv(borough_counts, "Tables/q1_borough_counts.csv")

p_q1 <- borough_counts %>%
  ggplot(aes(x = reorder(borough, n), y = n)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Figure 1. Total Crashes by Borough",
    x = "Borough",
    y = "Number of Crashes"
  )

print(p_q1)
ggsave("Figures/figure1_crashes_by_borough.png", p_q1, width = 8, height = 5, dpi = 300)



# Q2. Which boroughs have the highest injury-crash rates?
# Dataset: crashes_known_borough


borough_injury_summary <- crashes_known_borough %>%
  group_by(borough) %>%
  summarize(
    total_crashes = n(),
    injury_crashes = sum(injury_binary, na.rm = TRUE),
    fatal_crashes = sum(fatal_binary, na.rm = TRUE),
    injury_rate = mean(injury_binary, na.rm = TRUE),
    fatal_rate = mean(fatal_binary, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(injury_rate))

print(borough_injury_summary)
write_csv(borough_injury_summary, "Tables/q2_borough_injury_summary.csv")

p_q2 <- borough_injury_summary %>%
  ggplot(aes(x = reorder(borough, injury_rate), y = injury_rate)) +
  geom_col(fill = "purple") +
  coord_flip() +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    title = "Figure 2. Injury-Crash Rate by Borough",
    x = "Borough",
    y = "Injury-Crash Rate"
  )

print(p_q2)
ggsave("Figures/figure2_injury_rate_by_borough.png", p_q2, width = 8, height = 5, dpi = 300)

# Optional supporting output for report
borough_injury_ci <- crashes_known_borough %>%
  group_by(borough) %>%
  summarize(
    n = n(),
    injury_rate = mean(injury_binary, na.rm = TRUE),
    se = sqrt(injury_rate * (1 - injury_rate) / n),
    lower = injury_rate - 1.96 * se,
    upper = injury_rate + 1.96 * se,
    .groups = "drop"
  ) %>%
  mutate(
    lower = pmax(lower, 0),
    upper = pmin(upper, 1)
  ) %>%
  arrange(desc(injury_rate))

write_csv(borough_injury_ci, "Tables/q2_borough_injury_ci.csv")



# Q3. At what hours of the day do crashes occur most frequently?
# Dataset: crashes_clean


hour_counts <- crashes_clean %>%
  count(crash_hour) %>%
  arrange(crash_hour)

print(hour_counts)
write_csv(hour_counts, "Tables/q3_crash_counts_by_hour.csv")

p_q3 <- hour_counts %>%
  ggplot(aes(x = crash_hour, y = n)) +
  geom_line(linewidth = 1, color = "tomato") +
  geom_point(color = "tomato") +
  scale_x_continuous(breaks = 0:23) +
  labs(
    title = "Figure 3. Crash Counts by Hour of Day",
    x = "Hour of Day",
    y = "Number of Crashes"
  )

print(p_q3)
ggsave("Figures/figure3_crashes_by_hour.png", p_q3, width = 9, height = 5, dpi = 300)

# Optional supporting output for report
hour_injury_summary <- crashes_clean %>%
  group_by(crash_hour) %>%
  summarize(
    total_crashes = n(),
    injury_rate = mean(injury_binary, na.rm = TRUE),
    fatal_rate = mean(fatal_binary, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(crash_hour)

write_csv(hour_injury_summary, "Tables/q3_hour_injury_summary.csv")



# Q4. How do crashes differ by day of week and weekend status?
# Dataset: crashes_clean


day_counts <- crashes_clean %>%
  count(day_name)

print(day_counts)
write_csv(day_counts, "Tables/q4_day_counts.csv")

p_q4a <- day_counts %>%
  ggplot(aes(x = day_name, y = n)) +
  geom_col(fill = "darkcyan") +
  labs(
    title = "Figure 4. Crash Counts by Day of Week",
    x = "Day of Week",
    y = "Number of Crashes"
  )

print(p_q4a)
ggsave("Figures/figure4_crashes_by_day.png", p_q4a, width = 8, height = 5, dpi = 300)

weekend_summary <- crashes_clean %>%
  group_by(weekend) %>%
  summarize(
    total_crashes = n(),
    injury_rate = mean(injury_binary, na.rm = TRUE),
    fatal_rate = mean(fatal_binary, na.rm = TRUE),
    .groups = "drop"
  )

print(weekend_summary)
write_csv(weekend_summary, "Tables/q4_weekend_summary.csv")

p_q4b <- weekend_summary %>%
  ggplot(aes(x = weekend, y = total_crashes)) +
  geom_col(fill = "goldenrod") +
  labs(
    title = "Figure 5. Crash Counts: Weekday vs Weekend",
    x = "Day Type",
    y = "Number of Crashes"
  )

print(p_q4b)
ggsave("Figures/figure5_weekday_vs_weekend_counts.png", p_q4b, width = 7, height = 5, dpi = 300)

# Optional supporting output for report
day_hour_heatmap <- crashes_clean %>%
  count(day_name, crash_hour)

write_csv(day_hour_heatmap, "Tables/q4_day_hour_heatmap.csv")

p_q4c <- day_hour_heatmap %>%
  ggplot(aes(x = crash_hour, y = day_name, fill = n)) +
  geom_tile(color = "white") +
  scale_x_continuous(breaks = c(0, 4, 8, 12, 16, 20, 23)) +
  labs(
    title = "Figure 6. Crash Frequency by Day of Week and Hour",
    x = "Hour of Day",
    y = "Day of Week",
    fill = "Crash Count"
  )

print(p_q4c)
ggsave("Figures/figure6_day_hour_heatmap.png", p_q4c, width = 10, height = 5, dpi = 300)



# Q5. How has crash frequency changed over time?
# Dataset: crashes_clean


monthly_counts <- crashes_clean %>%
  count(year, month_num, month, name = "total_crashes") %>%
  arrange(year, month_num) %>%
  mutate(
    month_label = paste(month, year),
    month_label = factor(month_label, levels = month_label)
  )

print(monthly_counts)
write_csv(monthly_counts, "Tables/q5_monthly_counts.csv")

p_q5 <- monthly_counts %>%
  ggplot(aes(x = month_label, y = total_crashes, group = 1)) +
  geom_line(linewidth = 1, color = "brown") +
  geom_point(color = "brown") +
  labs(
    title = "Figure 7. Monthly Crash Counts Over Time",
    x = "Month and Year",
    y = "Number of Crashes"
  ) +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))

print(p_q5)
ggsave("Figures/figure7_monthly_crash_counts.png", p_q5, width = 11, height = 5, dpi = 300)

# Optional supporting output for report
monthly_injury_counts <- crashes_clean %>%
  group_by(year, month_num, month) %>%
  summarize(
    total_crashes = n(),
    injury_crashes = sum(injury_binary, na.rm = TRUE),
    fatal_crashes = sum(fatal_binary, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(year, month_num)

write_csv(monthly_injury_counts, "Tables/q5_monthly_injury_counts.csv")



# Q6. What are the overall rates of injury and fatal crashes?
# Dataset: crashes_clean


overall_rates <- crashes_clean %>%
  summarize(
    total_crashes = n(),
    injury_crashes = sum(injury_binary, na.rm = TRUE),
    fatal_crashes = sum(fatal_binary, na.rm = TRUE),
    injury_rate = mean(injury_binary, na.rm = TRUE),
    fatal_rate = mean(fatal_binary, na.rm = TRUE),
    total_persons_injured = sum(number_of_persons_injured, na.rm = TRUE),
    total_persons_killed = sum(number_of_persons_killed, na.rm = TRUE)
  )

print(overall_rates)
write_csv(overall_rates, "Tables/q6_overall_rates.csv")

n_total <- nrow(crashes_clean)

injury_rate <- mean(crashes_clean$injury_binary, na.rm = TRUE)
injury_se <- sqrt(injury_rate * (1 - injury_rate) / n_total)
injury_ci <- tibble(
  metric = "injury_rate",
  estimate = injury_rate,
  lower = max(0, injury_rate - 1.96 * injury_se),
  upper = min(1, injury_rate + 1.96 * injury_se)
)

fatal_rate <- mean(crashes_clean$fatal_binary, na.rm = TRUE)
fatal_se <- sqrt(fatal_rate * (1 - fatal_rate) / n_total)
fatal_ci <- tibble(
  metric = "fatal_rate",
  estimate = fatal_rate,
  lower = max(0, fatal_rate - 1.96 * fatal_se),
  upper = min(1, fatal_rate + 1.96 * fatal_se)
)

overall_rate_ci <- bind_rows(injury_ci, fatal_ci)
print(overall_rate_ci)
write_csv(overall_rate_ci, "Tables/q6_overall_rate_ci.csv")

severity_distribution <- crashes_clean %>%
  count(severity) %>%
  mutate(proportion = n / sum(n))

write_csv(severity_distribution, "Tables/q6_severity_distribution.csv")

p_q6 <- severity_distribution %>%
  ggplot(aes(x = severity, y = n)) +
  geom_col(fill = "darkgreen") +
  labs(
    title = "Figure 8. Crash Severity Distribution",
    x = "Severity",
    y = "Number of Crashes"
  )

print(p_q6)
ggsave("Figures/figure8_severity_distribution.png", p_q6, width = 7, height = 5, dpi = 300)



# SECTION 6. REPORT WRITING OUTPUTS FOR QUESTIONS 1 TO 6


cat("\nQ1 top borough by crashes:\n")
print(borough_counts %>% slice(1))

cat("\nQ2 boroughs sorted by injury rate:\n")
print(borough_injury_summary)

cat("\nQ3 peak crash hour:\n")
print(hour_counts %>% arrange(desc(n)) %>% slice(1:5))

cat("\nQ4 day-of-week counts:\n")
print(day_counts)

cat("\nQ4 weekend summary:\n")
print(weekend_summary)

cat("\nQ5 monthly counts preview:\n")
print(monthly_counts %>% slice_head(n = 10))

cat("\nQ6 overall rates:\n")
print(overall_rates)

cat("\nSections 5 and 6 completed successfully.\n")



# SECTION 7. QUESTIONS 7 TO 9: ASSOCIATION ANALYSIS


# Q7. Is injury outcome associated with borough?
# Dataset: crashes_known_borough


borough_injury_table <- table(
  crashes_known_borough$borough,
  crashes_known_borough$injury_binary
)

print(borough_injury_table)

borough_chisq <- stats::chisq.test(borough_injury_table)

cat("\nQ7 Chi-square test: Borough vs Injury Outcome\n")
print(borough_chisq)

borough_injury_prop <- crashes_known_borough %>%
  group_by(borough, injury_binary) %>%
  summarize(count = n(), .groups = "drop") %>%
  group_by(borough) %>%
  mutate(proportion = count / sum(count)) %>%
  ungroup() %>%
  mutate(
    injury_label = if_else(injury_binary == 1, "Injury/Fatal", "No Injury")
  )

write_csv(borough_injury_prop, "Tables/q7_borough_injury_proportions.csv")

p_q7 <- borough_injury_prop %>%
  ggplot(aes(x = borough, y = proportion, fill = injury_label)) +
  geom_col(position = "fill") +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    title = "Figure 9. Injury Outcome Distribution by Borough",
    x = "Borough",
    y = "Proportion of Crashes",
    fill = "Crash Outcome"
  )

print(p_q7)
ggsave("Figures/figure9_borough_injury_proportion.png", p_q7, width = 8, height = 5, dpi = 300)



# Q8. Which contributing factors are most common, and how does
# injury rate vary across them?
# Dataset: crashes_known_factor

factor_counts <- crashes_known_factor %>%
  count(factor_group, sort = TRUE)

print(factor_counts)
write_csv(factor_counts, "Tables/q8_factor_counts.csv")

p_q8a <- factor_counts %>%
  ggplot(aes(x = reorder(factor_group, n), y = n)) +
  geom_col(fill = "darkorange") +
  coord_flip() +
  labs(
    title = "Figure 10. Most Common Contributing Factors",
    x = "Contributing Factor Group",
    y = "Number of Crashes"
  )

print(p_q8a)
ggsave("Figures/figure10_factor_counts.png", p_q8a, width = 9, height = 5, dpi = 300)

factor_injury_summary <- crashes_known_factor %>%
  group_by(factor_group) %>%
  summarize(
    total_crashes = n(),
    injury_crashes = sum(injury_binary, na.rm = TRUE),
    fatal_crashes = sum(fatal_binary, na.rm = TRUE),
    injury_rate = mean(injury_binary, na.rm = TRUE),
    fatal_rate = mean(fatal_binary, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(injury_rate))

print(factor_injury_summary)
write_csv(factor_injury_summary, "Tables/q8_factor_injury_summary.csv")

p_q8b <- factor_injury_summary %>%
  ggplot(aes(x = reorder(factor_group, injury_rate), y = injury_rate)) +
  geom_col(fill = "orangered3") +
  coord_flip() +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    title = "Figure 11. Injury-Crash Rate by Contributing Factor",
    x = "Contributing Factor Group",
    y = "Injury-Crash Rate"
  )

print(p_q8b)
ggsave("Figures/figure11_factor_injury_rate.png", p_q8b, width = 9, height = 5, dpi = 300)

# Optional supporting output for report
factor_injury_ci <- crashes_known_factor %>%
  group_by(factor_group) %>%
  summarize(
    n = n(),
    injury_rate = mean(injury_binary, na.rm = TRUE),
    se = sqrt(injury_rate * (1 - injury_rate) / n),
    lower = injury_rate - 1.96 * se,
    upper = injury_rate + 1.96 * se,
    .groups = "drop"
  ) %>%
  mutate(
    lower = pmax(lower, 0),
    upper = pmin(upper, 1)
  ) %>%
  arrange(desc(injury_rate))

write_csv(factor_injury_ci, "Tables/q8_factor_injury_ci.csv")

factor_injury_table <- table(
  crashes_known_factor$factor_group,
  crashes_known_factor$injury_binary
)

factor_chisq <- stats::chisq.test(factor_injury_table)

cat("\nQ8 Chi-square test: Factor Group vs Injury Outcome\n")
print(factor_chisq)

factor_injury_prop <- crashes_known_factor %>%
  group_by(factor_group, injury_binary) %>%
  summarize(count = n(), .groups = "drop") %>%
  group_by(factor_group) %>%
  mutate(proportion = count / sum(count)) %>%
  ungroup() %>%
  mutate(
    injury_label = if_else(injury_binary == 1, "Injury/Fatal", "No Injury")
  )

write_csv(factor_injury_prop, "Tables/q8_factor_injury_proportions.csv")



# Q9. Which vehicle types are most common, and how does injury
# rate vary across them?
# Dataset: crashes_known_vehicle

vehicle_counts <- crashes_known_vehicle %>%
  count(vehicle_group, sort = TRUE)

print(vehicle_counts)
write_csv(vehicle_counts, "Tables/q9_vehicle_counts.csv")

p_q9a <- vehicle_counts %>%
  ggplot(aes(x = reorder(vehicle_group, n), y = n)) +
  geom_col(fill = "navy") +
  coord_flip() +
  labs(
    title = "Figure 12. Most Common Vehicle Types in Crashes",
    x = "Vehicle Group",
    y = "Number of Crashes"
  )

print(p_q9a)
ggsave("Figures/figure12_vehicle_counts.png", p_q9a, width = 9, height = 5, dpi = 300)

vehicle_injury_summary <- crashes_known_vehicle %>%
  group_by(vehicle_group) %>%
  summarize(
    total_crashes = n(),
    injury_crashes = sum(injury_binary, na.rm = TRUE),
    fatal_crashes = sum(fatal_binary, na.rm = TRUE),
    injury_rate = mean(injury_binary, na.rm = TRUE),
    fatal_rate = mean(fatal_binary, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(injury_rate))

print(vehicle_injury_summary)
write_csv(vehicle_injury_summary, "Tables/q9_vehicle_injury_summary.csv")

p_q9b <- vehicle_injury_summary %>%
  ggplot(aes(x = reorder(vehicle_group, injury_rate), y = injury_rate)) +
  geom_col(fill = "midnightblue") +
  coord_flip() +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    title = "Figure 13. Injury-Crash Rate by Vehicle Type",
    x = "Vehicle Group",
    y = "Injury-Crash Rate"
  )

print(p_q9b)
ggsave("Figures/figure13_vehicle_injury_rate.png", p_q9b, width = 9, height = 5, dpi = 300)

# Optional supporting output for report
vehicle_injury_ci <- crashes_known_vehicle %>%
  group_by(vehicle_group) %>%
  summarize(
    n = n(),
    injury_rate = mean(injury_binary, na.rm = TRUE),
    se = sqrt(injury_rate * (1 - injury_rate) / n),
    lower = injury_rate - 1.96 * se,
    upper = injury_rate + 1.96 * se,
    .groups = "drop"
  ) %>%
  mutate(
    lower = pmax(lower, 0),
    upper = pmin(upper, 1)
  ) %>%
  arrange(desc(injury_rate))

write_csv(vehicle_injury_ci, "Tables/q9_vehicle_injury_ci.csv")

vehicle_injury_table <- table(
  crashes_known_vehicle$vehicle_group,
  crashes_known_vehicle$injury_binary
)

vehicle_chisq <- stats::chisq.test(vehicle_injury_table)

cat("\nQ9 Chi-square test: Vehicle Group vs Injury Outcome\n")
print(vehicle_chisq)

vehicle_injury_prop <- crashes_known_vehicle %>%
  group_by(vehicle_group, injury_binary) %>%
  summarize(count = n(), .groups = "drop") %>%
  group_by(vehicle_group) %>%
  mutate(proportion = count / sum(count)) %>%
  ungroup() %>%
  mutate(
    injury_label = if_else(injury_binary == 1, "Injury/Fatal", "No Injury")
  )

write_csv(vehicle_injury_prop, "Tables/q9_vehicle_injury_proportions.csv")



# SECTION 8. REPORT WRITING OUTPUTS FOR QUESTIONS 7 TO 9

cat("\nQ7 Borough vs injury proportions:\n")
print(borough_injury_prop)

cat("\nQ8 Top contributing factors:\n")
print(factor_counts)

cat("\nQ8 Factors sorted by injury rate:\n")
print(factor_injury_summary)

cat("\nQ9 Top vehicle groups:\n")
print(vehicle_counts)

cat("\nQ9 Vehicle groups sorted by injury rate:\n")
print(vehicle_injury_summary)

cat("\nSections 7 and 8 completed successfully.\n")



# SECTION 9. QUESTION 10: MACHINE LEARNING
# Can we predict whether a crash results in injury using time,
# place, contributing factor, and vehicle information?


# Q10. Build modeling dataset
# Dataset: crashes_model_known


model_data <- crashes_model_known %>%
  select(
    injury_binary,
    borough,
    crash_hour,
    weekend,
    season,
    factor_group,
    vehicle_group
  ) %>%
  drop_na()

cat("\nModeling dataset dimensions:\n")
print(dim(model_data))

cat("\nOutcome distribution in modeling data:\n")
print(table(model_data$injury_binary))

write_csv(model_data, "Tables/q10_model_data_used.csv")


# Train/test split

set.seed(245)

train_index <- sample(
  seq_len(nrow(model_data)),
  size = floor(0.7 * nrow(model_data))
)

train_data <- model_data[train_index, ]
test_data  <- model_data[-train_index, ]

cat("\nTraining set size:\n")
print(nrow(train_data))

cat("\nTest set size:\n")
print(nrow(test_data))


# Baseline model
# Always predict the majority class in the training set

majority_class <- ifelse(mean(train_data$injury_binary) >= 0.5, 1, 0)

baseline_pred <- rep(majority_class, nrow(test_data))

baseline_confusion <- table(
  Predicted = factor(baseline_pred, levels = c(0, 1)),
  Actual = factor(test_data$injury_binary, levels = c(0, 1))
)

baseline_accuracy <- mean(baseline_pred == test_data$injury_binary)

cat("\nBaseline majority class:\n")
print(majority_class)

cat("\nBaseline confusion matrix:\n")
print(baseline_confusion)

cat("\nBaseline accuracy:\n")
print(baseline_accuracy)


# Logistic regression model

logit_fit <- glm(
  injury_binary ~ borough + crash_hour + weekend + season +
    factor_group + vehicle_group,
  data = train_data,
  family = binomial()
)

cat("\nLogistic regression summary:\n")
print(summary(logit_fit))


# Predictions on test set

test_probs <- predict(logit_fit, newdata = test_data, type = "response")
test_pred  <- ifelse(test_probs >= 0.5, 1, 0)

logit_confusion <- table(
  Predicted = factor(test_pred, levels = c(0, 1)),
  Actual = factor(test_data$injury_binary, levels = c(0, 1))
)

cat("\nLogistic regression confusion matrix:\n")
print(logit_confusion)

logit_accuracy <- mean(test_pred == test_data$injury_binary)

cat("\nLogistic regression accuracy:\n")
print(logit_accuracy)


# Additional evaluation metrics

tn <- logit_confusion["0", "0"]
tp <- logit_confusion["1", "1"]
fn <- logit_confusion["0", "1"]
fp <- logit_confusion["1", "0"]

sensitivity <- ifelse((tp + fn) > 0, tp / (tp + fn), NA_real_)
specificity <- ifelse((tn + fp) > 0, tn / (tn + fp), NA_real_)
precision   <- ifelse((tp + fp) > 0, tp / (tp + fp), NA_real_)
recall      <- sensitivity

model_performance <- tibble(
  model = c("Baseline", "Logistic Regression"),
  accuracy = c(baseline_accuracy, logit_accuracy),
  sensitivity = c(NA_real_, sensitivity),
  specificity = c(NA_real_, specificity),
  precision = c(NA_real_, precision),
  recall = c(NA_real_, recall)
)

cat("\nModel performance summary:\n")
print(model_performance)

write_csv(model_performance, "Tables/q10_model_performance.csv")


# Coefficient table for interpretation

model_coefficients <- tibble(
  term = names(coef(logit_fit)),
  estimate = coef(logit_fit),
  odds_ratio = exp(coef(logit_fit))
)

cat("\nModel coefficients:\n")
print(model_coefficients)

write_csv(model_coefficients, "Tables/q10_logistic_coefficients.csv")

model_coefficients_ranked <- model_coefficients %>%
  filter(term != "(Intercept)") %>%
  mutate(distance_from_1 = abs(odds_ratio - 1)) %>%
  arrange(desc(distance_from_1))

cat("\nTop coefficient terms by distance from OR = 1:\n")
print(model_coefficients_ranked %>% slice_head(n = 10))

write_csv(model_coefficients_ranked, "Tables/q10_logistic_coefficients_ranked.csv")


# Predicted probability summary

prediction_summary <- tibble(
  min_probability = min(test_probs, na.rm = TRUE),
  q1_probability = quantile(test_probs, 0.25, na.rm = TRUE),
  median_probability = median(test_probs, na.rm = TRUE),
  mean_probability = mean(test_probs, na.rm = TRUE),
  q3_probability = quantile(test_probs, 0.75, na.rm = TRUE),
  max_probability = max(test_probs, na.rm = TRUE)
)

cat("\nPrediction probability summary:\n")
print(prediction_summary)

write_csv(prediction_summary, "Tables/q10_prediction_summary.csv")


# Figure: compare baseline and logistic regression accuracy

p_q10 <- model_performance %>%
  ggplot(aes(x = model, y = accuracy)) +
  geom_col(fill = "firebrick") +
  scale_y_continuous(labels = percent_format(accuracy = 1)) +
  labs(
    title = "Figure 14. Model Accuracy Comparison",
    x = "Model",
    y = "Accuracy"
  )

print(p_q10)
ggsave("Figures/figure14_model_accuracy_comparison.png", p_q10, width = 7, height = 5, dpi = 300)


# Figure: predicted probability distribution

probability_data <- tibble(
  predicted_probability = test_probs
)

p_q10b <- probability_data %>%
  ggplot(aes(x = predicted_probability)) +
  geom_histogram(binwidth = 0.05, fill = "darkred", color = "white") +
  labs(
    title = "Figure 15. Distribution of Predicted Injury Probabilities",
    x = "Predicted Probability of Injury",
    y = "Count"
  )

print(p_q10b)
ggsave("Figures/figure15_predicted_probability_distribution.png", p_q10b, width = 8, height = 5, dpi = 300)


# SECTION 10. REPORT WRITING OUTPUTS FOR QUESTION 10

cat("\nQ10 Baseline accuracy:\n")
print(baseline_accuracy)

cat("\nQ10 Logistic regression accuracy:\n")
print(logit_accuracy)

cat("\nQ10 Model performance table:\n")
print(model_performance)

cat("\nQ10 Top coefficient terms by distance from OR = 1:\n")
print(model_coefficients_ranked %>% slice_head(n = 10))

cat("\nSections 9 and 10 completed successfully.\n")