# NYC Motor Vehicle Crash Analysis
# Spatial Analysis Upgrade
# Adds smoother crash hotspot and injury crash maps using latitude/longitude

options(repos = c(CRAN = "https://cloud.r-project.org"))

required_packages <- c("readr", "dplyr", "ggplot2", "janitor", "scales")

for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
}

library(readr)
library(dplyr)
library(ggplot2)
library(janitor)
library(scales)

if (!dir.exists("figures")) dir.create("figures")
if (!dir.exists("tables")) dir.create("tables")

crashes_raw <- read_csv(
  "data/Motor_Vehicle_Collisions_-_Crashes_20260218.csv",
  show_col_types = FALSE
) %>%
  clean_names()

crashes_geo <- crashes_raw %>%
  filter(
    !is.na(latitude),
    !is.na(longitude),
    latitude != 0,
    longitude != 0,
    latitude >= 40.45,
    latitude <= 40.95,
    longitude >= -74.30,
    longitude <= -73.65
  ) %>%
  mutate(
    injury_binary = ifelse(number_of_persons_injured > 0 | number_of_persons_killed > 0, 1, 0),
    fatal_binary = ifelse(number_of_persons_killed > 0, 1, 0)
  )

geo_summary <- tibble(
  total_records = nrow(crashes_raw),
  records_with_valid_coordinates = nrow(crashes_geo),
  injury_crashes_with_valid_coordinates = sum(crashes_geo$injury_binary == 1),
  fatal_crashes_with_valid_coordinates = sum(crashes_geo$fatal_binary == 1),
  coordinate_coverage_rate = nrow(crashes_geo) / nrow(crashes_raw)
)

write_csv(geo_summary, "tables/spatial_coordinate_coverage_summary.csv")

# Smooth crash density map
crash_density_map <- ggplot(crashes_geo, aes(x = longitude, y = latitude)) +
  stat_density_2d_filled(
    contour_var = "count",
    bins = 12,
    alpha = 0.85
  ) +
  geom_point(alpha = 0.015, size = 0.15) +
  coord_fixed() +
  labs(
    title = "NYC Motor Vehicle Crash Density",
    subtitle = "Smoothed density of police-reported crashes with valid coordinates",
    x = "Longitude",
    y = "Latitude",
    fill = "Density Level"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  filename = "figures/figure18_crash_density_map.png",
  plot = crash_density_map,
  width = 8,
  height = 7,
  dpi = 300
)

# Smooth injury crash density map
injury_geo <- crashes_geo %>%
  filter(injury_binary == 1)

injury_density_map <- ggplot(injury_geo, aes(x = longitude, y = latitude)) +
  stat_density_2d_filled(
    contour_var = "count",
    bins = 12,
    alpha = 0.85
  ) +
  geom_point(alpha = 0.015, size = 0.15) +
  coord_fixed() +
  labs(
    title = "NYC Injury Crash Density",
    subtitle = "Smoothed density of crashes involving at least one injury or fatality",
    x = "Longitude",
    y = "Latitude",
    fill = "Density Level"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  filename = "figures/figure19_injury_crash_density_map.png",
  plot = injury_density_map,
  width = 8,
  height = 7,
  dpi = 300
)

# Fatal crash point map
fatal_geo <- crashes_geo %>%
  filter(fatal_binary == 1)

fatal_map <- ggplot() +
  geom_point(
    data = crashes_geo,
    aes(x = longitude, y = latitude),
    alpha = 0.04,
    size = 0.18
  ) +
  geom_point(
    data = fatal_geo,
    aes(x = longitude, y = latitude),
    size = 1.4
  ) +
  coord_fixed() +
  labs(
    title = "Fatal Crash Locations Across NYC",
    subtitle = "Fatal crashes shown over all valid crash locations",
    x = "Longitude",
    y = "Latitude"
  ) +
  theme_minimal(base_size = 12)

ggsave(
  filename = "figures/figure20_fatal_crash_locations.png",
  plot = fatal_map,
  width = 8,
  height = 7,
  dpi = 300
)

print(geo_summary)
cat("\nSaved improved spatial density maps and coordinate coverage summary.\n")
