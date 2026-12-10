# app-data.R: build small summary files for the dashboard and slides
# Reads clean data from GitHub, summarizes it, and writes small CSVs to data/summaries/
library(tidyverse)

# Extract
crashes <- read_csv("https://raw.githubusercontent.com/mmalo5/stat440-chicago-crashes/main/data/crashes-clean.csv")
str(crashes)
base_url <- "https://raw.githubusercontent.com/mmalo5/stat440-chicago-crashes/main/data/"
weather_lookup  <- read_csv(paste0(base_url, "weather-lookup.csv"))
lighting_lookup <- read_csv(paste0(base_url, "lighting-lookup.csv"))
surface_lookup  <- read_csv(paste0(base_url, "surface-lookup.csv"))
type_lookup     <- read_csv(paste0(base_url, "first-crash-type-lookup.csv"))

# Transform
crashes_prep <- crashes |>
  mutate(
    year    = as.numeric(format(crash_date, "%Y")),
    hour    = as.numeric(format(crash_date, "%H")),
    weekday = factor(format(crash_date, "%A"),
                     levels = c("Monday", "Tuesday", "Wednesday", "Thursday",
                                "Friday", "Saturday", "Sunday")),
    date    = as.Date(crash_date),
    injury_crash = injuries_total > 0
  ) |>
  left_join(weather_lookup,  by = "weather_id") |>
  left_join(lighting_lookup, by = "lighting_id") |>
  left_join(surface_lookup,  by = "surface_id") |>
  left_join(type_lookup,     by = "first_crash_type_id") |>
  #grouping categories for dashboard filters
  mutate(weather_group = case_when(
      weather_condition == "CLEAR" ~ "Clear",
      weather_condition == "RAIN" ~ "Rain",
      weather_condition %in% c("SNOW", "FREEZING RAIN/DRIZZLE", "SLEET/HAIL", "BLOWING SNOW") ~ "Snow/ice",
      weather_condition == "CLOUDY/OVERCAST" ~ "Cloudy/overcast",
      .default = "Other/unknown"),
    crash_type_group = case_when(
      first_crash_type %in% c("PARKED MOTOR VEHICLE", "REAR END", "SIDESWIPE SAME DIRECTION",
                              "TURNING", "ANGLE", "FIXED OBJECT",
                              "PEDESTRIAN", "PEDALCYCLIST") ~ first_crash_type,
      .default = "Other")
  )
nrow(crashes_prep)   # VALIDATE: 977907

# Summaries

# injury share by weather, lighting, surface
by_weather <- crashes_prep |>
  group_by(weather_condition) |>
  summarize(n_crashes = n(),
            injury_crashes = sum(injury_crash, na.rm = TRUE),
            injury_share = round(mean(injury_crash, na.rm = TRUE), 3),
            .groups = "drop")
sum(by_weather$n_crashes) == 977907 #should be true

by_lighting <- crashes_prep |>
  group_by(lighting_condition) |>
  summarize(n_crashes = n(),
            injury_crashes = sum(injury_crash, na.rm = TRUE),
            injury_share = round(mean(injury_crash, na.rm = TRUE), 3),
            .groups = "drop")

by_surface <- crashes_prep |>
  group_by(roadway_surface_cond) |>
  summarize(n_crashes = n(),
            injury_crashes = sum(injury_crash, na.rm = TRUE),
            injury_share = round(mean(injury_crash, na.rm = TRUE), 3),
            .groups = "drop")

# by hour, and weekday x hour 
by_hour <- crashes_prep |>
  group_by(hour) |>
  summarize(n_crashes = n(),
            injury_crashes = sum(injury_crash, na.rm = TRUE),
            injury_share = round(mean(injury_crash, na.rm = TRUE), 3),
            .groups = "drop")
nrow(by_hour) #should be 24 rows

by_weekday_hour <- crashes_prep |>
  group_by(weekday, hour) |>
  summarize(n_crashes = n(),
            injury_share = round(mean(injury_crash, na.rm = TRUE), 3),
            .groups = "drop")
nrow(by_weekday_hour) # should be 168 rows

# Covid and trend: crashes per day
daily_counts <- crashes_prep |>
  group_by(date) |>
  summarize(n_crashes = n(),
            injury_crashes = sum(injury_crash, na.rm = TRUE),
            .groups = "drop")
sum(daily_counts$n_crashes) == 977907 # should be TRUE

# Where - split into by_street and by_spot
# Table of streets with most injury crashes (no lat/lon)
by_street <- crashes_prep |>
  filter(!is.na(street_name)) |>
  group_by(street_name) |>
  summarize(n_crashes = n(),
            injury_crashes = sum(injury_crash, na.rm = TRUE),
            injury_share = round(mean(injury_crash, na.rm = TRUE), 3),
            .groups = "drop") |>
  arrange(desc(injury_crashes)) |>
  slice(1:100)

# Intersection-sized spots for map, rounded coords to 3 decimals and about 100m grid
by_spot <- crashes_prep |>
  filter(!is.na(latitude)) |>
  mutate(lat_r = round(latitude, 3), lon_r = round(longitude, 3)) |>
  group_by(lat_r, lon_r) |>
  summarize(n_crashes = n(),
            injury_crashes = sum(injury_crash, na.rm = TRUE),
            injury_share = round(mean(injury_crash, na.rm = TRUE), 3),
            street = first(street_name),
            .groups = "drop") |>
  filter(n_crashes >= 50) |>
  arrange(desc(injury_crashes)) |>
  slice(1:200)

# summary for results charts and overview cards (all crashes 2018-2026)
crash_cube <- crashes_prep |>
  group_by(year, weekday, hour, weather_group, lighting_condition, crash_type_group) |>
  summarize(n_crashes = n(),
            injury_crashes = sum(injury_crash, na.rm = TRUE),
            .groups = "drop")
sum(crash_cube$n_crashes) == 977907 # should be TRUE
nrow(crash_cube)

# Monthly totals for the over-time chart
by_month <- crashes_prep |>
  mutate(month = as.Date(paste0(format(date, "%Y-%m"), "-01"))) |>
  group_by(month, weather_group) |>
  summarize(n_crashes = n(),
            injury_crashes = sum(injury_crash, na.rm = TRUE),
            .groups = "drop")
sum(by_month$n_crashes) == 977907 # should be TRUE

# Crash type
by_crash_type <- crashes_prep |>
  group_by(first_crash_type) |>
  summarize(n_crashes = n(),
            injury_crashes = sum(injury_crash, na.rm = TRUE),
            injury_share = round(mean(injury_crash, na.rm = TRUE), 3),
            .groups = "drop") |>
  arrange(desc(injury_share))

# Hit-and-runs by hour, used %in% to treat NA as FALSE 
by_hour_hit_and_run <- crashes_prep |>
  group_by(hour) |>
  summarize(n_crashes = n(),
            hit_and_run_share = round(mean(hit_and_run_i %in% "Y"), 3),
            .groups = "drop")

# Detail: smaller set of rows for map & table
# Filtered to injury crashes from 2024 and after to keep file size small (53052 rows)
crashes_detail <- crashes_prep |>
  filter(injury_crash == TRUE, year >= 2024, !is.na(latitude)) |>
  select(crash_date, hour, weekday, street_name, weather_condition, 
         lighting_condition, first_crash_type, injuries_total, latitude, longitude)
nrow(crashes_detail)

# Load: write each file to data/summaries/ 
write_csv(by_weather, "data/summaries/by-weather.csv")
write_csv(by_lighting, "data/summaries/by-lighting.csv")
write_csv(by_surface, "data/summaries/by-surface.csv")
write_csv(by_hour, "data/summaries/by-hour.csv")
write_csv(by_weekday_hour, "data/summaries/by-weekday-hour.csv")
write_csv(daily_counts, "data/summaries/daily-counts.csv")
write_csv(by_street, "data/summaries/by-street.csv")
write_csv(by_spot, "data/summaries/by-spot.csv")
write_csv(by_crash_type, "data/summaries/by-crash-type.csv")
write_csv(by_hour_hit_and_run, "data/summaries/by-hour-hit-and-run.csv")
write_csv(crashes_detail, "data/summaries/crashes-detail.csv")
write_csv(crash_cube, "data/summaries/crash-cube.csv")
write_csv(by_month, "data/summaries/by-month.csv")

