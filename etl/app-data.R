# app-data.R: build small summary files for the dashboard + slides
# Reads clean data from GitHub, summarizes it, and writes small CSVs to data/summaries/
library(tidyverse)

# ===== 1. EXTRACT: clean data + lookups from public Raw links =====
crashes <- read_csv("https://raw.githubusercontent.com/mmalo5/stat440-chicago-crashes/main/data/crashes-clean.csv")
str(crashes)
base_url <- "https://raw.githubusercontent.com/mmalo5/stat440-chicago-crashes/main/data/"
weather_lookup  <- read_csv(paste0(base_url, "weather-lookup.csv"))
lighting_lookup <- read_csv(paste0(base_url, "lighting-lookup.csv"))
surface_lookup  <- read_csv(paste0(base_url, "surface-lookup.csv"))
type_lookup     <- read_csv(paste0(base_url, "first-crash-type-lookup.csv"))

# ===== 2. TRANSFORM: new columns + labels =====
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
  left_join(type_lookup,     by = "first_crash_type_id")
nrow(crashes_prep)   # VALIDATE: 977907

# ===== 3. SUMMARIES =====

# --- Q2 conditions: injury share by weather / lighting / surface ---
by_weather <- crashes_prep |>
  group_by(weather_condition) |>
  summarize(n_crashes = n(),
            injury_crashes = sum(injury_crash, na.rm = TRUE),
            injury_share = round(mean(injury_crash, na.rm = TRUE), 3),
            .groups = "drop")
sum(by_weather$n_crashes) == 977907   # VALIDATE: must be TRUE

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

# --- Q3 when: by hour, and weekday x hour ---
by_hour <- crashes_prep |>
  group_by(hour) |>
  summarize(n_crashes = n(),
            injury_share = round(mean(injury_crash, na.rm = TRUE), 3),
            .groups = "drop")

by_weekday_hour <- crashes_prep |>
  group_by(weekday, hour) |>
  summarize(n_crashes = n(),
            injury_share = round(mean(injury_crash, na.rm = TRUE), 3),
            .groups = "drop")
nrow(by_weekday_hour)   # VALIDATE: 168 rows

# --- Q4 COVID / trend: crashes per day ---
daily_counts <- crashes_prep |>
  group_by(date) |>
  summarize(n_crashes = n(),
            injury_crashes = sum(injury_crash, na.rm = TRUE),
            .groups = "drop")
sum(daily_counts$n_crashes) == 977907   # VALIDATE: must be TRUE

# --- Q1 where: split into by_street and by_spot ---
# 1. Table of streets with most injury crashes (no lat/lon)
by_street <- crashes_prep |>
  filter(!is.na(street_name)) |>
  group_by(street_name) |>
  summarize(n_crashes = n(),
            injury_crashes = sum(injury_crash, na.rm = TRUE),
            injury_share = round(mean(injury_crash, na.rm = TRUE), 3),
            .groups = "drop") |>
  arrange(desc(injury_crashes)) |>
  slice(1:100)

# 2. Map-ready intersection-sized spots (rounded coordinates to 3 decimals ~100m grid)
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

# --- Q5 backup: crash type ---
by_crash_type <- crashes_prep |>
  group_by(first_crash_type) |>
  summarize(n_crashes = n(),
            injury_crashes = sum(injury_crash, na.rm = TRUE),
            injury_share = round(mean(injury_crash, na.rm = TRUE), 3),
            .groups = "drop") |>
  arrange(desc(injury_share))

# --- Q6 backup: hit-and-runs by hour (fixed with %in% to treat NA as FALSE) ---
by_hour_hit_and_run <- crashes_prep |>
  group_by(hour) |>
  summarize(n_crashes = n(),
            hit_and_run_share = round(mean(hit_and_run_i %in% "Y"), 3),
            .groups = "drop")

# ===== 4. DETAIL FILE: smaller set of rows for map & table =====
# Filtered to injury crashes from 2024 onward to keep file size small (~45k rows)
crashes_detail <- crashes_prep |>
  filter(injury_crash == TRUE, year >= 2024, !is.na(latitude)) |>
  select(crash_date, hour, weekday, street_name, weather_condition, 
         lighting_condition, first_crash_type, injuries_total, latitude, longitude)
nrow(crashes_detail)

# ===== 5. LOAD: write each file to data/summaries/ =====
# (Make sure you create the "summaries" folder inside your "data" folder first!)
write_csv(by_weather,          "data/summaries/by-weather.csv")
write_csv(by_lighting,         "data/summaries/by-lighting.csv")
write_csv(by_surface,          "data/summaries/by-surface.csv")
write_csv(by_hour,             "data/summaries/by-hour.csv")
write_csv(by_weekday_hour,     "data/summaries/by-weekday-hour.csv")
write_csv(daily_counts,        "data/summaries/daily-counts.csv")
write_csv(by_street,           "data/summaries/by-street.csv")
write_csv(by_spot,             "data/summaries/by-spot.csv")
write_csv(by_crash_type,       "data/summaries/by-crash-type.csv")
write_csv(by_hour_hit_and_run, "data/summaries/by-hour-hit-and-run.csv")
write_csv(crashes_detail,      "data/summaries/crashes-detail.csv")