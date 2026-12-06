# explore-crashes.R: grouping and summarizing the clean crash data
library(tidyverse)

# 1. Read clean data + lookups from public Raw links
crashes  <- read_csv("https://raw.githubusercontent.com/mmalo5/stat440-chicago-crashes/main/data/crashes-clean.csv")
weather_lookup <- read_csv("https://raw.githubusercontent.com/mmalo5/stat440-chicago-crashes/main/data/weather-lookup.csv")
str(crashes)

# 2. New time columns from crash_date (Week 4 Dates, inside mutate)
crashes_time <- crashes |>
  mutate(
    year    = as.numeric(format(crash_date, "%Y")),
    month   = as.numeric(format(crash_date, "%m")),
    hour    = as.numeric(format(crash_date, "%H")),
    weekday = format(crash_date, "%A") 
  )
str(crashes_time)

# 3. Injury flag:
crashes_time <- crashes_time |>
  mutate(injury_crash = injuries_total > 0)
count(crashes_time, injury_crash)
# DEFINITION: injury crash = at least one person injured (injuries_total > 0).
#   NA injuries_total stays NA (injury info not recorded), so shares use na.rm = TRUE.


# 4. First summary: crashes per year (one row per YEAR)
crashes_by_year <- crashes_time |>
  filter(year >= 2018, year <= 2025) |>
  group_by(year) |>
  summarize(n_crashes = n())
crashes_by_year
# VALIDATE: 2018 should be 118,952 (matches the year table from Nov 23)

# Injury Baseline: Out of 977,907 total crashes, 149,670 resulted in at least one injury (~15.3% of crashes with known injury status).
# 2020 Pandemic Drop: Annual crashes held steady around ~118,000 in 2018–2019 before dropping by 21.8% in 2020 (to 92,096).
# Post-2020 Plateau: Crash counts rebounded in 2021 and stabilized between 108,000 and 112,000 through 2025.

#crashes by month 2019-2021:
crashes_by_month_2019_to_2021 <- crashes_time |>
  filter(year >= 2019, year <= 2021) |>
  group_by(year, month) |>
  summarize(n_crashes = n())
print(crashes_by_month_2019_to_2021, n = 36)

#Mean crashes per DAY, March-April 2019 vs 2020
# Step 1: one row per DAY (count crashes each day)
daily_counts <- crashes_time |>
  filter(2020>=year, year>=2019, 4>=month, month>=3) |>
  mutate(date = as.Date(crash_date)) |>
  group_by(year, date) |>
  summarize(n_crashes = n(), .groups = "drop")
nrow(daily_counts)   # VALIDATE: 122 rows (61 days x 2 years)
as.data.frame(daily_counts)

# Step 2: one row per YEAR (average the daily counts)
daily_compare <- daily_counts |>
  group_by(year) |>
  summarize(
    mean_per_day = round(mean(n_crashes),2),
    sd_per_day = round(sd(n_crashes),2),
    n_days = n()
  )
as.data.frame(daily_compare)

covid_split <- daily_counts |>
  filter(year == 2020) |>
  mutate(period = case_when(
    date <  as.Date("2020-03-21") ~ "before order",
    .default = "after order"
  )) |>
  group_by(period) |>
  summarize(mean_per_day = round(mean(n_crashes), 2),
            sd_per_day = round(sd(n_crashes), 2),
            n_days = n())
as.data.frame(covid_split)
# VALIDATE: mean_per_day x 61 should equal that year's March + April total
#   (2019: 9,748 + 9,446)
# In March-April 2020, crashes averaged 268 per day before the Mar 21 stay-at-home order and 140 per day after, about half

# 5. Labels for weather: join the lookup on its shared key (Week 7 joins)
#    VALIDATE: row count is unchanged after the join (still 977,907)
crashes_weather <- crashes_time |>
  left_join(weather_lookup, by = "weather_id")
nrow(crashes_weather)


# 6. Injury share by WEATHER (one row per weather condition)
injury_by_weather <- crashes_weather |>
  group_by(weather_condition) |>
  summarize(
    n_crashes    = n(),
    injury_share = round(mean(injury_crash, na.rm = TRUE), 3)
  ) |>
  arrange(desc(injury_share))
injury_by_weather
# VALIDATE: n_crashes adds up to 977,907 -> sum(injury_by_weather$n_crashes)

# > sum(injury_by_weather$n_crashes) [1] 977907
# Highest-Risk Conditions: Blowing snow (19.4%), fog/smoke/haze (19.3%), and rain (18.9%) have the highest injury shares. Rain is the most trustworthy high-risk condition because it has a large number of crashes (79,418); blowing snow (630 crashes) is too small to trust.
#The Snow Paradox: Regular snow has a lower injury share (12.8%) than clear weather (15.8%), possibly because snow causes drivers to slow down, resulting in more low-speed fender-benders.


# 7. Crashes and injury share by HOUR (one row per hour, 0-23)
by_hour <- crashes_time |>
  group_by(hour) |>
  summarize(
    n_crashes    = n(),
    injury_share = round(mean(injury_crash, na.rm = TRUE), 3)
  )
print(by_hour, n = 24)
# VALIDATE: 24 rows
#Volume Peak: Total crash volume peaks during the afternoon rush hour from 3:00 PM to 5:00 PM, hitting a high of 76,007 crashes at 3:00 PM.
#Severity Peak: Injury share follows the reverse pattern: it is lowest during rush hour and peaks late at night (12:00–4:00 AM), reaching 19.1% at 2:00 AM, possibly due to higher speeds or impaired driving (not measured in this data).

# 8. Crashes by WEEKDAY x HOUR (for a dashboard heat map later)
by_weekday_hour <- crashes_time |>
  mutate(weekday = factor(weekday, levels = c("Monday", "Tuesday", "Wednesday",
                                              "Thursday", "Friday", "Saturday", "Sunday"))) |>
  group_by(weekday, hour) |>
  summarize(n_crashes = n(), .groups = "drop")
# VALIDATE: 168 rows (7 days x 24 hours)
nrow(by_weekday_hour)
# WHY factor(): text weekdays sort alphabetically (Friday, Monday...); levels = sets calendar order


# 9. Data-quality checks for the Limitations slide
# 9a. Share of crashes whose cause is NOT APPLICABLE (27) or UNABLE TO DETERMINE (37)
crashes_time |>
  summarize(share_unknown_cause = round(mean(cause_id %in% c(27, 37)), 3))
# 9b. Which streets have the most crashes with NO coordinates? (O'Hare / expressway idea)
crashes_time |>
  filter(is.na(latitude)) |>
  count(street_name) |>
  arrange(desc(n)) |>
  head(10)
#Missing Causes: 45.1% of all crashes list the primary cause as NOT APPLICABLE or UNABLE TO DETERMINE, limiting fault-based analysis.
#Missing Geocodes: Missing latitude/longitude values are heavily concentrated around O'Hare Airport (TERMINAL ST, OHARE ST) and major expressways, meaning map-based models will undercount highway and airport incidents.

# 10. Hit-and-run values before using that column
count(crashes_time, hit_and_run_i)
#Hit-and-Run Coding: 299,449 Y, 13,526 N, 664,932 NA. Because N is rare, I assume NA means 'not a hit-and-run' (the field seems filled mainly when Y); this assumption goes on the limitations slide.
