library(tidyverse)
library(lubridate)
library(vroom)
library(janitor)
library(sf)

# ------------------------------------------------------------------------------
# 1. Load Data
# ------------------------------------------------------------------------------
# Note: Update file path as needed.
# Handles common CitiBike schemas (started_at/ended_at or starttime/stoptime)
files <- list.files(path = "CitiBikeDatasets",
                    pattern = "20260[6-9]-citibike-tripdata_.*.csv$",
                    full.names=TRUE)

combined <- vroom::vroom(
  files, 
  col_types = cols(.default = "c")) |>
  clean_names() |>
  mutate(across(c(start_lat, start_lng, end_lat, end_lng), as.numeric))

combined <- combined |>
  filter(!is.na(start_station_id) & !is.na(start_lng) & !is.na(start_lat)) 

#trips_raw <- read_csv("citibike_trips.csv")

# Standardize datetime and station column names if necessary
trips <- combined %>%
  rename_with(~ case_when(
    .x %in% c("starttime", "Start Time") ~ "started_at",
    .x %in% c("stoptime", "End Time") ~ "ended_at",
    .x %in% c("start station id", "start_station_id") ~ "start_station_id",
    .x %in% c("end station id", "end_station_id") ~ "end_station_id",
    .x %in% c("start station name", "start_station_name") ~ "start_station_name",
    .x %in% c("end station name", "end_station_name") ~ "end_station_name",
    .x %in% c("start station latitude", "start_lat", "start_latitude") ~ "start_lat",
    .x %in% c("start station longitude", "start_lng", "start_longitude") ~ "start_lng",
    TRUE ~ .x
  )) %>%
  mutate(
    started_at = ymd_hms(started_at),
    ended_at = ymd_hms(ended_at)
  )
# Calculate total number of unique months in the dataset for normalization
num_months <- n_distinct(trips$start_year_month, na.rm = TRUE)
cat("Total distinct months in dataset:", num_months, "\n")

# ------------------------------------------------------------------------------
# 2. Extract Station Coordinates (1 row per station)
# ------------------------------------------------------------------------------
station_coords <- trips %>%
  filter(!is.na(start_station_id)) %>%
  group_by(start_station_id) %>%
  summarise(
    station_name = first(start_station_name),
    lat = mean(start_lat, na.rm = TRUE),
    lng = mean(start_lng, na.rm = TRUE),
    .groups = "drop"
  )

# ------------------------------------------------------------------------------
# 3. Aggregate Starts & Stops by Station, Month, and Hour (00-23)
# ------------------------------------------------------------------------------
# Hourly Starts per station and month
starts_monthly_hourly <- trips %>%
  filter(!is.na(start_station_id)) %>%
  mutate(hour = hour(started_at)) %>%
  group_by(start_station_id, start_year_month, hour) %>%
  summarise(starts = n(), .groups = "drop") %>%
  rename(station_id = start_station_id, year_month = start_year_month)

# Hourly Stops per station and month
stops_monthly_hourly <- trips %>%
  filter(!is.na(end_station_id)) %>%
  mutate(hour = hour(ended_at)) %>%
  group_by(end_station_id, end_year_month, hour) %>%
  summarise(stops = n(), .groups = "drop") %>%
  rename(station_id = end_station_id, year_month = end_year_month)

# Combine Starts and Stops by Station, Month, and Hour
full_grid <- expand_grid(
  station_id = unique(c(starts_monthly_hourly$station_id, stops_monthly_hourly$station_id)),
  hour = 0:23
)

monthly_hourly_flows <- full_join(
  starts_monthly_hourly,
  stops_monthly_hourly,
  by = c("station_id", "year_month", "hour")
) %>%
  mutate(
    starts = replace_na(starts, 0),
    stops = replace_na(stops, 0)
  )

# ------------------------------------------------------------------------------
# 4. Average and Normalize Metrics Across Months
# ------------------------------------------------------------------------------
# Compute average monthly starts and stops for each station at each hour of the day
station_hourly_avg <- monthly_hourly_flows %>%
  group_by(station_id, hour) %>%
  summarise(
    # Monthly average counts for this specific hour
    avg_monthly_starts = sum(starts) / num_months,
    avg_monthly_stops  = sum(stops) / num_months,
    .groups = "drop"
  ) %>%
  # Normalize by overall monthly average volume of the station
  group_by(station_id) %>%
  mutate(
    station_monthly_vol = sum(avg_monthly_starts + avg_monthly_stops),
    # Hourly proportion / normalized index (ratio of activity in this hour relative to 1/24th uniform distribution)
    norm_starts = ifelse(station_monthly_vol == 0, 0, (avg_monthly_starts * 24) / station_monthly_vol),
    norm_stops  = ifelse(station_monthly_vol == 0, 0, (avg_monthly_stops * 24) / station_monthly_vol)
  ) %>%
  ungroup()

# ------------------------------------------------------------------------------
# 5. Pivot Wide: One Row Per Station with 24 Hourly Columns for Starts & Stops
# ------------------------------------------------------------------------------
# Format hour strings as 2-digits (h00, h01, ..., h23)
station_hourly_formatted <- station_hourly_avg %>%
  mutate(hour_str = sprintf("h%02d", hour))

# Pivot starts and stops into wide columns
starts_wide <- station_hourly_formatted %>%
  pivot_wider(
    id_cols = station_id,
    names_from = hour_str,
    values_from = avg_monthly_starts,
    names_prefix = "starts_"
  )

stops_wide <- station_hourly_formatted %>%
  pivot_wider(
    id_cols = station_id,
    names_from = hour_str,
    values_from = avg_monthly_stops,
    names_prefix = "stops_"
  )

norm_starts_wide <- station_hourly_formatted %>%
  pivot_wider(
    id_cols = station_id,
    names_from = hour_str,
    values_from = norm_starts,
    names_prefix = "norm_starts_"
  )

norm_stops_wide <- station_hourly_formatted %>%
  pivot_wider(
    id_cols = station_id,
    names_from = hour_str,
    values_from = norm_stops,
    names_prefix = "norm_stops_"
  )

# ------------------------------------------------------------------------------
# 6. Assemble Final Station Dataset (1 Row per Station)
# ------------------------------------------------------------------------------
hourly_flows_wide <- station_coords %>%
  left_join(starts_wide, by = c("start_station_id" = "station_id")) %>%
  left_join(stops_wide, by = c("start_station_id" = "station_id")) %>%
  left_join(norm_starts_wide, by = c("start_station_id" = "station_id")) %>%
  left_join(norm_stops_wide, by = c("start_station_id" = "station_id")) %>%
  rename(station_id = start_station_id) %>%
  # Replace any NA wide values with 0
  mutate(across(starts_h00:norm_stops_h23, ~ replace_na(.x, 0))) %>%
  # Add overall monthly totals & summary imbalance indicators
  mutate(
    total_monthly_starts = rowSums(across(starts_h00:starts_h23)),
    total_monthly_stops  = rowSums(across(stops_h00:stops_h23)),
    total_monthly_volume = total_monthly_starts + total_monthly_stops,
    net_monthly_imbalance = total_monthly_starts - total_monthly_stops,
    overall_imbalance_ratio = abs(total_monthly_starts - total_monthly_stops) / 
      ifelse(total_monthly_volume == 0, 1, total_monthly_volume)
  )

# ------------------------------------------------------------------------------
# 7. Export Outputs for QGIS
# ------------------------------------------------------------------------------
write_csv(hourly_flows_wide, "citibike_hourly_flows_wide.csv")

cat("Processing complete! Generated 'citibike_hourly_flows_wide.csv' with 1 row per station.\n")

