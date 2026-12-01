# ==============================================================================
# NYC CitiBike Hourly Station Flow & Imbalance Analysis
# Target Use: Reorganizing CitiBike trip data for spatial analysis in QGIS
# ==============================================================================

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

# ------------------------------------------------------------------------------
# 2. Extract Station Spatial Coordinates
# ------------------------------------------------------------------------------
station_coords <- trips %>%
  filter(!is.na(start_station_id)) %>%
  group_by(start_station_id, start_station_name) %>%
  summarise(
    lat = mean(start_lat, na.rm = TRUE),
    lng = mean(start_lng, na.rm = TRUE),
    .groups = "drop"
  )

# ------------------------------------------------------------------------------
# 3. Aggregate Hourly Starts & Stops per Station
# ------------------------------------------------------------------------------
# Aggregated Trip STARTS
starts_hourly <- trips %>%
  filter(!is.na(start_station_id)) %>%
  mutate(
    datetime_hour = floor_date(started_at, "hour"),
    hour_of_day = hour(started_at)
  ) %>%
  group_by(start_station_id, datetime_hour, hour_of_day) %>%
  summarise(start_count = n(), .groups = "drop") %>%
  rename(station_id = start_station_id)

# Aggregated Trip STOPS
stops_hourly <- trips %>%
  filter(!is.na(end_station_id)) %>%
  mutate(
    datetime_hour = floor_date(ended_at, "hour"),
    hour_of_day = hour(ended_at)
  ) %>%
  group_by(end_station_id, datetime_hour, hour_of_day) %>%
  summarise(stop_count = n(), .groups = "drop") %>%
  rename(station_id = end_station_id)

# ------------------------------------------------------------------------------
# 4. Combine Hourly Flows & Calculate Balance Metrics
# ------------------------------------------------------------------------------
hourly_flows <- full_join(
  starts_hourly, 
  stops_hourly, 
  by = c("station_id", "datetime_hour", "hour_of_day")
) %>%
  mutate(
    start_count = replace_na(start_count, 0),
    stop_count = replace_na(stop_count, 0),
    total_activity = start_count + stop_count,                         # Station turnover / popularity
    net_flow = start_count - stop_count,                               # Net depletion (+) vs accumulation (-)
    imbalance_ratio = abs(start_count - stop_count) / 
      ifelse(total_activity == 0, 1, total_activity)   # 0 = Balanced, 1 = Pure 1-Way
  ) %>%
  left_join(station_coords, by = c("station_id" = "start_station_id"))

# ------------------------------------------------------------------------------
# 5. Build Overall Station Summary Table for QGIS GIS Integration
# ------------------------------------------------------------------------------
station_summary <- hourly_flows %>%
  group_by(station_id, start_station_name, lat, lng) %>%
  summarise(
    total_starts = sum(start_count),
    total_stops = sum(stop_count),
    total_volume = sum(total_activity),                 # Overall station activity count
    avg_hourly_volume = mean(total_activity),           # Mean hourly turnover rate
    net_imbalance = total_starts - total_stops,         # Total deficit vs surplus
    avg_imbalance_ratio = mean(imbalance_ratio),        # Mean asymmetry ratio (0-1)
    peak_hourly_deficit = max(net_flow),                # Max net outflow in an hour
    peak_hourly_surplus = abs(min(net_flow)),           # Max net inflow in an hour
    .groups = "drop"
  )

# ------------------------------------------------------------------------------
# 6. Export Output Files for QGIS & Further Analysis
# ------------------------------------------------------------------------------
write_csv(hourly_flows, "citibike_hourly_flows.csv")
write_csv(station_summary, "citibike_station_summary.csv")

cat("Processing complete!\nFiles exported:\n - citibike_hourly_flows.csv\n - citibike_station_summary.csv\n")

station_sf <- st_as_sf(station_summary, coords = c("lng", "lat"), crs = 4326) 
st_write(station_sf, "citibike_stations.gpkg", layer = "station_summary", append = FALSE)
