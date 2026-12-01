library(tidyverse)
library(lubridate)
library(janitor)
library(ggplot2)
library(sf)
library(tigris)
library(vroom)
library(scales)
options(tigris_use_cache = TRUE)

################################################################################
# 1. Importing Data

# Data Range 06/01/2026 - 09/30/2026 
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

nyc_ntas <- st_read("nynta2020_26c/nynta2020.shp")
nyc_background <- counties(state = "NY", cb = TRUE) |>
  filter(NAME %in% c("New York", "Kings", "Queens", "Bronx", "Richmond")) |>
  st_transform(crs = 4326)


################################################################################
# 2. Cleaning and Pre-Processing

# Split into start_stations
start_station <- combined |>
  group_by(start_station_name) |>
  summarise(
    total_starts = n(),
    start_lng = mean(start_lng, na.rm = TRUE),
    start_lat = mean(start_lat, na.rm = TRUE),
    .groups = "drop"
  )

end_station <- combined |>
  group_by(end_station_name) |>
  summarise(
    total_stops = n(),
    end_lng = mean(end_lng, na.rm = TRUE),
    end_lat = mean(end_lat, na.rm = TRUE),
    .groups = "drop"
  )

# Convert shape data into common 4326 format 
nyc_ntas_4326 <- st_transform(nyc_ntas, crs = 4326)

global_bbox <- st_bbox(nyc_ntas_4326)

start_station_4326 <- start_station %>%
  # Filter out missing, zero, or inverted coordinates
  filter(!is.na(start_lng) & !is.na(start_lat)) %>%
  filter(start_lng < 0 & start_lat > 0) %>% 
  st_as_sf(coords = c("start_lng", "start_lat"), crs = 4326, remove = TRUE)

# Now we have frequency of each of the start stations in June 2026
start_station_nta <- st_join(start_station_4326, nyc_ntas_4326, join = st_intersects) |>
  filter(!is.na(NTAName)) |>
  select(start_station_name, total_starts, geometry, NTAName,NTA2020,BoroCode, BoroName)


end_station_4326 <- end_station %>%
  # Filter out missing, zero, or inverted coordinates
  filter(!is.na(end_lng) & !is.na(end_lat)) %>%
  filter(end_lng < 0 & end_lat > 0) %>% 
  st_as_sf(coords = c("end_lng", "end_lat"), crs = 4326, remove = TRUE)

# Now we have frequency of each of the End stations in June 2026
end_station_nta <- st_join(end_station_4326, nyc_ntas_4326, join = st_intersects) |>
  filter(!is.na(NTAName)) |>
  select(end_station_name, total_stops, geometry, NTAName,NTA2020,BoroCode, BoroName)

################################################################################
# 3. Station Analysis

# Lets calculate net volume comparing total_starts - total_stops
# This tells us each station's net flow 
# Positive values represent outflow, negative values inflow

end_station_dropped <- end_station_nta |>
  st_drop_geometry()

start_station_dropped <- start_station_nta |>
  st_drop_geometry()

net_station <- start_station_dropped |>
  inner_join(
    end_station_dropped, 
    by = join_by(
      start_station_name == end_station_name
    ),
    suffix = c("_start", "_end"),
    keep = FALSE
  ) |>
  select(
    station_name = start_station_name,
    total_starts,
    total_stops,
    nta_name = NTAName_start,
    nta_id = NTA2020_start,
    boro_id = BoroCode_start,
    boro_name = BoroName_start
  ) |>
  # Compute net flow statistics
  mutate(
    net_flow = total_starts - total_stops,
    total_volume = total_starts + total_stops,
    imbalance_pct = (net_flow / total_volume) * 100,
    
    # std-dev & z score
    net_flow_zscore = (net_flow - mean(net_flow, na.rm = TRUE)) / sd(net_flow, na.rm = TRUE),
    imbalance_pct_zscore = (imbalance_pct - mean(imbalance_pct, na.rm = TRUE) /sd(imbalance_pct, na.rm = TRUE)),
  )

net_station_spatial <- net_station |>
  left_join(
    start_station_nta, 
    by = join_by(
      station_name == start_station_name,
    )
  ) |>
  select(
    station_name,
    nta_name,
    nta_id,
    boro_id,
    boro_name,
    total_starts = total_starts.x,
    total_stops,
    total_volume,
    net_flow,
    imbalance_pct,
    net_flow_zscore,
    imbalance_pct_zscore
  )

################################################################################
# 4 Station Plots

# Histogram to look at overall distribution
# Median and Mean for Histogram Lines
volume_median_val <- median(net_station_spatial$total_volume, na.rm = TRUE)
volume_mean_val   <- mean(net_station_spatial$total_volume, na.rm = TRUE)

volume_hist <-
  ggplot(net_station_spatial, aes(x = total_volume)) +
  # Histogram layer
  geom_histogram(
    bins = 30,                 # Adjust number of bars (or use binwidth = 2000)
    fill = "#2b2d42", 
    color = "white", 
    alpha = 0.85
  ) +
  # Add vertical lines for Median (blue dashed) and Mean (red solid)
  geom_vline(xintercept = volume_median_val, color = "#4cc9f0", linetype = "dashed", linewidth = 1) +
  geom_vline(xintercept = volume_mean_val, color = "#d90429", linetype = "solid", linewidth = 1) +
  
  # Format axes
  scale_x_continuous(labels = comma) +
  scale_y_continuous(labels = comma) +
  
  labs(
    title = "Uneven Distribition of CitiBike Station Trip Volume",
    subtitle = paste0("Blue Dashed = Median (", comma(round(volume_median_val)), 
                      ") | Red Solid = Mean (", comma(round(volume_mean_val)), ")"),
    x = "Total Volume Per CitiBike Station",
    y = "Number of Stations"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    panel.grid.minor = element_blank()
  )

print(volume_hist)


volume_log_hist <-
  ggplot(net_station_spatial, aes(x = total_volume)) +
  # Histogram layer
  geom_histogram(
    bins = 30,                 # Adjust number of bars (or use binwidth = 2000)
    fill = "#2b2d42", 
    color = "white", 
    alpha = 0.85
  ) +
  # Add vertical lines for Median (blue dashed) and Mean (red solid)
  geom_vline(xintercept = volume_median_val, color = "#4cc9f0", linetype = "dashed", linewidth = 1) +
  geom_vline(xintercept = volume_mean_val, color = "#d90429", linetype = "solid", linewidth = 1) +
  
  # Format axes
  scale_x_log10(labels = comma) +
  scale_y_continuous(labels = comma) +
  
  labs(
    title = "Logarithmic Distribition of CitiBike Station Trip Volume",
    subtitle = paste0("Blue Dashed = Median (", comma(round(volume_median_val)), 
                      ") | Red Solid = Mean (", comma(round(volume_mean_val)), ")"),
    x = "Total Volume Per CitiBike Station (Log Scale)",
    y = "Number of Stations"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    panel.grid.minor = element_blank()
  )

print(volume_log_hist)

net_flow_median <- median(net_station_spatial$net_flow, na.rm = TRUE)
net_flow_mean   <- mean(net_station_spatial$net_flow, na.rm = TRUE)

net_flow_hist <-
  ggplot(net_station_spatial, aes(x = net_flow)) +
  # Histogram layer
  geom_histogram(
    bins = 30,                 # Adjust number of bars (or use binwidth = 2000)
    fill = "#2b2d42", 
    color = "white", 
    alpha = 0.85
  ) +
  # Add vertical lines for Median (blue dashed) and Mean (red solid)
  geom_vline(xintercept = net_flow_median, color = "#4cc9f0", linetype = "dashed", linewidth = 1) +
  geom_vline(xintercept = net_flow_mean, color = "#d90429", linetype = "solid", linewidth = 1) +
  
  # Format axes
  scale_x_continuous(labels = comma) +
  scale_y_continuous(labels = comma) +
  
  labs(
    title = "Even Distribition of CitiBike Net Flow",
    subtitle = paste0("Blue Dashed = Median (", comma(round(volume_median_val)), 
                      ") | Red Solid = Mean (", comma(round(volume_mean_val)), ")"),
    x = "Net Volume Per CitiBike Station",
    y = "Number of Stations"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    panel.grid.minor = element_blank()
  )

print(net_flow_hist)

# Scatter Plot of Total Starts vs Total Stops per station
# Net flow Z score is used to color in the points, showing us our outliers

mean_starts <- mean(net_station_spatial$total_starts, na.rm = TRUE)
mean_stops  <- mean(net_station_spatial$total_stops, na.rm = TRUE)

station_scatter_plot <- ggplot(net_station_spatial, aes(x = total_starts, y = total_stops)) +
  geom_vline(xintercept = 0, color = "black", linewidth = 0.8) +
  geom_hline(yintercept = 0, color = "black", linewidth = 0.8) +
  # Starts == Stops line
  geom_abline(
    intercept = 0, 
    slope = 1, 
    linetype = "dotted", 
    color = "grey60", 
    linewidth = 0.6
  ) +
  
  # Average Starts Vertical Line
  geom_vline(
    xintercept = mean_starts, 
    linetype = "dashed", 
    color = "#0077b6", 
    linewidth = 0.8
  ) +
  
  # Average Stops Horizontal Line 
  geom_hline(
    yintercept = mean_stops, 
    linetype = "dashed", 
    color = "#d90429", 
    linewidth = 0.8
  ) +
  
  # Station Points (Colored by Net Flow Z-score)
  geom_point(
    aes(color = net_flow_zscore), 
    alpha = 0.6, 
    size = 1.8
  ) +
  annotate(
    "text", 
    x = mean_starts, 
    y = max(net_station_spatial$total_stops, na.rm = TRUE) * 0.9, 
    label = paste0(" Average Station Starts: ", comma(round(mean_starts))), 
    color = "#0077b6", 
    angle = 90, 
    vjust = -0.5, 
    fontface = "bold"
  ) +
  annotate(
    "text", 
    x = max(net_station_spatial$total_starts, na.rm = TRUE) * 0.9, 
    y = mean_stops, 
    label = paste0("Average Station Stops: ", comma(round(mean_stops))), 
    color = "#d90429", 
    vjust = -0.5, 
    fontface = "bold"
  ) +
  
  # Color Scale for Points
  scale_color_gradient2(
    low = "#0077b6",        # Inflow
    mid = "#ced4da",        # Balanced
    high = "#d90429",       # Outflow
    midpoint = 0,
    limits = c(-5, 5),     
    oob = squish,  
    name = "Net Flow\nZ-Score"
  ) +
  
  # Axis Formatting
  scale_x_continuous(labels = comma) +
  scale_y_continuous(labels = comma) +
  
  # Labels
  labs(
    title = " Citibike Station Total Starts vs. Total Stops, Colored Dots represent Z-score (deviation from average)",
    subtitle = "Dashed lines represent citywide station averages | Dotted line represents perfectly balanced flow (1:1)",
    x = "Total Station Starts (Departures)",
    y = "Total Station Stops (Arrivals)",
  ) +
  
  # Styling
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, color = "grey30"),
    panel.grid.minor = element_blank()
  )

print(station_scatter_plot)

#Find Outliers

outlier_stations <- net_station_spatial |>
  st_drop_geometry() |>
  filter(abs(net_flow_zscore) >= 2.0) |>
  mutate(
    outlier_type = if_else(net_flow_zscore > 0, "High Outflow (Exporter)", "High Inflow (Importer)"),
    # Reorder station names for plotting
    station_name = reorder(station_name, net_flow_zscore)
  )

outliers_plot <-ggplot(
  outlier_stations, 
  aes(x = station_name, y = net_flow_zscore, fill = outlier_type)
) +
  geom_col() +
  geom_hline(
    yintercept = c(-2, 0, 2),
    linetype = c("dashed", "solid", "dashed"),
    color = c("black", "black", "black")
  ) +
  coord_flip() +
  scale_fill_manual(values = c("High Outflow (Exporter)" = "#d90429", "High Inflow (Importer)" = "#0077b6")) +
  labs(
    title = "100+ Stations with unbalanced flow (|Z-Score| ≥ 2.0)",
    subtitle = "Stations operating beyond 2 standard deviations from the NYC average",
    x = "Station Name",
    y = "Net Flow Z-Score",
    fill = "Outlier Type"
  ) +
  theme_minimal()

print(outliers_plot)


################################################################################
# 5. NTA Level Analysis

nta_net <- net_station_spatial |> 
  st_drop_geometry() |> 
  group_by(nta_id) |>
  summarise(
    nta_total_starts = sum(total_starts, na.rm = TRUE),
    nta_total_stops = sum(total_stops, na.rm = TRUE),
    nta_net_flow = sum(net_flow,na.rm = TRUE),
    nta_total_volume = sum(total_volume, na.rm = TRUE),
    nta_imbalance_pct = (nta_net_flow / nta_total_volume) * 100,
    .groups = "drop"
  ) |> 
  mutate(
    nta_net_flow_zscore = (nta_net_flow - mean(nta_net_flow, na.rm = TRUE)) /
      sd(nta_net_flow, na.rm = TRUE),
    nta_imbalance_pct_zscore = (nta_imbalance_pct - mean(nta_imbalance_pct, na.rm = TRUE)) /
      sd(nta_imbalance_pct, na.rm = TRUE),
  )

nta_net_spatial <- nyc_ntas_4326 |>
  inner_join(
    nta_net, 
    by = join_by(
      NTA2020 == nta_id
    )
  ) |>
  select(
    nta_id = NTA2020,
    nta_name = NTAName,
    boro_id = BoroCode,
    boro_name = BoroName,
    nta_total_starts,
    nta_total_stops,
    nta_net_flow,
    nta_total_volume,
    nta_imbalance_pct,
    nta_net_flow_zscore,
    nta_imbalance_pct_zscore,
    geometry,
  ) 


################################################################################
# 6. NTA Plots

mean_starts <- mean(nta_net_spatial$nta_total_starts, na.rm = TRUE)
mean_stops  <- mean(nta_net_spatial$nta_total_stops, na.rm = TRUE)

station_scatter_plot <- ggplot(nta_net_spatial, aes(x = nta_total_starts, y = nta_total_stops)) +
  geom_vline(xintercept = 0, color = "black", linewidth = 0.8) +
  geom_hline(yintercept = 0, color = "black", linewidth = 0.8) +
  # Starts == Stops line
  geom_abline(
    intercept = 0, 
    slope = 1, 
    linetype = "dotted", 
    color = "grey60", 
    linewidth = 0.6
  ) +
  
  # Average Starts Vertical Line
  geom_vline(
    xintercept = mean_starts, 
    linetype = "dashed", 
    color = "#0077b6", 
    linewidth = 0.8
  ) +
  
  # Average Stops Horizontal Line 
  geom_hline(
    yintercept = mean_stops, 
    linetype = "dashed", 
    color = "#d90429", 
    linewidth = 0.8
  ) +
  
  # Station Points (Colored by Net Flow Z-score)
  geom_point(
    aes(color = nta_net_flow_zscore), 
    alpha = 0.6, 
    size = 1.8
  ) +
  annotate(
    "text", 
    x = mean_starts, 
    y = max(nta_net_spatial$nta_total_stops, na.rm = TRUE) * 0.9, 
    label = paste0(" Average NTA Starts: ", comma(round(mean_starts))), 
    color = "#0077b6", 
    angle = 90, 
    vjust = -0.5, 
    fontface = "bold"
  ) +
  annotate(
    "text", 
    x = max(nta_net_spatial$nta_total_starts, na.rm = TRUE) * 0.9, 
    y = mean_stops, 
    label = paste0("Average NTA Stops: ", comma(round(mean_stops))), 
    color = "#d90429", 
    vjust = -0.5, 
    fontface = "bold"
  ) +
  
  # Color Scale for Points
  scale_color_gradient2(
    low = "#0077b6",        # Inflow
    mid = "#ced4da",        # Balanced
    high = "#d90429",       # Outflow
    midpoint = 0,
    limits = c(-5, 5),     
    oob = squish,  
    name = "Net Flow\nZ-Score"
  ) +
  
  # Axis Formatting
  scale_x_continuous(labels = comma) +
  scale_y_continuous(labels = comma) +
  
  # Labels
  labs(
    title = " NTA Total Starts vs. Total Stops, Colored Dots represent Z-score (deviation from average)",
    subtitle = "Dashed lines represent citywide NTA averages | Dotted line represents perfectly balanced flow (1:1)",
    x = "Total Station Starts (Departures)",
    y = "Total Station Stops (Arrivals)",
  ) +
  
  # Styling
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, color = "grey30"),
    panel.grid.minor = element_blank()
  )

print(station_scatter_plot)

# Outlier dataframe

outlier_nta <- nta_net_spatial |>
  filter(abs(nta_net_flow_zscore) >= 2.0) |>
  mutate(
    outlier_type = if_else(nta_net_flow_zscore > 0, "High Outflow (Exporter)", "High Inflow (Importer)"),
    # Reorder station names for plotting
    nta_name = reorder(nta_name, nta_net_flow_zscore)
  )

outlier_nta_plot <-ggplot(
  outlier_nta, 
  aes(x = nta_name, y = nta_net_flow_zscore, fill = outlier_type)
) +
  geom_col() +
  geom_hline(
    yintercept = c(-2, 0, 2),
    linetype = c("dashed", "solid", "dashed"),
    color = c("red", "black", "red")
  ) +
  coord_flip() +
  scale_fill_manual(values = c("High Outflow (Exporter)" = "#d90429", "High Inflow (Importer)" = "#0077b6")) +
  labs(
    title = "Significant NTA Net Flow Outliers (|Z-Score| ≥ 2.0)",
    subtitle = "NTA's operating beyond 2 standard deviations from the NYC average",
    x = "NTA Name",
    y = "Net Flow Z-Score",
    fill = "Outlier Type"
  ) +
  theme_minimal()

print(outlier_nta_plot)

################################################################################
# NTA Map Plots

bbox <- st_bbox(nta_net_spatial)

lon_buffer <- (bbox["xmax"] - bbox["xmin"]) * 0.03
lat_buffer <- (bbox["ymax"] - bbox["ymin"]) * 0.03

nta_net_plot <- ggplot(nta_net_spatial) +
  geom_sf(
    data = nyc_ntas_4326, 
    color = "#adb5bd", 
    linewidth = 0.3
  ) +
  geom_sf(
    aes(fill = nta_net_flow_zscore), 
    color = "#453806",     # White polygon borders for clarity
    linewidth = 0.2
  ) +
  
  # Diverging color scale centered at Z = 0 (Mean)
  scale_fill_gradient2(
    low = "#0077b6",       # Inflow
    mid = "#f8f9fa",       # Balanced NTAs
    high = "#FF0505",      # Outflow
    midpoint = 0,
    limits = c(-5, 5),     
    oob = squish,          
    name = "Net Flow\nZ-Score"
  ) +
  
  # Coordinate framing
  coord_sf(
    xlim = c(bbox["xmin"], bbox["xmax"]), 
    ylim = c(bbox["ymin"], bbox["ymax"]),
    crs = 4326, 
    expand = FALSE
  ) +
  
  # Labels
  labs(
    title = "NTA's with Net Flow Imbalance (Red = Outflow) (Blue = Inflow)",
    x = "Longitude",
    y = "Latitude"
  ) +
  
  # Minimal map theme styling
  theme_minimal() +
  theme(
    panel.background = element_rect(fill = "#e9ecef", color = NA), # Soft light grey background for water/outside
    panel.grid = element_line(color = "white", linewidth = 0.2),
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "grey30"),
    legend.position = "right"
  )
print(nta_net_plot)


# NTA Outlier Plot

outlier_nta_map <- ggplot(outlier_nta) +
  geom_sf(
    data = nyc_ntas_4326, 
    color = "#adb5bd", 
    linewidth = 0.3
  ) +
  geom_sf(
    aes(fill = nta_net_flow_zscore), 
    color = "#453806",    
    linewidth = 0.2
  ) +
  scale_fill_gradient2(
    low = "#0077b6",       # Inflow
    mid = "#f8f9fa",       # Balanced 
    high = "#FF0505",      # Outflow
    midpoint = 0,
    limits = c(-5, 5),     
    oob = squish,
    name = "Net Flow\nZ-Score"
  ) +
  
  coord_sf(
    xlim = c(bbox["xmin"], bbox["xmax"]), 
    ylim = c(bbox["ymin"], bbox["ymax"]),
    crs = 4326, 
    expand = FALSE
  ) +
  
  # Labels
  labs(
    title = "Outlier NTA's with Net Flow Imbalance (|Z-Score| >= 2) ",
    subtitle = "Red = Outflow, Blue = Inflow",
    x = "Longitude",
    y = "Latitude"
  ) +
  
  theme_minimal() +
  theme(
    panel.background = element_rect(fill = "#e9ecef", color = NA), 
    panel.grid = element_line(color = "white", linewidth = 0.2),
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11, color = "grey30"),
    legend.position = "right"
  )
print(outlier_nta_map)
################################################################################

