# ============================================================
# SeaLight Research Internship — Week 5 Analysis Script
# Chinese Fishing Fleet Activity off Quảng Ngãi, Vietnam
# ============================================================
# INSTALL AND LOAD LIBRARIES
install.packages(c("lubridate", "hexbin", "ggspatial", "sf",
                   "maps", "dplyr", "ggplot2", "tidyr"))
library(lubridate)
library(dplyr)
library(ggplot2)
library(maps)
library(sf)
library(hexbin)
library(ggspatial)
library(tidyr)

# ============================================================
# LOAD VIETNAM EEZ BOUNDARY
# Source: Marine Regions MRGID 8484
# ============================================================
eez_url <- "https://geo.vliz.be/geoserver/wfs?request=getfeature&service=wfs&version=1.1.0&typename=MarineRegions:eez&outputformat=json&filter=%3CPropertyIsEqualTo%3E%3CPropertyName%3Emrgid%3C%2FPropertyName%3E%3CLiteral%3E8484%3C%2FLiteral%3E%3C%2FPropertyIsEqualTo%3E"
eez <- st_read(eez_url)

# ============================================================
# STEP 1 — COMBINE ALL CSV FILES
# ============================================================
setwd("~/Desktop/Stanford Internship/Option B")
files <- list.files(pattern = "*.csv")
df <- bind_rows(lapply(files, function(f) {
  read.csv(f, colClasses = "character")
}))
cat("Total rows:", nrow(df), "\n")
cat("Total unique vessels:", length(unique(df$MMSI)), "\n")

# ============================================================
# STEP 2 — PARSE TIMESTAMPS AND COORDINATES
# ============================================================
df$date <- ymd_hms(df$AIS.timestamp)
df$Latitude <- as.numeric(df$Latitude)
df$Longitude <- as.numeric(df$Longitude)
df$year <- year(df$date)
df$month <- month(df$date, label = TRUE)
cat("Date range:", format(range(df$date, na.rm = TRUE)), "\n")

# ============================================================
# STEP 3 — IDENTIFY AND REMOVE EQUIPMENT/NET TRANSPONDERS
# Method: vessels that appear at same place/time as another
# vessel >= 25% of the time are likely equipment (nets, buoys)
# Precision: 3 decimal places (~100m), 5 minute window
# ============================================================
df_rounded <- df %>%
  mutate(
    round_lat = round(Latitude, 3),
    round_lon = round(Longitude, 3),
    round_time = floor_date(date, "5 minutes")
  )

co_location <- df_rounded %>%
  select(MMSI, round_lat, round_lon, round_time) %>%
  inner_join(
    df_rounded %>% select(MMSI, round_lat, round_lon, round_time),
    by = c("round_lat", "round_lon", "round_time"),
    suffix = c("_1", "_2"),
    relationship = "many-to-many"
  ) %>%
  filter(MMSI_1 != MMSI_2)

vessel_totals <- df %>%
  group_by(MMSI) %>%
  summarise(total_records = n(), .groups = "drop")

match_rates <- co_location %>%
  group_by(MMSI_1) %>%
  summarise(match_count = n(), .groups = "drop") %>%
  left_join(vessel_totals, by = c("MMSI_1" = "MMSI")) %>%
  mutate(match_pct = match_count / total_records * 100) %>%
  arrange(desc(match_pct))

# METHOD COMPARISON
equipment_by_pct <- match_rates %>%
  filter(match_pct >= 25) %>%
  pull(MMSI_1)
cat("Vessels flagged by percentage only (>=25%):", length(equipment_by_pct), "\n")

equipment_by_count <- match_rates %>%
  filter(match_count >= 100) %>%
  pull(MMSI_1)
cat("Vessels flagged by count only (>=100):", length(equipment_by_count), "\n")

equipment_by_both <- match_rates %>%
  filter(match_pct >= 25 & match_count >= 100) %>%
  pull(MMSI_1)
cat("Vessels flagged by both combined:", length(equipment_by_both), "\n")

# FINAL CHOICE — using 25% percentage threshold only
equipment_mmsi <- equipment_by_pct
cat("Final equipment removed:", length(equipment_mmsi), "\n")

# ============================================================
# STEP 4 — CREATE CLEAN DATASET
# ============================================================
df_clean <- df %>%
  filter(!MMSI %in% equipment_mmsi)

cat("Clean vessel count:", length(unique(df_clean$MMSI)), "\n")
cat("Clean row count:", nrow(df_clean), "\n")

# ============================================================
# STEP 5 — APPLY VIETNAM EEZ BOUNDARY FILTER
# Source: Marine Regions MRGID 8484
# Min Lat: 6.0442N, Max Lat: 21.5472N
# Min Lon: 102.2032E, Max Lon: 112.8816E
# ============================================================
df_clean_eez <- df_clean %>%
  filter(Longitude >= 102.2032 & Longitude <= 112.8816 &
           Latitude >= 6.0442 & Latitude <= 21.5472)

cat("Clean vessels inside EEZ:", length(unique(df_clean_eez$MMSI)), "\n")
cat("Clean rows inside EEZ:", nrow(df_clean_eez), "\n")

# ============================================================
# STEP 6 — CREATE FISHING EVENTS DATASET (EEZ FILTERED)
# ============================================================
df_fishing <- df_clean_eez %>%
  filter(grepl("fishing", Events, ignore.case = TRUE)) %>%
  mutate(
    year = year(date),
    month = month(date, label = TRUE)
  )

cat("Fishing event rows inside EEZ:", nrow(df_fishing), "\n")

# ============================================================
# STEP 7 — FILTER FOR QUANG NGAI HOTSPOT AREA
# Approximate bounds: 14-16N, 109-111E
# ============================================================
df_fishing_qn <- df_fishing %>%
  filter(Latitude >= 14 & Latitude <= 16 &
           Longitude >= 109 & Longitude <= 111)

cat("Fishing events in Quang Ngai area:", nrow(df_fishing_qn), "\n")

# ============================================================
# STEP 8 — WORLD MAP BASE LAYER
# ============================================================
world <- map_data("world")
# ============================================================
# FIGURE 1
# ============================================================
ggplot() +
  geom_polygon(data = world, aes(x = long, y = lat, group = group),
               fill = "lightgray", color = "darkgray", linewidth = 0.3) +
  geom_sf(data = eez, fill = "lightblue", alpha = 0.2, color = "blue",
          linewidth = 0.8, linetype = "dashed", inherit.aes = FALSE) +
  geom_hex(data = df_fishing, aes(x = Longitude, y = Latitude),
           bins = 300, alpha = 0.9) +
  scale_fill_gradientn(
    colors = c("#FFF7BC", "#FEC44F", "#D95F0E", "#993404", "#4D1A00"),
    trans = "log10",
    breaks = c(1, 10, 100, 1000, 10000),
    labels = scales::label_number(big.mark = ","),
    name = "Fishing Events\n(log scale)"
  ) +
  coord_sf(xlim = c(100, 118), ylim = c(5, 25)) +
  annotate("text", x = 108.5, y = 15.1, label = "Quảng Ngãi",
           color = "darkgreen", size = 3, fontface = "bold") +
  annotate("segment", x = 109.2, xend = 109.8, y = 15.1, yend = 15.3,
           arrow = arrow(length = unit(0.2, "cm")), color = "black") +
  annotation_scale(location = "bl", width_hint = 0.3, unit_category = "metric") +
  labs(title = "This Fleet's Fishing Activity Inside Vietnam's EEZ",
       subtitle = "107 tracked Chinese vessels | January 2024 – May 2026",
       x = "Longitude", y = "Latitude") +
  theme_minimal()
ggsave("GRAPH 1.png", width = 8, height = 10, dpi = 300)
# ============================================================
#FIGURE 2
# ============================================================
all_combos <- expand_grid(
  year = c(2024, 2025, 2026),
  month = factor(month.abb, levels = month.abb, ordered = TRUE)
)

fishing_by_month_full <- all_combos %>%
  left_join(fishing_by_month, by = c("year", "month")) %>%
  mutate(has_data = !(year == 2026 & !month %in% c("Jan","Feb","Mar","Apr","May")))

ggplot(fishing_by_month_full, aes(x = month, y = factor(year), fill = fishing_events)) +
  geom_tile(color = "white", linewidth = 0.5) +
  geom_tile(data = filter(fishing_by_month_full, !has_data),
            fill = "grey85", color = "white", linewidth = 0.5) +
  scale_fill_gradient(low = "yellow", high = "red", na.value = "grey85",
                      limits = c(0, max(fishing_by_month$fishing_events, na.rm = TRUE))) +
  labs(title = "Chinese Fishing Activity by Month and Year",
       subtitle = "Inside Vietnam EEZ | January 2024 – May 2026 | Grey = no data collected",
       x = "Month", y = "Year",
       fill = paste0("Fishing Events\n(max = ", 
                     scales::comma(max(fishing_by_month$fishing_events, na.rm = TRUE)), ")")) +
  theme_minimal()
ggsave("GRAPH 2.png", width = 10, height = 6, dpi = 300)
# ============================================================
#FIGURE 3
# ============================================================
ports <- data.frame(
  port = c("Beihai", "Qinzhou", "Hepu", "Fangchenggang"),
  lat = c(21.48, 21.95, 21.67, 21.61),
  lon = c(109.12, 108.62, 109.21, 108.35),
  label_lat = c(20.6, 22.6, 22.0, 20.9),
  label_lon = c(110.3, 108.9, 110.0, 107.1)
)

ggplot() +
  geom_polygon(data = world, aes(x = long, y = lat, group = group),
               fill = "lightgray", color = "darkgray", linewidth = 0.3) +
  geom_sf(data = eez, fill = "lightblue", alpha = 0.2, color = "blue",
          linewidth = 0.8, linetype = "dashed", inherit.aes = FALSE) +
  geom_point(data = df_clean, aes(x = Longitude, y = Latitude),
             color = "red", size = 0.05, alpha = 0.03) +
  geom_point(data = ports, aes(x = lon, y = lat),
             color = "darkgreen", size = 2) +
  geom_segment(data = ports, aes(x = lon, y = lat, xend = label_lon, yend = label_lat),
               color = "darkgreen", linewidth = 0.3, linetype = "dotted") +
  geom_text(data = ports, aes(x = label_lon, y = label_lat, label = port),
            size = 3, fontface = "bold", color = "darkgreen") +
  annotate("point", x = 110.0, y = 15.2, color = "red", size = 5, shape = 8) +
  annotate("text", x = 111.5, y = 15.2, label = "Quảng Ngãi\nFishing Ground",
           color = "darkgreen", size = 3, fontface = "bold") +
  coord_sf(xlim = c(100, 118), ylim = c(5, 25)) +
  labs(title = "Chinese Fishing Fleet — Home Ports and Vessel Tracks",
       subtitle = "Green = home ports | Red = vessel tracks | January 2024 – May 2026",
       x = "Longitude", y = "Latitude") +
  annotation_scale(location = "bl", width_hint = 0.3, unit_category = "metric") +
  theme_minimal()
ggsave("GRAPH 3.png", width = 8, height = 10, dpi = 300)

# ============================================================
# Figure 4-6
# ============================================================
install.packages("cowplot")
library(cowplot)

# Locator inset - shows where the zoomed box sits within the wider region
locator <- ggplot() +
  geom_polygon(data = world, aes(x = long, y = lat, group = group),
               fill = "lightgray", color = "darkgray", linewidth = 0.2) +
  geom_rect(aes(xmin = 108, xmax = 112, ymin = 13, ymax = 17),
            fill = NA, color = "red", linewidth = 0.8) +
  coord_sf(xlim = c(100, 118), ylim = c(5, 25)) +
  theme_void() +
  theme(panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5))

for (yr in c(2024, 2025, 2026)) {
  df_year <- df_clean %>% filter(year == yr)
  
  date_label <- if (yr == 2026) {
    paste(yr, "(January–May only)")
  } else {
    as.character(yr)
  }
  
  p <- ggplot() +
    geom_polygon(data = world, aes(x = long, y = lat, group = group),
                 fill = "lightgray", color = "darkgray", linewidth = 0.3) +
    geom_sf(data = eez, fill = "lightblue", alpha = 0.2, color = "blue",
            linewidth = 0.8, linetype = "dashed", inherit.aes = FALSE) +
    geom_point(data = df_year, aes(x = Longitude, y = Latitude),
               color = "darkred", size = 0.3, alpha = 0.15) +
    annotate("point", x = 110.0, y = 15.2, color = "darkblue",
             size = 5, shape = 8) +
    annotate("text", x = 110.3, y = 15.45, label = "Quảng Ngãi\nFishing Ground",
             color = "darkblue", size = 3, fontface = "bold", hjust = 0) +
    coord_sf(xlim = c(108, 112), ylim = c(13, 17)) +
    labs(title = paste("Chinese Fishing Fleet Vessel Tracks —", date_label),
         subtitle = "Darker areas indicate higher vessel density",
         x = "Longitude", y = "Latitude") +
    theme_minimal()
  
  p_with_inset <- ggdraw(p) +
    draw_plot(locator, x = 0.72, y = 0.72, width = 0.25, height = 0.25)
  
  ggsave(paste0("vessel_tracks_", yr, ".png"),
         plot = p_with_inset, width = 8, height = 8, dpi = 300)
  print(p_with_inset)
}
# ============================================================
# STEP 14 — VESSELS ON STATION OVER TIME (QUANG NGAI ONLY)
# ============================================================
vessels_per_day_qn <- df_fishing_qn %>%
  mutate(day = as.Date(date)) %>%
  group_by(day) %>%
  summarise(vessel_count = n_distinct(MMSI))

ggplot(vessels_per_day_qn, aes(x = day, y = vessel_count)) +
  geom_line(color = "steelblue", linewidth = 0.8) +
  geom_smooth(se = FALSE, color = "red", linetype = "dashed") +
  labs(title = "Chinese Vessels Fishing in Quảng Ngãi Area",
       subtitle = "Filtered to 14-16°N, 109-111°E | January 2024 – May 2026",
       x = "Date", y = "Number of Vessels") +
  theme_minimal()
ggsave("vessels_quangngai_over_time.png", width = 10, height = 6, dpi = 300)

# ============================================================
# STEP 15 — VESSELS ON STATION OVER TIME (FULL EEZ)
# ============================================================
vessels_per_day_eez <- df_clean_eez %>%
  mutate(day = as.Date(date)) %>%
  group_by(day) %>%
  summarise(vessel_count = n_distinct(MMSI))

ggplot(vessels_per_day_eez, aes(x = day, y = vessel_count)) +
  geom_line(color = "steelblue", linewidth = 0.8) +
  geom_smooth(se = FALSE, color = "red", linetype = "dashed") +
  labs(title = "Chinese Fishing Vessels Inside Vietnam's EEZ",
       subtitle = "January 2024 – May 2026",
       x = "Date", y = "Number of Vessels") +
  theme_minimal()
ggsave("vessels_eez_over_time.png", width = 10, height = 6, dpi = 300)

# ============================================================
# STEP 18 — EVENT TYPE DISTRIBUTION (DYNAMIC)
# ============================================================
event_counts <- df_clean_eez %>%
  filter(Events != "") %>%
  separate_rows(Events, sep = ", ") %>%
  mutate(Events = trimws(Events)) %>%
  filter(Events != "") %>%
  count(Events, name = "count") %>%
  arrange(desc(count))

print(event_counts)

ggplot(event_counts, aes(x = reorder(Events, count), y = count, fill = count)) +
  geom_bar(stat = "identity") +
  scale_fill_gradient(low = "steelblue", high = "red") +
  coord_flip() +
  labs(title = "Chinese Fishing Fleet — All Event Types Inside EEZ",
       subtitle = "January 2024 – May 2026",
       x = "Event Type", y = "Number of Events") +
  theme_minimal() +
  theme(legend.position = "none")
ggsave("event_type_distribution_dynamic.png", width = 10, height = 6, dpi = 300)
# ============================================================
install.packages("geosphere")
library(geosphere)

# Quảng Ngãi hotspot center (from your Fig 1/8 analysis)
hotspot <- c(110.0, 15.2)  # lon, lat

# Quảng Ngãi mainland coast (approximate nearest point)
quang_ngai_coast <- c(108.9, 15.1)  # lon, lat

# Ly Son Island
ly_son <- c(109.11, 15.38)  # lon, lat

# Calculate distances in nautical miles
dist_to_coast_km <- distHaversine(hotspot, quang_ngai_coast) / 1000
dist_to_coast_nm <- dist_to_coast_km / 1.852

dist_to_lyson_km <- distHaversine(hotspot, ly_son) / 1000
dist_to_lyson_nm <- dist_to_lyson_km / 1.852

cat("Distance from hotspot to Quảng Ngãi coast:", round(dist_to_coast_nm, 1), "nm\n")
cat("Distance from hotspot to Lý Sơn Island:", round(dist_to_lyson_nm, 1), "nm\n")
# Get actual fishing events in the Quang Ngai hotspot
hotspot_events <- df_fishing_qn %>%
  select(Latitude, Longitude) %>%
  distinct()

# Calculate distance from EVERY point to Ly Son Island and the coast
ly_son <- c(109.11, 15.38)
quang_ngai_coast <- c(108.9, 15.1)

hotspot_events <- hotspot_events %>%
  mutate(
    dist_to_lyson_nm = distHaversine(cbind(Longitude, Latitude), 
                                     matrix(ly_son, ncol=2, nrow=n(), byrow=TRUE)) / 1852,
    dist_to_coast_nm = distHaversine(cbind(Longitude, Latitude), 
                                     matrix(quang_ngai_coast, ncol=2, nrow=n(), byrow=TRUE)) / 1852
  )

# Summary stats
cat("Closest point to Ly Son:", round(min(hotspot_events$dist_to_lyson_nm), 1), "nm\n")
cat("Median distance to Ly Son:", round(median(hotspot_events$dist_to_lyson_nm), 1), "nm\n")
cat("Closest point to coast:", round(min(hotspot_events$dist_to_coast_nm), 1), "nm\n")
cat("Median distance to coast:", round(median(hotspot_events$dist_to_coast_nm), 1), "nm\n")
# Get actual fishing events in the Quang Ngai hotspot
hotspot_events <- df_fishing_qn %>%
  select(Latitude, Longitude) %>%
  distinct()

# Calculate distance from EVERY point to Ly Son Island and the coast
ly_son <- c(109.11, 15.38)
quang_ngai_coast <- c(108.9, 15.1)

hotspot_events <- hotspot_events %>%
  mutate(
    dist_to_lyson_nm = distHaversine(cbind(Longitude, Latitude), 
                                     matrix(ly_son, ncol=2, nrow=n(), byrow=TRUE)) / 1852,
    dist_to_coast_nm = distHaversine(cbind(Longitude, Latitude), 
                                     matrix(quang_ngai_coast, ncol=2, nrow=n(), byrow=TRUE)) / 1852
  )

# Summary stats
cat("Closest point to Ly Son:", round(min(hotspot_events$dist_to_lyson_nm), 1), "nm\n")
cat("Median distance to Ly Son:", round(median(hotspot_events$dist_to_lyson_nm), 1), "nm\n")
cat("Closest point to coast:", round(min(hotspot_events$dist_to_coast_nm), 1), "nm\n")
cat("Median distance to coast:", round(median(hotspot_events$dist_to_coast_nm), 1), "nm\n")

cat("Distance from hotspot to Quảng Ngãi coast:", round(dist_to_coast_nm, 1), "nm\n")
cat("Distance from hotspot to Lý Sơn Island:", round(dist_to_lyson_nm, 1), "nm\n")
cat("Median distance to coast:", round(median(hotspot_events$dist_to_coast_nm), 1), "nm\n")
cat("Median distance to Ly Son:", round(median(hotspot_events$dist_to_lyson_nm), 1), "nm\n")
# ============================================================
# ============================================================
jan_may_comparison <- df_fishing_qn %>%
  mutate(month_num = month(date)) %>%
  filter(month_num >= 1 & month_num <= 5) %>%
  mutate(day = as.Date(date)) %>%
  group_by(year) %>%
  summarise(
    unique_vessels = n_distinct(MMSI),
    total_fishing_events = n(),
    days_covered = n_distinct(day),
    avg_vessels_per_day = n_distinct(MMSI) / n_distinct(day)
  )

print(jan_may_comparison)

vessels_per_day_qn_janmay <- vessels_per_day_qn_janmay %>%
  mutate(year_group = year(day))

ggplot(vessels_per_day_qn_janmay, aes(x = day, y = vessel_count, group = year_group)) +
  geom_line(color = "steelblue", linewidth = 0.8) +
  geom_smooth(method = "lm", se = FALSE, color = "red", linetype = "dashed") +
  labs(title = "Chinese Vessels Fishing in Quảng Ngãi Area (Jan–May only)",
       subtitle = "Like-for-like comparison across 2024, 2025, 2026 | 14-16°N, 109-111°E",
       x = "Date", y = "Number of Vessels") +
  theme_minimal()
ggsave("fig8_jan_may_linear_trend.png", width = 10, height = 6, dpi = 300)


df_clean_eez %>%
  mutate(day = as.Date(date)) %>%
  summarise(
    total_days_with_activity = n_distinct(day),
    earliest_day = min(day, na.rm = TRUE),
    latest_day = max(day, na.rm = TRUE),
    total_days_in_range = as.numeric(max(day, na.rm = TRUE) - min(day, na.rm = TRUE)) + 1
  )
# ============================================================
# GUIVEIYU19021 — MARITIME MILITIA INVESTIGATION
# ============================================================
# Load the full dataset
full_df <- read.csv("~/Desktop/Stanford Internship/Full Data Set/412501518.csv", 
                    colClasses = "character")

# Parse dates and coordinates
full_df$date <- ymd_hms(full_df$AIS.timestamp)
full_df$Latitude <- as.numeric(full_df$Latitude)
full_df$Longitude <- as.numeric(full_df$Longitude)
full_df$year <- year(full_df$date)

# Basic identity check
cat("Total rows:", nrow(full_df), "\n")
full_df %>% distinct(MMSI, Vessel.name)

# Event types
table(full_df$Events)

# Is it inside the Quảng Ngãi hotspot?
cat("Rows inside hotspot:", 
    full_df %>% filter(Latitude >= 14 & Latitude <= 16 & Longitude >= 109 & Longitude <= 111) %>% nrow(), "\n")

# Seasonal pattern
seasonal <- full_df %>%
  mutate(month_num = month(date)) %>%
  count(year, month_num) %>%
  arrange(year, month_num)

as.data.frame(seasonal)

names(full_df)
# Port visits
full_df %>%
  filter(grepl("port", Events, ignore.case = TRUE)) %>%
  distinct(Port.name, Port.territory, Latitude, Longitude)

# Geographic range
full_df %>%
  summarise(
    min_lat = min(Latitude, na.rm = TRUE),
    max_lat = max(Latitude, na.rm = TRUE),
    min_lon = min(Longitude, na.rm = TRUE),
    max_lon = max(Longitude, na.rm = TRUE)
  )

# Basic identity
full_df %>% distinct(MMSI, Vessel.name, Flag, Type, Length..m., Width..m., IMO)

# Event types
table(full_df$Events)

# Geographic range
full_df %>%
  summarise(
    min_lat = min(Latitude, na.rm = TRUE),
    max_lat = max(Latitude, na.rm = TRUE),
    min_lon = min(Longitude, na.rm = TRUE),
    max_lon = max(Longitude, na.rm = TRUE)
  )

# Port visits - using Other.Details instead
full_df %>%
  filter(grepl("port", Events, ignore.case = TRUE)) %>%
  distinct(Other.Details, Latitude, Longitude) %>%
  as.data.frame()

# Hotspot presence
cat("Rows inside Quảng Ngãi hotspot:", 
    nrow(full_df %>% filter(Latitude >= 14 & Latitude <= 16 & 
                              Longitude >= 109 & Longitude <= 111)), "\n")

# Seasonal pattern
seasonal <- full_df %>%
  mutate(month_num = month(date)) %>%
  count(year, month_num) %>%
  arrange(year, month_num)
as.data.frame(seasonal)

# Co-location check
militia_rounded <- full_df %>%
  mutate(
    round_lat = round(Latitude, 3),
    round_lon = round(Longitude, 3),
    round_time = floor_date(date, "5 minutes")
  )

co_located <- militia_rounded %>%
  select(round_lat, round_lon, round_time) %>%
  inner_join(
    df_rounded %>% select(MMSI, Vessel.name, round_lat, round_lon, round_time),
    by = c("round_lat", "round_lon", "round_time")
  )

co_located <- militia_rounded %>%
  select(round_lat, round_lon, round_time) %>%
  inner_join(
    df_rounded %>% select(MMSI, Vessel.name, round_lat, round_lon, round_time),
    by = c("round_lat", "round_lon", "round_time"),
    relationship = "many-to-many"
  )

cat("Unique fishing vessels it co-locates with:", n_distinct(co_located$MMSI), "\n")
co_located %>% 
  count(MMSI, Vessel.name, sort = TRUE) %>% 
  head(20) %>% 
  as.data.frame()
cat("Unique fishing vessels it co-locates with:", n_distinct(co_located$MMSI), "\n")
co_located %>% count(MMSI, Vessel.name, sort = TRUE) %>% head(20) %>% as.data.frame()
