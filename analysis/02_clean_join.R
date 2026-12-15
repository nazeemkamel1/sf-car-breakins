# Clean the downloaded data and build two monthly panels:
#   data/neighborhood_month.csv  (area = SFPD analysis neighborhood)
#   data/zone_month.csv          (area = tourist-attraction zone)
# Run from the project root, after 01_download_data.R.

library(tidyverse)
library(lubridate)

zone_radius_m <- 400   # a point is in a zone if within this many meters
near_meter_m  <- 150   # a break-in is "near a meter" if within this many meters
first_month   <- ymd("2018-01-01")
last_month    <- ymd("2026-11-01")

# ---- Read raw files ----------------------------------------------------------
incidents_raw <- read_csv("data/raw/incidents.csv", show_col_types = FALSE)
meters        <- read_csv("data/raw/meters.csv", show_col_types = FALSE)
sessions_raw  <- read_csv("data/raw/meter_sessions_monthly.csv", show_col_types = FALSE)
attractions   <- read_csv("data/attractions.csv", show_col_types = FALSE)

cat("\nRows read: incidents", nrow(incidents_raw),
    "| meters", nrow(meters), "| session rows", nrow(sessions_raw), "\n")

# ---- 1. Clean incidents ------------------------------------------------------
# Supplement reports repeat an incident, so keep the earliest row per incident_number
incidents_dedup <- incidents_raw |>
  arrange(incident_datetime) |>
  distinct(incident_number, .keep_all = TRUE) |>
  mutate(
    month = floor_date(as_date(incident_datetime), "month"),
    year  = year(month)
  )
cat("Incidents after dedupe:", nrow(incidents_dedup), "\n")

# Restrict to the study window
incidents_window <- incidents_dedup |>
  filter(month >= first_month, month <= last_month)
cat("Incidents inside window:", nrow(incidents_window), "\n")

# Drop incidents with no neighborhood or no coordinates (report by year)
incidents_window <- incidents_window |>
  mutate(missing_location = is.na(analysis_neighborhood) |
                            is.na(latitude) | is.na(longitude))
cat("\nIncidents dropped for missing location, by year:\n")
incidents_window |>
  group_by(year) |>
  summarise(n = n(), dropped = sum(missing_location),
            share_dropped = round(dropped / n, 3)) |>
  print()

incidents <- incidents_window |>
  filter(!missing_location)
cat("Incidents kept:", nrow(incidents), "\n")

# ---- Clean sessions ----------------------------------------------------------
sessions <- sessions_raw |>
  mutate(month = floor_date(as_date(month), "month")) |>
  filter(month >= first_month, month <= last_month)
cat("\nSession rows inside window:", nrow(sessions), "\n")

# Keep one row per post_id in the meter inventory
meters <- meters |>
  distinct(post_id, .keep_all = TRUE)

# Match rate of sessions to the meter inventory, by year
cat("\nShare of sessions matching the meter inventory, by year:\n")
sessions |>
  mutate(year = year(month),
         in_meters = post_id %in% meters$post_id,
         in_meters_with_hood = post_id %in%
           meters$post_id[!is.na(meters$analysis_neighborhood)]) |>
  group_by(year) |>
  summarise(total_sessions = sum(sessions),
            match_rate = round(sum(sessions[in_meters]) / sum(sessions), 4),
            match_rate_with_neighborhood =
              round(sum(sessions[in_meters_with_hood]) / sum(sessions), 4)) |>
  print()

# ---- 2. Neighborhood panel ---------------------------------------------------
hood_sessions <- sessions |>
  inner_join(meters |> select(post_id, analysis_neighborhood), by = "post_id") |>
  filter(!is.na(analysis_neighborhood)) |>
  group_by(analysis_neighborhood, month) |>
  summarise(sessions = sum(sessions),
            n_meters_active = n_distinct(post_id),
            .groups = "drop")

hood_breakins <- incidents |>
  count(analysis_neighborhood, month, name = "breakins")

neighborhood_month <- hood_sessions |>
  left_join(hood_breakins, by = c("analysis_neighborhood", "month")) |>
  mutate(
    breakins = replace_na(breakins, 0L),   # sessions but no reports = real zero
    year = year(month),
    month_of_year = month(month)
  ) |>
  select(neighborhood = analysis_neighborhood, month, year, month_of_year,
         breakins, sessions, n_meters_active) |>
  arrange(neighborhood, month)

write_csv(neighborhood_month, "data/neighborhood_month.csv")
cat("\nNeighborhood panel:", nrow(neighborhood_month), "rows,",
    n_distinct(neighborhood_month$neighborhood), "neighborhoods\n")

# Break-ins in neighborhood-months with no sessions at all (not in the panel)
lost_hood <- hood_breakins |>
  anti_join(hood_sessions, by = c("analysis_neighborhood", "month"))
cat("Break-ins in neighborhood-months with no meter sessions:",
    sum(lost_hood$breakins), "of", nrow(incidents), "\n")

# ---- 3. Zone panel -----------------------------------------------------------
# Haversine distance in meters between points given in degrees
haversine_m <- function(lat1, lon1, lat2, lon2) {
  r <- 6371000
  to_rad <- pi / 180
  dlat <- (lat2 - lat1) * to_rad
  dlon <- (lon2 - lon1) * to_rad
  a <- sin(dlat / 2)^2 +
    cos(lat1 * to_rad) * cos(lat2 * to_rad) * sin(dlon / 2)^2
  2 * r * asin(sqrt(a))
}

# Nearest attraction within zone_radius_m, otherwise "Other"
assign_zone <- function(lat, lon) {
  # one column of distances per attraction
  dist <- sapply(seq_len(nrow(attractions)), function(i) {
    haversine_m(lat, lon, attractions$latitude[i], attractions$longitude[i])
  })
  dist <- matrix(dist, nrow = length(lat))
  nearest <- max.col(-dist, ties.method = "first")
  nearest_dist <- dist[cbind(seq_along(lat), nearest)]
  if_else(nearest_dist <= zone_radius_m, attractions$attraction[nearest], "Other")
}

incidents_zone <- incidents |>
  mutate(zone = assign_zone(latitude, longitude))

meters_zone <- meters |>
  filter(!is.na(latitude), !is.na(longitude)) |>
  mutate(zone = assign_zone(latitude, longitude)) |>
  select(post_id, zone)
cat("\nMeters without coordinates (left out of zone panel):",
    sum(is.na(meters$latitude) | is.na(meters$longitude)), "\n")

zone_sessions <- sessions |>
  inner_join(meters_zone, by = "post_id") |>
  group_by(zone, month) |>
  summarise(sessions = sum(sessions),
            n_meters_active = n_distinct(post_id),
            .groups = "drop")

zone_breakins <- incidents_zone |>
  count(zone, month, name = "breakins")

zone_month <- zone_sessions |>
  left_join(zone_breakins, by = c("zone", "month")) |>
  mutate(
    breakins = replace_na(breakins, 0L),
    year = year(month),
    month_of_year = month(month)
  ) |>
  select(zone, month, year, month_of_year,
         breakins, sessions, n_meters_active) |>
  arrange(zone, month)

write_csv(zone_month, "data/zone_month.csv")
cat("Zone panel:", nrow(zone_month), "rows,",
    n_distinct(zone_month$zone), "zones\n")

# ---- 4. Parking supply from the On-Street Parking Census ---------------------
census_raw <- read_csv("data/raw/parking_census.csv", show_col_types = FALSE)
cat("\nCensus rows:", nrow(census_raw), "| total spaces:",
    sum(census_raw$prkg_sply, na.rm = TRUE), "\n")
cat("prkg_sply: NAs", sum(is.na(census_raw$prkg_sply)),
    "| negative", sum(census_raw$prkg_sply < 0, na.rm = TRUE),
    "| zero", sum(census_raw$prkg_sply == 0, na.rm = TRUE),
    "| max", max(census_raw$prkg_sply, na.rm = TRUE), "\n")
print(summary(census_raw$prkg_sply))
cat("Census rows by survey year:\n")
print(count(census_raw, year))

# Segment midpoint = mean of the shape coordinates (WKT order is lon lat)
shape_midpoint <- function(wkt) {
  nums <- as.numeric(str_extract_all(wkt, "-?[0-9]+\\.?[0-9]*")[[1]])
  c(lon = mean(nums[c(TRUE, FALSE)]), lat = mean(nums[c(FALSE, TRUE)]))
}
mids <- sapply(census_raw$shape, shape_midpoint) |> t()
census <- census_raw |>
  mutate(longitude = mids[, "lon"], latitude = mids[, "lat"])
cat("Segments without a midpoint:", sum(is.na(census$latitude)), "\n")

# Reference points: distinct incident locations, most common neighborhood each
ref_points <- incidents |>
  count(latitude, longitude, analysis_neighborhood) |>
  arrange(desc(n)) |>
  distinct(latitude, longitude, .keep_all = TRUE) |>
  select(latitude, longitude, analysis_neighborhood)
cat("Incident reference points:", nrow(ref_points), "\n")

# Neighborhood = neighborhood of the nearest incident location
nearest <- map(seq_len(nrow(census)), function(i) {
  d <- haversine_m(census$latitude[i], census$longitude[i],
                   ref_points$latitude, ref_points$longitude)
  j <- which.min(d)
  tibble(neighborhood = ref_points$analysis_neighborhood[j], nearest_m = d[j])
}) |> list_rbind()
census <- bind_cols(census, nearest) |>
  mutate(zone = assign_zone(latitude, longitude))

cat("\nDistance to nearest incident location (m):\n")
print(quantile(census$nearest_m, c(0.5, 0.9, 0.99, 1)))
far <- census |> filter(nearest_m > 300)
cat("Segments over 300 m from any incident location:", nrow(far),
    "with", sum(far$prkg_sply, na.rm = TRUE), "spaces (kept)\n")

# Metered spaces = on-street meters in the inventory
cat("\nMeters by on/off-street type:\n")
print(count(meters, on_offstreet_type))
meters_on <- meters |>
  filter(on_offstreet_type == "ON") |>
  left_join(meters_zone, by = "post_id")

hood_spaces <- census |>
  group_by(neighborhood) |>
  summarise(census_spaces = sum(prkg_sply, na.rm = TRUE), .groups = "drop") |>
  left_join(meters_on |>
              filter(!is.na(analysis_neighborhood)) |>
              count(analysis_neighborhood, name = "metered_spaces"),
            by = c("neighborhood" = "analysis_neighborhood")) |>
  mutate(metered_spaces = replace_na(metered_spaces, 0L))

zone_spaces <- census |>
  group_by(zone) |>
  summarise(census_spaces = sum(prkg_sply, na.rm = TRUE), .groups = "drop") |>
  left_join(meters_on |> filter(!is.na(zone)) |> count(zone, name = "metered_spaces"),
            by = "zone") |>
  mutate(metered_spaces = replace_na(metered_spaces, 0L))

write_csv(hood_spaces, "data/neighborhood_spaces.csv")
write_csv(zone_spaces, "data/zone_spaces.csv")
cat("\nSum of census spaces over neighborhoods:", sum(hood_spaces$census_spaces),
    "| over zones:", sum(zone_spaces$census_spaces), "\n")

# Add the two constant columns to both panels
neighborhood_month <- neighborhood_month |>
  left_join(hood_spaces, by = "neighborhood")
zone_month <- zone_month |>
  left_join(zone_spaces, by = "zone")
write_csv(neighborhood_month, "data/neighborhood_month.csv")
write_csv(zone_month, "data/zone_month.csv")
cat("Panels now have", ncol(neighborhood_month), "columns\n")

# ---- 5. Break-ins near a parking meter ---------------------------------------
# Distance from each distinct incident location to the nearest meter
meters_xy <- meters |>
  filter(!is.na(latitude), !is.na(longitude))
cat("\nMeters with coordinates:", nrow(meters_xy), "\n")

locs <- incidents |>
  distinct(latitude, longitude)
cat("Distinct incident locations:", nrow(locs), "\n")

locs$meter_dist_m <- map_dbl(seq_len(nrow(locs)), function(i) {
  min(haversine_m(locs$latitude[i], locs$longitude[i],
                  meters_xy$latitude, meters_xy$longitude))
})

incidents_near <- incidents_zone |>
  left_join(locs, by = c("latitude", "longitude")) |>
  mutate(near_meter = meter_dist_m <= near_meter_m)

cat("\nDistance from incident to nearest meter (m):\n")
print(quantile(incidents_near$meter_dist_m, c(0.5, 0.75, 0.9, 1)))
cat("Share of incidents within each distance:\n")
for (d in c(50, 100, 150, 200, 300)) {
  cat("  within", d, "m:", round(mean(incidents_near$meter_dist_m <= d), 4), "\n")
}

hood_near <- incidents_near |>
  filter(near_meter) |>
  count(analysis_neighborhood, month, name = "breakins_near_meter")
zone_near <- incidents_near |>
  filter(near_meter) |>
  count(zone, month, name = "breakins_near_meter")

neighborhood_month <- neighborhood_month |>
  left_join(hood_near, by = c("neighborhood" = "analysis_neighborhood", "month")) |>
  mutate(breakins_near_meter = replace_na(breakins_near_meter, 0L)) |>
  relocate(breakins_near_meter, .after = breakins)
zone_month <- zone_month |>
  left_join(zone_near, by = c("zone", "month")) |>
  mutate(breakins_near_meter = replace_na(breakins_near_meter, 0L)) |>
  relocate(breakins_near_meter, .after = breakins)
write_csv(neighborhood_month, "data/neighborhood_month.csv")
write_csv(zone_month, "data/zone_month.csv")
cat("Near-meter break-ins: neighborhood panel",
    sum(neighborhood_month$breakins_near_meter),
    "| zone panel", sum(zone_month$breakins_near_meter), "\n")

# ---- Quick checks ------------------------------------------------------------
cat("\nTotals: neighborhood panel sessions", sum(neighborhood_month$sessions),
    "| zone panel sessions", sum(zone_month$sessions), "\n")
cat("Totals: neighborhood panel break-ins", sum(neighborhood_month$breakins),
    "| zone panel break-ins", sum(zone_month$breakins), "\n")
cat("Neighborhood-months with under 100 sessions:",
    sum(neighborhood_month$sessions < 100), "\n")
cat("Zone-months with under 100 sessions:",
    sum(zone_month$sessions < 100), "\n")
