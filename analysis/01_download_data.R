# Download SF open data (Socrata SODA API) into data/raw/.
# Run from the project root. Files that already exist are skipped.

library(tidyverse)
library(lubridate)

options(timeout = 1200)  # allow slow server-side queries (seconds)

host <- "https://data.sf.gov/resource/"
dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)

# Build a CSV url for a dataset and a SoQL query
make_url <- function(dataset_id, query) {
  paste0(host, dataset_id, ".csv?$query=", URLencode(query, reserved = TRUE))
}

# ---- 1. Incidents: car break-ins (Larceny - From Vehicle) -------------------
incidents_file <- "data/raw/incidents.csv"
if (!file.exists(incidents_file)) {
  q <- "
    SELECT incident_datetime, incident_number, incident_id,
           report_type_description, incident_description,
           analysis_neighborhood, latitude, longitude
    WHERE incident_subcategory = 'Larceny - From Vehicle'
    LIMIT 500000"
  download.file(make_url("wg3w-h783", q), incidents_file, mode = "wb")
}
incidents_raw <- read_csv(incidents_file, show_col_types = FALSE)
cat("incidents rows:", nrow(incidents_raw), "\n")
stopifnot(nrow(incidents_raw) < 500000)  # did not hit the limit

# ---- 2. Meters: one row per post_id ----------------------------------------
meters_file <- "data/raw/meters.csv"
if (!file.exists(meters_file)) {
  q <- "
    SELECT post_id, analysis_neighborhood, latitude, longitude,
           on_offstreet_type, active_meter_flag
    LIMIT 100000"
  download.file(make_url("8vzz-qzz9", q), meters_file, mode = "wb")
}
meters_raw <- read_csv(meters_file, show_col_types = FALSE)
cat("meters rows:", nrow(meters_raw), "\n")
stopifnot(nrow(meters_raw) < 100000)

# ---- 3. Meter sessions: new sessions per post_id per month -------------------
# The transaction table is huge, so we count sessions on the server.
# meter_event_type 'NS' = new session ('AT' = added time on an existing session).
# A one-year request ran for over 10 minutes without finishing, so we ask for
# one month at a time (about 15 seconds each).
sessions_file <- "data/raw/meter_sessions_monthly.csv"
if (!file.exists(sessions_file)) {

  get_month <- function(start_date) {
    end_date <- start_date %m+% months(1)
    q <- paste0("
      SELECT post_id, date_trunc_ym(session_start_dt) AS month,
             count(*) AS sessions
      WHERE meter_event_type = 'NS'
        AND session_start_dt >= '", format(start_date), "T00:00:00'
        AND session_start_dt < '", format(end_date), "T00:00:00'
      GROUP BY post_id, date_trunc_ym(session_start_dt)
      LIMIT 2000000")
    # try up to 3 times in case the server is slow
    for (attempt in 1:3) {
      out <- tryCatch(read_csv(make_url("imvp-dq3v", q), show_col_types = FALSE),
                      error = function(e) NULL)
      if (!is.null(out)) break
    }
    stopifnot(!is.null(out))
    stopifnot(nrow(out) < 2000000)  # did not hit the limit
    cat(format(start_date), nrow(out), "rows\n")
    out
  }

  # 2018-01 through 2026-11 (complete months only)
  month_starts <- seq(ymd("2018-01-01"), ymd("2026-11-01"), by = "month")
  sessions_all <- map(month_starts, get_month) |> list_rbind()

  sessions_all |>
    mutate(month = as.Date(month)) |>
    write_csv(sessions_file)
}
sessions_raw <- read_csv(sessions_file, show_col_types = FALSE)
cat("session rows:", nrow(sessions_raw), "\n")

# ---- 4. On-street parking census: spaces per street segment ------------------
# One row per street segment; shape arrives as WKT text in the CSV.
census_file <- "data/raw/parking_census.csv"
if (!file.exists(census_file)) {
  q <- "
    SELECT cnn, st_name, st_type, district, collectn, prkg_sply, year, shape
    LIMIT 50000"
  download.file(make_url("9ivs-nf5y", q), census_file, mode = "wb")
}
census_raw <- read_csv(census_file, show_col_types = FALSE)
cat("parking census rows:", nrow(census_raw), "\n")
stopifnot(nrow(census_raw) < 50000)
