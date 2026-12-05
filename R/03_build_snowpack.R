# 03_build_snowpack.R
# Builds a Columbia Basin snowpack index from individual SNOTEL stations.

library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)

# Helper: read an NRCS file, skipping the note lines that start with "#"
read_nrcs <- function(path) {
  lines <- read_lines(path)
  header_row <- which(!startsWith(lines, "#"))[1]
  read_csv(path, skip = header_row - 1, col_types = cols(.default = "c"))
}

# ---- 1. Station list: apply the selection rules ----
stations <- read_nrcs("data/raw/nrcs_snotel_stations.csv") |>
  transmute(
    station_id = as.integer(`Station Id`),
    name = `Station Name`,
    state = `State Code`,
    huc4 = as.integer(`HUC4 (4-digit)`),
    huc4_name = `HUC4 Name`,
    start_date = as.Date(`Start Date`)
  )

basin_stations <- stations |>
  filter(
    huc4 >= 1701, huc4 <= 1709,             # Rule 1: drains to the Columbia
    start_date <= as.Date("2000-01-01")     # Rule 2: record starts by 2000
  )

# ---- 2. Snowpack data: stack the four state files ----
swe_files <- c("data/raw/nrcs_swe_or.csv", "data/raw/nrcs_swe_wa.csv",
               "data/raw/nrcs_swe_id.csv", "data/raw/nrcs_swe_mt.csv")

swe <- lapply(swe_files, function(f) {
  read_nrcs(f) |>
    pivot_longer(-Date, names_to = "column", values_to = "swe")
}) |>
  bind_rows() |>
  mutate(
    month = my(Date),
    station_id = as.integer(str_match(column, "\\((\\d+)\\) Snow")[, 2]),
    swe = as.numeric(swe)
  ) |>
  select(month, station_id, swe) |>
  filter(station_id %in% basin_stations$station_id)

# ---- 3. Rule 3: keep stations with nearly complete records ----
coverage <- swe |>
  group_by(station_id) |>
  summarise(share_reported = mean(!is.na(swe)), .groups = "drop")

good_ids <- coverage |>
  filter(share_reported >= 0.95) |>
  pull(station_id)

# ---- 4. Basin index: average SWE across the selected stations ----
snow <- swe |>
  filter(station_id %in% good_ids) |>
  group_by(month) |>
  summarise(
    swe_index = mean(swe, na.rm = TRUE),
    n_stations = sum(!is.na(swe)),
    .groups = "drop"
  ) |>
  arrange(month)

write_csv(snow, "data/clean/snowpack.csv")

# ---- Checks ----
nrow(basin_stations)                               # stations passing rules 1 and 2
length(good_ids)                                   # stations also passing rule 3
basin_stations |>
  filter(station_id %in% good_ids) |>
  count(state)                                     # spread across states
range(snow$month)
summary(snow$n_stations)
tail(snow, 13)