# 01_clean_target.R
# Reads the raw EIA download and saves a clean monthly target series.

library(readr)
library(dplyr)
library(lubridate)

eia <- read_csv("data/raw/eia_hydro_or_wa.csv", skip = 4, show_col_types = FALSE)

hydro <- eia |>
  rename(
    oregon = `Oregon thousand megawatthours`,
    washington = `Washington thousand megawatthours`
  ) |>
  mutate(
    month = my(Month),
    gwh = oregon + washington
  ) |>
  select(month, oregon, washington, gwh) |>
  arrange(month)

# Checks: stop with an error if anything is wrong
stopifnot(sum(is.na(hydro$gwh)) == 0)
stopifnot(nrow(hydro) == length(seq(min(hydro$month), max(hydro$month), by = "month")))

write_csv(hydro, "data/clean/hydro.csv")

range(hydro$month)
nrow(hydro)