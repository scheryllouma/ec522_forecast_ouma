# 02_clean_predictors.R
# Reads each raw predictor download and saves a clean monthly series.

library(readr)
library(dplyr)
library(lubridate)

# ---- Natural gas price (Henry Hub, $ per million BTU) ----
gas <- read_csv("data/raw/fred_mhhngsp.csv", show_col_types = FALSE)
names(gas) <- c("month", "gas_price")

gas <- gas |>
  mutate(month = floor_date(as.Date(month), "month")) |>
  filter(month >= as.Date("2000-01-01")) |>
  arrange(month)

stopifnot(sum(is.na(gas$gas_price)) == 0)

write_csv(gas, "data/clean/gas.csv")
range(gas$month)

# ---- El Nino index (Nino 3.4 sea temperature anomaly, degrees C) ----
nino <- read_table("data/raw/cpc_nino34.txt", show_col_types = FALSE)

nino <- nino |>
  transmute(
    month = make_date(YR, MON, 1),
    nino34 = ANOM
  ) |>
  arrange(month) |>
  mutate(
    # 3-month average of this month and the two before it
    nino34_3m = (nino34 + lag(nino34, 1) + lag(nino34, 2)) / 3
  ) |>
  filter(month >= as.Date("2000-01-01"))

stopifnot(sum(is.na(nino$nino34)) == 0)

write_csv(nino, "data/clean/nino.csv")
range(nino$month)
tail(nino)