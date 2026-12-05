# 04_build_model_data.R
# Joins the target and predictors into one monthly dataset.

library(readr)
library(dplyr)

hydro <- read_csv("data/clean/hydro.csv", show_col_types = FALSE) |>
  select(month, gwh)
snow  <- read_csv("data/clean/snowpack.csv", show_col_types = FALSE) |>
  select(month, swe_index)
nino  <- read_csv("data/clean/nino.csv", show_col_types = FALSE) |>
  select(month, nino34, nino34_3m)
gas   <- read_csv("data/clean/gas.csv", show_col_types = FALSE)

model_data <- snow |>
  full_join(hydro, by = "month") |>
  full_join(nino, by = "month") |>
  full_join(gas, by = "month") |>
  filter(month >= as.Date("2000-01-01")) |>
  arrange(month)

write_csv(model_data, "data/clean/model_data.csv")

tail(model_data, 6)