# 08_forecast_tests.R
# Diebold-Mariano tests and prediction interval coverage by season.

library(readr)
library(dplyr)
library(tidyr)
library(fpp3)

cv_fc <- readRDS("output/cv_forecasts.rds")

actuals <- read_csv("data/clean/model_data.csv", show_col_types = FALSE) |>
  filter(!is.na(gwh)) |>
  transmute(month = yearmonth(month), actual = gwh)

# ---- 1. Forecast errors ----
errors <- cv_fc |>
  as_tibble() |>
  select(.id, .model, h, month, .mean) |>
  left_join(actuals, by = "month") |>
  mutate(e = actual - .mean)

# ---- 2. Diebold-Mariano test ----
# Negative DM statistic = model1 has smaller squared errors
dm_test <- function(model1, model2, horizon) {
  d <- errors |>
    filter(h == horizon, .model %in% c(model1, model2)) |>
    select(.id, .model, e) |>
    pivot_wider(names_from = .model, values_from = e)
  t <- forecast::dm.test(d[[model1]], d[[model2]],
                         h = horizon, power = 2)
  tibble(h = horizon, model1 = model1, model2 = model2,
         DM = round(unname(t$statistic), 2), p_value = round(t$p.value, 3))
}

dm_results <- bind_rows(
  dm_test("dynreg", "arima", 1),
  dm_test("dynreg", "arima", 3),
  dm_test("dynreg", "arima", 6),
  dm_test("dynreg", "snaive", 1),
  dm_test("dynreg", "snaive", 3),
  dm_test("dynreg", "snaive", 6)
)
dm_results
write_csv(dm_results, "output/dm_tests.csv")

# ---- 3. Are the 80% intervals right in each season? ----
coverage <- cv_fc |>
  mutate(pi80 = hilo(gwh, 80)) |>
  as_tibble() |>
  mutate(lower = pi80$lower, upper = pi80$upper) |>
  select(.model, h, month, lower, upper) |>
  left_join(actuals, by = "month") |>
  mutate(
    season = if_else(month(month) %in% 3:7, "Mar-Jul (snowmelt)", "Aug-Feb"),
    inside = actual >= lower & actual <= upper
  ) |>
  group_by(.model, season) |>
  summarise(
    coverage  = round(mean(inside), 2),
    avg_width = round(mean(upper - lower)),
    .groups = "drop"
  ) |>
  arrange(season, .model)
coverage
write_csv(coverage, "output/interval_coverage.csv")