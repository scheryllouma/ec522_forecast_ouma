# 09_final_forecast.R
# Final forecast, Oct 2026 - Mar 2027, with empirical seasonal intervals.

library(readr)
library(dplyr)
library(fpp3)

# ---- Same data setup as before ----
md <- read_csv("data/clean/model_data.csv", show_col_types = FALSE) |>
  mutate(month = yearmonth(month)) |>
  as_tsibble(index = month) |>
  append_row(n = 3) |>
  mutate(
    swe_l3  = lag(swe_index, 3),
    nino_l4 = lag(nino34_3m, 4),
    lgas_l4 = lag(log(gas_price), 4)
  )

train <- md |>
  filter(!is.na(gwh), month >= yearmonth("2001 Jan"))

# ---- 1. Fit on all data and forecast 6 months ----
fit_final <- train |>
  model(
    arima  = ARIMA(log(gwh) ~ 0 + pdq(1, 0, 1) + PDQ(0, 1, 1)),
    dynreg = ARIMA(log(gwh) ~ 0 + swe_l3 + nino_l4 + lgas_l4 +
                     pdq(1, 0, 1) + PDQ(0, 1, 1))
  )

future <- new_data(train, 6) |>
  left_join(as_tibble(md) |> select(month, swe_l3, nino_l4, lgas_l4),
            by = "month")
future   # check: no NA predictor values

fc <- fit_final |> forecast(new_data = future)

# ---- 2. Empirical 80% intervals from cross-validation errors ----
cv_fc <- readRDS("output/cv_forecasts.rds")
actuals <- as_tibble(train) |> select(month, actual = gwh)

season_of <- function(m) {
  if_else(month(m) %in% 3:7, "Mar-Jul (snowmelt)", "Aug-Feb")
}

ratios <- cv_fc |>
  as_tibble() |>
  filter(.model == "dynreg") |>
  select(h, month, .mean) |>
  left_join(actuals, by = "month") |>
  mutate(season = season_of(month), ratio = actual / .mean) |>
  group_by(h, season) |>
  summarise(q10 = quantile(ratio, 0.10),
            q90 = quantile(ratio, 0.90), .groups = "drop")

# ---- 3. Final table, compared with normal for each month ----
normal <- as_tibble(train) |>
  mutate(cal_month = month(month)) |>
  group_by(cal_month) |>
  summarise(normal_gwh = mean(gwh), .groups = "drop")

final <- fc |>
  as_tibble() |>
  select(.model, month, .mean) |>
  tidyr::pivot_wider(names_from = .model, values_from = .mean) |>
  mutate(h = row_number(), season = season_of(month),
         cal_month = month(month)) |>
  left_join(ratios, by = c("h", "season")) |>
  left_join(normal, by = "cal_month") |>
  transmute(
    month,
    forecast_gwh = round(dynreg),
    lower80 = round(dynreg * q10),
    upper80 = round(dynreg * q90),
    arima_gwh = round(arima),
    normal_gwh = round(normal_gwh),
    pct_vs_normal = round(100 * (dynreg / normal_gwh - 1), 1)
  )

final
write_csv(final, "output/final_forecast.csv")

# ---- 4. Plot: recent history plus forecast ----
p_final <- ggplot() +
  geom_line(data = as_tibble(train) |> filter(month >= yearmonth("2022 Jan")),
            aes(x = month, y = gwh)) +
  geom_ribbon(data = final,
              aes(x = month, ymin = lower80, ymax = upper80),
              fill = "steelblue", alpha = 0.25) +
  geom_line(data = final, aes(x = month, y = forecast_gwh),
            colour = "steelblue", linewidth = 1) +
  geom_line(data = final, aes(x = month, y = arima_gwh),
            colour = "grey40", linetype = "dashed") +
  geom_line(data = final, aes(x = month, y = normal_gwh),
            colour = "darkorange", linetype = "dotted") +
  labs(x = NULL, y = "GWh",
       title = "Hydro generation forecast, Oct 2026 - Mar 2027",
       subtitle = "Blue: regression forecast with empirical 80% interval; grey dashed: ARIMA; orange dotted: 2001-2026 average")
p_final
ggsave("output/fig_final_forecast.png", p_final, width = 8, height = 4)