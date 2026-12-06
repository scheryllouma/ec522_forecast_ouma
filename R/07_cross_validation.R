# 07_cross_validation.R
# Time-series cross-validation: expanding window, forecasts 1-6 months ahead.

library(readr)
library(dplyr)
library(fpp3)

# ---- Same data setup as 06_models.R ----
md <- read_csv("data/clean/model_data.csv", show_col_types = FALSE) |>
  mutate(month = yearmonth(month)) |>
  as_tsibble(index = month) |>
  mutate(
    swe_l3  = lag(swe_index, 3),
    nino_l4 = lag(nino34_3m, 4),
    lgas_l4 = lag(log(gas_price), 4)
  )

train <- md |>
  filter(!is.na(gwh), month >= yearmonth("2001 Jan"))

# ---- 1. Build the forecast dates ----
# Drop the last 6 months so every 6-step forecast can be checked against actuals
cv_data <- train |>
  filter(month <= max(month) - 6) |>
  stretch_tsibble(.init = 120, .step = 1)

n_distinct(cv_data$.id)    # number of forecast dates

# ---- 2. Refit the four models at every forecast date ----
cv_fit <- cv_data |>
  model(
    snaive = SNAIVE(log(gwh)),
    ets    = ETS(log(gwh)),
    arima  = ARIMA(log(gwh) ~ 0 + pdq(1, 0, 1) + PDQ(0, 1, 1)),
    dynreg = ARIMA(log(gwh) ~ 0 + swe_l3 + nino_l4 + lgas_l4 +
                     pdq(1, 0, 1) + PDQ(0, 1, 1))
  )

# ---- 3. Forecast 6 months ahead, supplying the predictor values ----
future <- new_data(cv_data, 6) |>
  left_join(as_tibble(md) |> select(month, swe_l3, nino_l4, lgas_l4),
            by = "month")

cv_fc <- cv_fit |>
  forecast(new_data = future) |>
  group_by(.id, .model) |>
  mutate(h = row_number()) |>
  ungroup() |>
  as_fable(response = "gwh", distribution = gwh)

saveRDS(cv_fc, "output/cv_forecasts.rds")
# Check: how many forecasts are missing for each model? (should all be 0)
cv_fc |>
  as_tibble() |>
  group_by(.model) |>
  summarise(missing = sum(is.na(.mean)), total = n())
# ---- 4. Accuracy by model and horizon ----
acc <- cv_fc |>
  accuracy(train, by = c("h", ".model"),
           measures = list(RMSE = RMSE, MAE = MAE, MASE = MASE,
                           Winkler = winkler_score, CRPS = CRPS))

write_csv(acc, "output/cv_accuracy.csv")

acc |>
  filter(h %in% c(1, 3, 6)) |>
  arrange(h, RMSE) |>
  print(n = 12)

# ---- 5. Plot RMSE across horizons ----
p_rmse <- acc |>
  ggplot(aes(x = h, y = RMSE, colour = .model)) +
  geom_line() +
  geom_point() +
  scale_x_continuous(breaks = 1:6) +
  labs(x = "Months ahead", y = "RMSE (GWh)", colour = "Model",
       title = "Cross-validated forecast error by horizon")
p_rmse
ggsave("output/fig_cv_rmse.png", p_rmse, width = 7, height = 3.5)