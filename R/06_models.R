# 06_models.R
# Fits four forecasting models to log hydro generation.

library(readr)
library(dplyr)
library(fpp3)

md <- read_csv("data/clean/model_data.csv", show_col_types = FALSE) |>
  mutate(month = yearmonth(month)) |>
  as_tsibble(index = month) |>
  mutate(
    swe_l3  = lag(swe_index, 3),          # snowpack from 3 months before
    nino_l4 = lag(nino34_3m, 4),          # El Nino from 4 months before
    lgas_l4 = lag(log(gas_price), 4)      # log gas price from 4 months before
  )

train <- md |>
  filter(!is.na(gwh), month >= yearmonth("2001 Jan"))

fit <- train |>
  model(
    snaive = SNAIVE(log(gwh)),
    ets    = ETS(log(gwh)),
    arima  = ARIMA(log(gwh)),
    dynreg = ARIMA(log(gwh) ~ swe_l3 + nino_l4 + lgas_l4 +
                     pdq(4, 0, 1) + PDQ(0, 1, 1))
  )
    

# What did each automatic model choose?
fit

# Details of the two ARIMA models
fit |> select(arima) |> report()
fit |> select(dynreg) |> report()

# Residual checks: are the leftovers close to random noise?
fit |> select(dynreg) |> gg_tsresiduals()

augment(fit) |>
  features(.innov, ljung_box, lag = 24)