# 05_explore.R
# Exploratory figures for the report.

library(readr)
library(dplyr)
library(fpp3)

model_data <- read_csv("data/clean/model_data.csv", show_col_types = FALSE)

hydro_ts <- model_data |>
  filter(!is.na(gwh)) |>
  mutate(month = yearmonth(month)) |>
  select(month, gwh) |>
  as_tsibble(index = month)

# 1. Time plot
p_time <- hydro_ts |>
  autoplot(gwh) +
  labs(x = NULL, y = "GWh", title = "Monthly hydro generation, OR + WA")
p_time
ggsave("output/fig_time.png", p_time, width = 7, height = 3)

# 2. Seasonal plot: one line per year
p_season <- hydro_ts |>
  gg_season(gwh) +
  labs(x = NULL, y = "GWh", title = "Seasonal plot")
p_season
ggsave("output/fig_season.png", p_season, width = 7, height = 4)

# 3. Subseries plot: one panel per calendar month
p_sub <- hydro_ts |>
  gg_subseries(gwh) +
  labs(x = NULL, y = "GWh", title = "Seasonal subseries plot")
p_sub
ggsave("output/fig_subseries.png", p_sub, width = 8, height = 3.5)

# 4. STL decomposition: trend + seasonal + remainder
stl_fit <- hydro_ts |>
  model(STL(gwh ~ trend(window = 21) + season(window = "periodic"), robust = TRUE))
p_stl <- components(stl_fit) |> autoplot()
p_stl
ggsave("output/fig_stl.png", p_stl, width = 7, height = 6)

# How strong are the trend and seasonality? (0 = none, 1 = very strong)
hydro_ts |> features(gwh, feat_stl)

# 5. ACF
p_acf <- hydro_ts |>
  ACF(gwh, lag_max = 36) |>
  autoplot() +
  labs(title = "Autocorrelation of monthly hydro generation")
p_acf
ggsave("output/fig_acf.png", p_acf, width = 7, height = 3)

# Is a Box-Cox transformation needed? (lambda near 1 = no transformation)
hydro_ts |> features(gwh, guerrero)

# Does the spread grow with the level? Compare by calendar month.
hydro_ts |>
  as_tibble() |>
  group_by(cal_month = month(month, label = TRUE)) |>
  summarise(
    mean_gwh = mean(gwh),
    sd_gwh   = sd(gwh),
    sd_log   = sd(log(gwh))
  ) |>
  arrange(desc(mean_gwh))
# ---- Extra outputs for the report ----
snow <- read_csv("data/clean/snowpack.csv", show_col_types = FALSE)

apr_snow <- snow |>
  filter(month(month) == 4) |>
  transmute(year = year(month), apr1_swe = swe_index)

summer_hydro <- model_data |>
  filter(!is.na(gwh), month(month) %in% 5:7) |>
  group_by(year = year(month)) |>
  summarise(mjj_gwh = sum(gwh), .groups = "drop")

check <- inner_join(apr_snow, summer_hydro, by = "year")
write_csv(tibble(cor = cor(check$apr1_swe, check$mjj_gwh)),
          "output/snow_hydro_cor.csv")

p_scatter <- ggplot(check, aes(apr1_swe, mjj_gwh, label = year)) +
  geom_point() +
  geom_text(vjust = -0.6, size = 3) +
  labs(x = "April 1 snowpack index (inches)", y = "May-July hydro (GWh)")
ggsave("output/fig_snow_scatter.png", p_scatter, width = 6, height = 3.5)

spread <- hydro_ts |>
  as_tibble() |>
  group_by(cal_month = month(month, label = TRUE)) |>
  summarise(mean_gwh = mean(gwh), sd_gwh = sd(gwh), sd_log = sd(log(gwh)))
write_csv(spread, "output/spread_by_month.csv")

hydro_ts |> features(gwh, feat_stl) |> write_csv("output/stl_features.csv")
hydro_ts |> features(gwh, guerrero) |> write_csv("output/guerrero.csv")