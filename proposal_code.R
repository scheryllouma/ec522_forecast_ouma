library(readr)
library(dplyr)

read_lines("data/raw/eia_hydro_or_wa.csv", n_max = 6)
eia <- read_csv("data/raw/eia_hydro_or_wa.csv", skip = 4)

glimpse(eia)

library(lubridate)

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
head(hydro)
tail(hydro)

range(hydro$month)
sum(is.na(hydro$gwh))
length(seq(min(hydro$month), max(hydro$month), by = "month")) - nrow(hydro)
library(ggplot2)

ggplot(hydro, aes(x = month, y = gwh)) +
  geom_line(linewidth = 0.4, color = "#1F5F8B") +
  scale_y_continuous(labels = scales::comma) +
  labs(x = NULL, y = "GWh") +
  theme_minimal(base_size = 10)
hydro |>
  group_by(month_name = month(month, label = TRUE)) |>
  summarise(avg_gwh = mean(gwh))