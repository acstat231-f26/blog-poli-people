library(tidyverse)

trade_pairs <- read_rds(
  "data/BACI_HS07_OECD_DEMO_2010_to_2024.rds"
) |>
  filter(exporter != importer) |>
  mutate(
    country_a = pmin(exporter, importer),
    country_b = pmax(exporter, importer)
  ) |>
  group_by(year, country_a, country_b) |>
  summarise(
    trade_billions = sum(`value_(thousand_USD)`) / 1000000,
    .groups = "drop"
  )

write_rds(trade_pairs, "data/trade_pairs.rds")