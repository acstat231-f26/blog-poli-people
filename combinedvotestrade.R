library(tidyverse)
library(countrycode)

# 1. Sum products and both trade directions for each pair-year.
# pmin/pmax give A→B and B→A the same pair identifiers.
# Values are in thousands of USD; divide by 1,000,000 for billions.
trade <- read_rds(
  "data/BACI_HS07_OECD_DEMO_2010_to_2024.rds"
) |>
  filter(
    year >= 2010,
    year <= 2024,
    exporter != importer
  ) |>
  mutate(
    country_a = pmin(exporter, importer),
    country_b = pmax(exporter, importer)
  ) |>
  group_by(year, country_a, country_b) |>
  summarise(
    trade_billions = sum(`value_(thousand_USD)`) / 1000000,
    .groups = "drop"
  )

# 2. Match numeric trade codes to three-letter voting codes.
# These three BACI codes differ from standard ISO numeric codes.
baci_codes <- c(
  "251" = "FRA",
  "579" = "NOR",
  "699" = "IND",
  "842" = "USA"
)

trade <- trade |>
  mutate(
    country_a = countrycode(
      country_a, "iso3n", "iso3c", custom_match = baci_codes
    ),
    country_b = countrycode(
      country_b, "iso3n", "iso3c", custom_match = baci_codes
    )
  )

# Stop if any country code failed to convert.
stopifnot(!anyNA(trade$country_a), !anyNA(trade$country_b))

# Alphabetical order must match the voting pairs below.
# Temporary columns avoid overwriting either original code too soon.
trade <- trade |>
  mutate(
    first_country = pmin(country_a, country_b),
    second_country = pmax(country_a, country_b)
  ) |>
  select(
    year,
    country_a = first_country,
    country_b = second_country,
    trade_billions
  )

# 3. Keep actual votes: yes, no, and abstention; exclude absences.
# Extract year, keep needed columns, and remove identical records.
votes <- read_csv("data/economic_votes.csv") |>
  mutate(year = as.integer(format(as.Date(date), "%Y"))) |>
  filter(
    year >= 2010,
    year <= 2024,
    vote %in% c("Y", "N", "A")
  ) |>
  select(resolution, year, country, vote) |>
  distinct()

# Each country should have only one vote per resolution-year.
stopifnot(
  nrow(votes) ==
    nrow(distinct(votes, resolution, year, country))
)

# 4. Process one year at a time to keep temporary joins smaller.
trade_agreement <- tibble()

for (selected_year in sort(unique(trade$year))) {
  
  trade_year <- trade |>
    filter(year == selected_year)
  
  votes_year <- votes |>
    filter(
      year == selected_year,
      country %in% c(trade_year$country_a, trade_year$country_b)
    )
  
  # Two copies allow comparisons between countries on each resolution.
  votes_a <- votes_year |>
    select(resolution, country_a = country, vote_a = vote)
  
  votes_b <- votes_year |>
    select(resolution, country_b = country, vote_b = vote)
  
  alignment <- votes_a |>
    inner_join(
      votes_b,
      by = "resolution",
      relationship = "many-to-many"
    ) |>
    # Keep each pair once; exclude reverse pairs and self-comparisons.
    filter(country_a < country_b) |>
    group_by(country_a, country_b) |>
    summarise(
      # TRUE = 1 and FALSE = 0, so the mean is the fraction matching.
      # Matching abstentions count; absent votes were removed earlier.
      agreement = mean(vote_a == vote_b),
      shared_votes = n(),
      .groups = "drop"
    ) |>
    mutate(year = selected_year)
  
  # Keep pair-years with both trade and shared voting records.
  combined_year <- trade_year |>
    inner_join(
      alignment,
      by = c("year", "country_a", "country_b")
    )
  
  # Stack this year's results beneath the previous years.
  trade_agreement <- bind_rows(trade_agreement, combined_year)
}

# 5. Save one row per matched country pair per year.
# Keep shared_votes so Shiny can apply or change the minimum of 5.
trade_agreement <- trade_agreement |>
  arrange(year, country_a, country_b)

write_rds(trade_agreement, "data/trade_agreement.rds")
