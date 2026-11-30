# Improve digit display and NA display for kable tables
options(scipen = 1, knitr.kable.NA = "")

# Load necessary packages
library(tidyverse)
library(knitr)
library(kableExtra)
library(mapdata)
library(sf)
library(viridis)
library(countrycode)

#setwd("/Users/michaelli/Documents/GitHub/blog-poli-people/")

#--------------------------------------------------------------------------
# SECTION 0: Function Setup
#--------------------------------------------------------------------------

read_dataset <- function(filepath, value_type, column) {
  read_csv(filepath, show_col_types = FALSE) |>
    select(Economy_Label, ends_with(column)) |>
    rename_with(~ str_replace(.x, fixed(column), value_type), -Economy_Label)
}

add_iso3c <- function(df) {
  df |>
    filter(!Economy_Label %in% problem_economies) |>
    mutate(
      iso3c = countrycode(Economy_Label, "country.name", "iso3c",
                          custom_match = c("Kosovo" = "XKX"), warn = FALSE),
      .before = 1
    ) |>
    filter(!is.na(iso3c)) |>
    distinct(iso3c, .keep_all = TRUE) |>
    select(-Economy_Label)
}

check_iso3c <- function(df, exclude = problem_economies) {
  df |>
    filter(!Economy_Label %in% exclude) |>
    mutate(
      iso3c = countrycode(Economy_Label, "country.name", "iso3c",
                          custom_match = c("Kosovo" = "XKX"), warn = FALSE)
    ) |>
    select(iso3c, Economy_Label) |>
    group_by(iso3c) |>
    filter(is.na(iso3c) | n() > 1) |>
    ungroup() |>
    mutate(issue = if_else(is.na(iso3c), "NA", "duplicate")) |>
    arrange(is.na(iso3c), iso3c, Economy_Label)
}

#--------------------------------------------------------------------------
# SECTION 1: Data Reading
#--------------------------------------------------------------------------

merch_imp <- read_dataset(
  filepath   = "data/Annual_Merchandise_Imports.csv",
  value_type = "Imports",
  column     = "Millions_of_US_at_current_prices_Value"
)

merch_exp <- read_dataset(
  filepath   = "data/Annual_Merchandise_Exports.csv",
  value_type = "Exports",
  column     = "Millions_of_US_at_current_prices_Value"
)

total_pop <- read_dataset(
  filepath   = "data/Annual_Population.csv",
  value_type = "Population",
  column     = "Absolute_value_in_thousands_Value"
)

#--------------------------------------------------------------------------
# SECTION 2: GDP by Sector
#--------------------------------------------------------------------------

gdp_data <- read_csv("data/GDP_Expenditure_Sector.csv", show_col_types = FALSE) |>
  select(Economy_Label, Component_Label, ends_with("US_at_current_prices_in_millions_Value")) |>
  filter(Component_Label == "Gross domestic product (GDP)")

#--------------------------------------------------------------------------
#SECTION 3: Initial Joins + Add iso3c Codes
#--------------------------------------------------------------------------

problem_economies <- c(
  "Federal Republic of Germany", "Democratic Republic of Germany",
  "Yemen, Arab Republic", "Yemen, Democratic",
  "Ethiopia (...1991)", "Indonesia (...2002)", "Sudan (...2011)",
  "Panama, excluding Canal Zone",
  "Serbia and Montenegro", "Netherlands Antilles",
  "Czechoslovakia", "Union of Soviet Socialist Republics",
  "Yugoslavia, Soc. Fed. Rep. of", "Pacific Islands, Trust Territory",
  "Developing economies excluding China",
  "LDCs: Islands and Haiti"
)

exp_check <- check_iso3c(merch_exp, exclude = NA)
imp_check <- check_iso3c(merch_imp, exclude = NA)
pop_check <- check_iso3c(total_pop, exclude = NA)
gdp_check <- check_iso3c(gdp_data, exclude = NA)

trade_pop_iso <- add_iso3c(merch_imp) |>
  full_join(add_iso3c(merch_exp), by = "iso3c") |>
  full_join(add_iso3c(total_pop), by = "iso3c") |>
  select(iso3c, everything())

#--------------------------------------------------------------------------
#SECTION 6: OECD Dataset
#--------------------------------------------------------------------------

OECD_country_years <- read_csv("data/OECD.TAD.ADM,DSD_QDD_TAD_EXP_RESTRIC@DF_QDD_TAD_EXP_RESTRIC,3.0,filtered,2026-10-27 21-23-49.csv", show_col_types = FALSE) |>
  pivot_wider(
    id_cols = c(REF_AREA, `Reference area`, COMMODITY, Commodity, POLICY_TYPE, `Policy type`, POLICY_VARIATION, `Policy changes`, TIME_PERIOD),
    names_from = POLICY_DESCRIPTION,
    values_from = OBS_VALUE
  ) |>
  distinct(REF_AREA, `Reference area`, COMMODITY, Commodity, POLICY_TYPE, `Policy type`, TIME_PERIOD) |>
  mutate(Restriction_TF = POLICY_TYPE != "NO_RESTRICTION") |>
  group_by(REF_AREA, `Reference area`, TIME_PERIOD) |>
  summarize(`Number of Unique Policies on Unique Resource` = sum(Restriction_TF), .groups = "drop")

#--------------------------------------------------------------------------
#SECTION 7: Democratic Index Dataset
#--------------------------------------------------------------------------

democracy_raw <- read_csv("data/EIU_DI_WIDEF.csv")
democracy_countries <- democracy_raw |>
  filter(
    str_detect(REF_AREA, "^[A-Z]{3}$"),
    REF_AREA != "WLD"
  ) |>
  select(
    country_code = REF_AREA,
    country_name = REF_AREA_LABEL,
    matches("^[0-9]{4}$")
  )

glimpse(democracy_countries)

# Clean democracy index and save to CSV in one pipeline
democracy_tidy <- read_csv("data/EIU_DI_WIDEF.csv", show_col_types = FALSE) |>
  filter(str_detect(REF_AREA, "^[A-Z]{3}$"), REF_AREA != "WLD") |>
  select(country_code = REF_AREA, country_name = REF_AREA_LABEL, matches("^[0-9]{4}$")) #|>
#pivot_longer(cols = matches("^[0-9]{4}$"), names_to = "year", values_to = "democracy_index") |>
# mutate(year = as.integer(year)) |>
# arrange(country_name, year)

dir.create("data", showWarnings = FALSE)
#write_csv(democracy_tidy, "data/democracy_index_tidy.csv")

#--------------------------------------------------------------------------
# SECTION 8: Final Joining
#--------------------------------------------------------------------------

dem_year <- 2024

# Name -> ISO3 overrides for islands/territories missing from countrycode
custom_map <- c(
  "Trinidad"           = "TTO", "Tobago"          = "TTO",
  "Antigua"            = "ATG", "Barbuda"         = "ATG",
  "Saint Kitts"        = "KNA", "Nevis"           = "KNA",
  "Grenadines"         = "VCT",
  "Kosovo"             = "XKX",
  "Micronesia"         = "FSM",
  "Canary Islands"     = "ESP",
  "Madeira Islands"    = "PRT", "Azores"          = "PRT",
  "Bonaire"            = "BES", "Saba"            = "BES", "Sint Eustatius" = "BES",
  "Saint Martin"       = "MAF",
  "Ascension Island"   = "SHN",
  "Chagos Archipelago" = "IOT",
  "Heard Island"       = "HMD"
)

# 1. Build map and assign iso3c codes
world_map_clean <- maps::map("world", plot = FALSE, fill = TRUE) |>
  st_as_sf() |>
  mutate(
    clean_name = str_remove(ID, ":.*"),
    iso3c = countrycode(clean_name, "country.name", "iso3c",
                        custom_match = custom_map, warn = FALSE)
  ) |>
  select(iso3c, clean_name, geom)

map_check <- world_map_clean |>
  st_drop_geometry() |>
  group_by(iso3c) |>
  filter(is.na(iso3c) | n() > 1) |>
  ungroup() |>
  mutate(issue = if_else(is.na(iso3c), "NA", "duplicate")) |>
  arrange(is.na(iso3c), iso3c, clean_name)

map_check

world_map <- world_map_clean |>
  filter(!is.na(iso3c), iso3c != "ATA") |>
  group_by(iso3c) |>
  summarise(.groups = "drop") |>
  mutate(
    clean_name = countrycode(iso3c, "iso3c", "country.name",
                             custom_match = c("XKX" = "Kosovo"), warn = FALSE),
    .after = iso3c
  )

final_dataset_map <- world_map |>
  left_join(trade_pop_iso, by = "iso3c", relationship = "one-to-one") |>
  left_join(democracy_tidy, by = join_by(iso3c == country_code), relationship = "one-to-one")

nrow(final_dataset_map)

#--------------------------------------------------------------------------
#SECTION 9: Graphing
#--------------------------------------------------------------------------

usd_labels <- scales::label_dollar(scale = 1e-6, suffix = "T")
map_theme_layers <- list(theme_void(), labs(fill = NULL))

ggplot(final_dataset_map) +
  geom_sf(aes(fill = `2025_Exports`), linewidth = 0.1) +
  scale_fill_viridis(option = "magma", direction = -1,
                     labels = usd_labels, na.value = "grey80") +
  labs(title = "Merchandise Exports, 2025") +
  map_theme_layers

ggplot(final_dataset_map) +
  geom_sf(aes(fill = `2025_Imports`), linewidth = 0.1) +
  scale_fill_viridis(option = "magma", direction = -1,
                     labels = usd_labels, na.value = "grey80") +
  labs(title = "Merchandise Imports, 2025") +
  map_theme_layers

ggplot(final_dataset_map) +
  geom_sf(aes(fill = `2024`), linewidth = 0.1) +
  scale_fill_viridis(option = "magma", direction = -1, na.value = "grey80") +
  labs(title = paste("EIU Democracy Index,", dem_year)) +
  map_theme_layers

#--------------------------------------------------------------------------
#SECTION 10: Data Saving
#--------------------------------------------------------------------------

#saveRDS(world_map, "data/world_map.rds")

#saveRDS(final_dataset_map, "data/final_dataset_map.rds")

final_dataset_map |>
  st_drop_geometry() |>
  write_csv("data/finaldataset_mapless.csv")

