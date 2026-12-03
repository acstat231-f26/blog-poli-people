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

read_dataset <- function(filepath, value_type, column, component = NULL) {
  df <- read_csv(filepath, show_col_types = FALSE)

  if (!is.null(component)) {
    df <- df |> filter(Component_Label == component)
  }
  
  df |>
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

add_per_capita <- function(df, metric) {
  metric_cols <- names(df)[str_ends(names(df), str_c("_", metric))]
  
  for (col in metric_cols) {
    yr      <- str_extract(col, "^[0-9]{4}")
    pop_col <- str_c(yr, "_Population")
    
    if (pop_col %in% names(df)) {
      new_col <- str_c(yr, "_", metric, "_PerCapita")
      df[[new_col]] <- if_else(
        df[[pop_col]] > 0,
        (df[[col]] / df[[pop_col]]) * 1000,
        NA
      )
    }
  }
  df
}

compare_cols <- function(df1, col1, df2, col2) {
  name1 <- as_label(enquo(col1))
  name2 <- as_label(enquo(col2))
  
  v1 <- df1 |>
    filter(!is.na({{ col1 }})) |>
    distinct({{ col1 }}) |>
    pull({{ col1 }})
  
  v2 <- df2 |>
    filter(!is.na({{ col2 }})) |>
    distinct({{ col2 }}) |>
    pull({{ col2 }})
  
  only_in_1 <- base::setdiff(v1, v2)
  only_in_2 <- base::setdiff(v2, v1)
  
  bind_rows(
    tibble(
      value = only_in_1,
      direction = str_c("in ", name1, " (df1), missing from ", name2, " (df2)")
    ),
    tibble(
      value = only_in_2,
      direction = str_c("in ", name2, " (df2), missing from ", name1, " (df1)")
    )
  )
}

#--------------------------------------------------------------------------
# SECTION 1: Data Reading
#--------------------------------------------------------------------------
UN_countries <- codelist |>
  filter(!is.na(un.name.en) | iso3c %in% c("VAT", "PSE", "COK", "NIU", "TWN")) |>
  pull(iso3c) |>
  c("XKX") |>
  unique()

un_countries_df <- tibble(iso3c = UN_countries)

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

gdp_data <- read_dataset(
  filepath   = "data/GDP_Expenditure_Sector.csv",
  value_type = "GDP",
  column     = "US_at_current_prices_in_millions_Value",
  component  = "Gross domestic product (GDP)"
)

#--------------------------------------------------------------------------
#SECTION 2: Initial Joins + Add iso3c Codes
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
  full_join(add_iso3c(gdp_data),  by = "iso3c") |>
  add_per_capita("Imports") |>
  add_per_capita("Exports") |>
  add_per_capita("GDP") |>
  select(iso3c, everything())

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

world_map_clean <- maps::map("world", plot = FALSE, fill = TRUE) |>
  st_as_sf() |>
  mutate(
    clean_name = str_remove(ID, ":.*"),
    iso3c = countrycode(clean_name, "country.name", "iso3c",
                        custom_match = custom_map, warn = FALSE)
  ) |>
  select(iso3c, clean_name, geom)

map_check_iso3c <- world_map_clean |>
  st_drop_geometry() |>
  group_by(iso3c) |>
  filter(is.na(iso3c) | n() > 1) |>
  ungroup() |>
  mutate(issue = if_else(is.na(iso3c), "NA", "duplicate")) |>
  arrange(is.na(iso3c), iso3c, clean_name)

map_check_iso3c

trade_check <- compare_cols(trade_pop_iso, iso3c, un_countries_df, iso3c)

democracy_check <- compare_cols(democracy_tidy, country_code, un_countries_df, iso3c)

map_check <- compare_cols(st_drop_geometry(world_map_clean), iso3c, un_countries_df, iso3c)


final_dataset_map <- world_map_clean |>
  left_join(trade_pop_iso, by = "iso3c") |>
  left_join(democracy_tidy, by = join_by(iso3c == country_code))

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
  geom_sf(aes(fill = `2024_GDP`), linewidth = 0.1) +
  scale_fill_viridis(option = "magma", direction = -1,
                     labels = usd_labels, na.value = "grey80") +
  labs(title = "Gross Domestic Product (GDP), 2024") +
  map_theme_layers

ggplot(final_dataset_map) +
  geom_sf(aes(fill = `2024`), linewidth = 0.1) +
  scale_fill_viridis(option = "magma", direction = -1, na.value = "grey80") +
  labs(title = paste("EIU Democracy Index,", dem_year)) +
  map_theme_layers

#--------------------------------------------------------------------------
#SECTION 10: Data Saving
#--------------------------------------------------------------------------
#saveRDS(final_dataset_map, "data/final_dataset_map.rds")

final_dataset_map |>
  st_drop_geometry() |>
  write_csv("data/finaldataset_mapless.csv")

