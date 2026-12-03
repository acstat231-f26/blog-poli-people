library(shiny)
library(bslib)
library(ggplot2)
library(sf)
library(viridis)

final_dataset_map <- readRDS("data/final_dataset_map.rds")

metric_choices <- c(
  "Exports",
  "Exports (Per Capita)",
  "Imports",
  "Imports (Per Capita)",
  "GDP",
  "GDP (Per Capita)",
  "Population",
  "Democracy Index"
)

usd_labels     <- scales::label_dollar(scale = 1e6, scale_cut = scales::cut_short_scale())
per_cap_labels <- scales::label_dollar(scale_cut = scales::cut_short_scale())
pop_labels     <- scales::label_number(scale = 1e3, scale_cut = scales::cut_short_scale())

map_theme_layers <- list(
  theme_void(),
  labs(fill = NULL),
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = element_text(size = 10, hjust = 0.5, color = "grey40"),
    legend.position = "bottom",
    legend.key.width = grid::unit(2, "cm")
  )
)

make_map <- function(metric, year, use_log = TRUE) {
  if (metric == "Exports") {
    col_name    <- paste0(year, "_Exports")
    map_title   <- paste0("Merchandise Exports, ", year)
    fill_labels <- usd_labels
  } else if (metric == "Exports (Per Capita)") {
    col_name    <- paste0(year, "_Exports_PerCapita")
    map_title   <- paste0("Merchandise Exports per Capita, ", year)
    fill_labels <- per_cap_labels
  } else if (metric == "Imports") {
    col_name    <- paste0(year, "_Imports")
    map_title   <- paste0("Merchandise Imports, ", year)
    fill_labels <- usd_labels
  } else if (metric == "Imports (Per Capita)") {
    col_name    <- paste0(year, "_Imports_PerCapita")
    map_title   <- paste0("Merchandise Imports per Capita, ", year)
    fill_labels <- per_cap_labels
  } else if (metric == "GDP") {
    col_name    <- paste0(year, "_GDP")
    map_title   <- paste0("Gross Domestic Product (GDP), ", year)
    fill_labels <- usd_labels
  } else if (metric == "GDP (Per Capita)") {
    col_name    <- paste0(year, "_GDP_PerCapita")
    map_title   <- paste0("GDP per Capita, ", year)
    fill_labels <- per_cap_labels
  } else if (metric == "Population") {
    col_name    <- paste0(year, "_Population")
    map_title   <- paste0("Total Population, ", year)
    fill_labels <- pop_labels
  } else {
    col_name    <- as.character(year)
    map_title   <- paste0("EIU Democracy Index, ", year)
    fill_labels <- waiver()
  }
  
  validate(
    need(
      col_name %in% names(final_dataset_map),
      paste(metric, "data is not available for", year)
    )
  )
  
  apply_log    <- use_log && metric != "Democracy Index"
  scale_trans  <- if (apply_log) "log10" else "identity"
  fill_breaks  <- if (apply_log) scales::breaks_log(n = 4) else waiver()
  map_subtitle <- if (apply_log) "Log10 color scale" else NULL
  
  ggplot(final_dataset_map) +
    geom_sf(aes(fill = .data[[col_name]]), linewidth = 0.1) +
    scale_fill_viridis(
      option = "magma",
      direction = -1,
      transform = scale_trans,
      breaks = fill_breaks,
      labels = fill_labels,
      oob = scales::squish_infinite,
      na.value = "grey80"
    ) +
    labs(title = map_title, subtitle = map_subtitle) +
    map_theme_layers
}

missing_note <- function(metric, year) {
  col_name <- get_metric_col(metric, year)
  if (!col_name %in% names(final_dataset_map)) {
    return(paste0("No data available for ", metric, " in ", year, "."))
  }
  
  map_df <- sf::st_drop_geometry(final_dataset_map)
  vals <- map_df[[col_name]]
  keys <- ifelse(is.na(map_df$iso3c), paste0("row_", seq_len(nrow(map_df))), map_df$iso3c)
  
  present_keys <- unique(keys[!is.na(vals)])
  missing_keys <- setdiff(unique(keys), present_keys)
  
  paste0(
    "Grey = missing/unmatched data: ",
    length(present_keys), " covered vs. ", length(missing_keys),
    " unmapped/missing entities in ", year,
    " (territories, disputed areas, or narrower source coverage)."
  )
}

ui <- fluidPage(
  theme = bs_theme(bootswatch = "flatly"),
  style = "padding-top: 12px;",
  
  wellPanel(
    fluidRow(
      column(
        width = 4,
        selectInput(
          inputId = "map_metric1",
          label = "Left Map Metric:",
          choices = metric_choices,
          selected = "Exports"
        )
      ),
      column(
        width = 4,
        sliderInput(
          inputId = "year",
          label = "Choose Map Year:",
          min = 2010,
          max = 2024,
          value = 2024,
          step = 1,
          sep = ""
        ),
        checkboxInput(
          inputId = "log_scale",
          label = "Log-scale skewed metrics",
          value = TRUE
        )
      ),
      column(
        width = 4,
        selectInput(
          inputId = "map_metric2",
          label = "Right Map Metric:",
          choices = metric_choices,
          selected = "Democracy Index"
        )
      )
    )
  ),
  
  fluidRow(
    column(width = 6, plotOutput("output_map1", height = "380px")),
    column(width = 6, plotOutput("output_map2", height = "380px"))
  )
)

server <- function(input, output) {
  output$output_map1 <- renderPlot({
    make_map(input$map_metric1, input$year, input$log_scale)
  })
  
  output$output_map2 <- renderPlot({
    make_map(input$map_metric2, input$year, input$log_scale)
  })
}

shinyApp(ui = ui, server = server)
