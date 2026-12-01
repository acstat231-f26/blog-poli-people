library(shiny)
library(bslib)
library(tidyverse)
library(sf)
library(viridis)

final_dataset_map <- readRDS("data/final_dataset_map.rds")

usd_labels <- scales::label_dollar(scale = 1e-6, suffix = "T")
pop_labels <- scales::label_number(scale = 1e-6, suffix = "B")
map_theme_layers <- list(theme_void(), labs(fill = NULL))

make_map <- function(metric, year) {
  if (metric == "Exports") {
    col_name    <- paste0(year, "_Exports")
    map_title   <- paste0("Merchandise Exports, ", year)
    fill_labels <- usd_labels
  } else if (metric == "Imports") {
    col_name    <- paste0(year, "_Imports")
    map_title   <- paste0("Merchandise Imports, ", year)
    fill_labels <- usd_labels
  } else if (metric == "Population") {
    col_name    <- paste0(year, "_Population")
    map_title   <- paste0("Total Population, ", year)
    fill_labels <- pop_labels
  } else {
    col_name    <- as.character(year)
    map_title   <- paste0("EIU Democracy Index, ", year)
    fill_labels <- waiver()
  }
  
  ggplot(final_dataset_map) +
    geom_sf(aes(fill = .data[[col_name]]), linewidth = 0.1) +
    scale_fill_viridis(
      option = "magma",
      direction = -1,
      labels = fill_labels,
      na.value = "grey80"
    ) +
    labs(title = map_title) +
    map_theme_layers
}

# Define UI for application that draws a histogram
ui <- fluidPage(

    # Application title
    titlePanel(""),
    
    # Sidebar with a slider input for number of bins 
    wellPanel(
      fluidRow(
        column(
          width = 4,
          selectInput(
            inputId = "map_metric1",
            label = "Left Map Metric:",
            choices = c("Exports", "Imports", "Population", "Democracy Index"),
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
          )
        ),
        column(
          width = 4,
          selectInput(
            inputId = "map_metric2",
            label = "Right Map Metric:",
            choices = c("Exports", "Imports", "Population", "Democracy Index"),
            selected = "Democracy Index"
          )
        )
      )
    ),
    
    # Side-by-side maps
    fluidRow(
      column(width = 6, plotOutput("output_map1", height = "380px")),
      column(width = 6, plotOutput("output_map2", height = "380px"))
    )
)

# Define server logic required to draw a histogram
server <- function(input, output) {
  output$output_map1 <- renderPlot({
    make_map(input$map_metric1, input$year)
  })
  
  output$output_map2 <- renderPlot({
    make_map(input$map_metric2, input$year)
  })
}

# Run the application 
shinyApp(ui = ui, server = server)
