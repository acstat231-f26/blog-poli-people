# =============================================================================
# This Shiny app explores country-year export dynamics
# =============================================================================

#import packages
library(tidyverse)
library(tidygraph)
library(ggraph)
library(bslib)
library(shiny)
library(shinyWidgets)

#import data
network_nodes <- read_rds("data/nodes.rds")
network_edges <- read_rds("data/edges2.rds")

# =============================================================================
# Set up vectors for input choices
# =============================================================================

sort_by_choices <- c("Share of exported products restricted", "Democracy index")

ratio_choice_values <- c(1, 5, 10, 50, 100, 500, Inf)
ratio_choice_names <- c("All pairs","5×", "10×", "50×", "100×", "500×", "One-way")

ratio_tbl <- tibble(
  value = ratio_choice_values,
  name = ratio_choice_names
)


# =============================================================================
# .qmd code
# =============================================================================

#standardize node sizes and edge width to be consistent across all years by using max values
##find max share of products restricted among country-years
max_p_product_exp_w_restr <- network_nodes |>
  summarize(m = max(p_product_exp_w_restr, na.rm = TRUE)) |>
  pull(m)
##find max net export difference among year-countryPairs
`max_exporter_importer_net_diff_(thousand_USD)` <- network_edges |>
  summarize(m = max(`exporter_importer_net_diff_(thousand_USD)`, na.rm = TRUE)) |>
  pull(m)


#create a function to create the network for each year
plot_network <- function(plot_year, sorting_metric, exp_imp_ratio_cutoff) {
  
  ##set up nodes each year
  network_nodes_year <- network_nodes |>
    filter(year == plot_year) |>
    ###determine the sorting metric based on function's sorting_metric argument
    mutate(
      sort_value = case_when(
        sorting_metric == "Share of exported products restricted" ~ p_product_exp_w_restr,
        sorting_metric == "Democracy index" ~ democracy_index
      )
    )
  
  ##set up edges each year
  network_edges_year <- network_edges|>
    filter(
      year == plot_year,
      exp_imp_ratio >= exp_imp_ratio_cutoff   #only display edges that pass the ratio cutoff
    ) |>
    select(
      ###directionalize edges
      from = iso3_net_exp,
      to = iso3_net_imp,
      `exporter_importer_net_diff_(thousand_USD)`   #will be mapped to edge width
    )   #year alr implied from filter
  
  ##create the network for each year
  network_year <- tbl_graph(nodes = network_nodes_year,
                            edges = network_edges_year,
                            directed = TRUE,   #directional edges
                            node_key = "iso3")   #the variable to identify nodes
  
  ##visualize the network
  ggraph(network_year,
         layout = "linear",   #arranged in a line
         circular = TRUE,   #the line is circular (keeps edges from overlapping into mess). origin of circle coordinate value is (0,0)
         sort.by = sort_value   #arrange nodes least to greatest by sorting metric
  ) +
    ###qualify edges
    geom_edge_link(
      aes(
        edge_alpha = after_stat(index),   #transparent to opaque from exporter to importer
        edge_width = `exporter_importer_net_diff_(thousand_USD)`   #export differences of higher volume are wider
      ),
      edge_colour = "#B3681D",
      n = 30   #number of points rendered per edge point, reduce the render load
    ) +
    ###qualify nodes
    geom_node_point(
      aes(
        size = p_product_exp_w_restr,   #nodes with higher share of exported products restricted are bigger
        colour = democracy_index
      )
    ) +
    geom_node_text(
      aes(
        label = iso3,
        ###place text on outside of circle. since origin is (0,0) can multiply node position to distance text further out
        x = x * 1.07,
        y = y * 1.07
      ),
      size = 2.3
    ) +
    scale_edge_alpha_continuous(guide = "none") +   #remove `index` from visualization legend, since opacity doesn't quantify anything
    ###qualify edge width
    scale_edge_width_continuous(
      trans = "log10",   #scale log10
      range = c(0.1, 3),   #define bounds of how visually narrow/wide edges are
      limits = c(2.5e05, `max_exporter_importer_net_diff_(thousand_USD)`),   #define limits to correlate to range
      name = "Net export difference (log10 scale)",
      labels = scales::label_number(scale = 1e-06, prefix = "$", suffix = "B")   #set legend scale to billions of USD
    ) +
    ###qualify node size
    scale_size_continuous(
      name = "Share of exported products restricted",
      range = c(1, 8), limits = c(0, max_p_product_exp_w_restr),
      labels = scales::label_percent()
    ) +
    ###qualify node color
    scale_colour_gradient(
      name = "Democracy index",
      low = "#D4E6FF", high = "#08306B",
      limits = c(0, 10)
    ) +
    ###set coordinate scale to be equivalent
    coord_equal() +
    labs(
      title = str_glue("Restricted Raw-Material Exports, {plot_year}"),
      subtitle = str_glue("Sorted by {sorting_metric}"),
      caption = str_glue(
        "1) Edge opacity points from the net exporter (transparent) to net importer (opaque).\n",
        case_when(
          exp_imp_ratio_cutoff == Inf ~ "2) Only country-pairs where trade runs in only one direction are shown.\n",
          .default = "2) Only country-pairs whose export-import ratio is at least {exp_imp_ratio_cutoff}× are shown.\n"
        ),
        "3) Only country-pairs whose net export difference is at least 0.25 billion USD are shown.\n",
        "4) Only country-years surveyed by OECD shown.\n",
        "5) Nodes ordered clockwise from 12 o'clock, lowest to highest by {sorting_metric} (ties ordered arbitrarily)"
      )
    ) +
    theme_void()
}


# =============================================================================
# ui
# =============================================================================

ui <- fluidPage(
  theme = bs_theme(bootswatch = "flatly"),
  style = "padding-top: 12px;",
  
  wellPanel(
    fluidRow(
      column(
        width = 4,
        selectInput(
          inputId = "sort_by",
          label = "Sorting Metric",
          choices = sort_by_choices,
          selected = "Share of exported products restricted"
        )
      ),
      column(
        width = 4,
        sliderInput(
          inputId = "year",
          label = "Network Year",
          min = 2010,
          max = 2024,
          value = 2024,
          step = 1,
          sep = ""
        )
      ),
      column(
        width = 4,
        sliderTextInput(
          inputId = "cutoff",
          label = "Export-Import Ratio Cutoff",
          choices = ratio_choice_names,
          selected = "10×",
          grid = TRUE,
          hide_min_max = TRUE
        )
      )
    )
  ),
  
  fluidRow(
    column(width = 12, plotOutput("output_network", height = "800px"))
  )
)


# =============================================================================
# server
# =============================================================================

server <- function(input, output) {
  output$output_network <- renderPlot({
    cutoff_value <- ratio_tbl |>
      filter(name %in% input$cutoff) |>
      pull(value)
    plot_network(input$year, input$sort_by, cutoff_value)
    },
    res = 96
    ) |>
    bindCache(input$year, input$sort_by, input$cutoff)
}

shinyApp(ui = ui, server = server)
