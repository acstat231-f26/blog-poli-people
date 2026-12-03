# =============================================================================
# This Shiny app explores country-year export dynamics
# =============================================================================

#import packages
library(tidyverse)
library(tidygraph)
library(ggraph)
library(bslib)
library(shiny)

#import data
network_nodes <- read_rds("data/nodes.rds")
network_edges <- read_rds("data/edges2.rds")

# =============================================================================
# Set up vectors for input choices
# =============================================================================

sort_by_choices <- c("Share of exported products restricted", "Democracy index")


#pull max values for plot_network function
max_exp_imp_ratio <- network_edges |>
  summarize(m = max(exp_imp_ratio, na.rm = TRUE)) |>
  pull(m)
max_p_raw_mat_exp_w_restr <- network_nodes |>
  summarize(m = max(p_raw_mat_exp_w_restr, na.rm = TRUE)) |>
  pull(m)
max_exporter_importer_net_diff <- network_edges |>
  summarize(m = max(exporter_importer_net_diff, na.rm = TRUE)) |>
  pull(m)

#plot network function
plot_network <- function(plot_year, sort_by, net_diff_cutoff_bil_USD) {
  network_nodes_year <- network_nodes |>
    filter(year == plot_year) |>
    mutate(
      sort_value = case_when(sort_by == "Share of exported products restricted" ~ p_raw_mat_exp_w_restr, sort_by == "Democracy index" ~ democracy_index)
    )
  network_edges_year <- network_edges|>
    filter(
      year == plot_year,
      exporter_importer_net_diff >= net_diff_cutoff_bil_USD * 1e06
    ) |>
    select(from = iso3_net_exp, to = iso3_net_imp, exp_imp_ratio)   #year alr implied from filter
  network_year <- tbl_graph(nodes = network_nodes_year, edges = network_edges_year,
                            directed = TRUE, node_key = "iso3")
  ggraph(network_year, layout = "linear", circular = TRUE, sort.by = sort_value) +
    geom_edge_link(
      aes(
        edge_alpha = after_stat(index),
        edge_width = exp_imp_ratio
      ),
      edge_colour = "#B3681D",
      n = 30) +
    geom_node_point(
      aes(
        size = p_raw_mat_exp_w_restr,
        colour = democracy_index
      )
    ) +
    geom_node_text(aes(label = iso3, x = x * 1.06, y = y * 1.06), size = 2) +
    scale_edge_alpha_continuous(guide = "none") +
    scale_edge_width_continuous(
      trans = "log10",
      range = c(0.1, 3),
      limits = c(1, max_exp_imp_ratio),
      name = "Ratio of exports to partner's exports back (log10 scale)",
      labels = scales::label_number(suffix = "×", big.mark = ",")
    ) +  
    scale_size_continuous(
      name = "Share of exported products restricted",
      range = c(2, 7), limits = c(0, max_p_raw_mat_exp_w_restr),
      labels = scales::label_percent()
    ) +
    scale_colour_gradient(
      name = "Democracy index",
      low = "#D4E6FF", high = "#08306B",
      limits = c(0, 10)
    ) +
    coord_equal() +
    labs(
      title = str_glue("Restricted Raw-Material Exports, {plot_year}"),
      subtitle = str_glue("Sorted by {sort_by}"),
      caption = str_glue("1) Edges point from the net exporter to net importer (faint to opaque).\n",
                         "2) Only pairs whose net export difference is at least {net_diff_cutoff_bil_USD} billion USD are shown.\n",
                         "3) Only country-years surveyed by OECD shown.\n",
                         "4) Nodes ordered from 12 o'clock,lowest to highest {sort_by}\nclockwise (ties ordered arbitrarily)\n",
                         "Sources: OECD Export restrictions on critical raw materials, Democracy Index, BACI Export Import Datasets")
    ) +
    theme_void()
}




ui <- fluidPage(
  theme = bs_theme(bootswatch = "flatly"),
  style = "padding-top: 12px;",
  
  wellPanel(
    fluidRow(
      column(
        width = 4,
        selectInput(
          inputId = "sort_by",
          label = "Select Sorting Metric:",
          choices = sort_by_choices,
          selected = "Share of exported products restricted"
        )
      ),
      column(
        width = 4,
        sliderInput(
          inputId = "year",
          label = "Choose Network Year:",
          min = 2010,
          max = 2024,
          value = 2024,
          step = 1,
          sep = ""
        )
      ),
      column(
        width = 4,
        sliderInput(
          inputId = "cutoff",
          label = "Select Net Export Difference Cutoff (billion USD)",
          min = 1,
          max = 10,
          value = 1,
          step = 1
        )
      )
    )
  ),
  
  fluidRow(
    column(width = 12, plotOutput("output_network", height = "800px"))
  )
)

server <- function(input, output) {
  output$output_network <- renderPlot({
    plot_network(input$year, input$sort_by, input$cutoff)
  }, res = 96) |>
    bindCache(input$year, input$sort_by, input$cutoff)
}

shinyApp(ui = ui, server = server)
