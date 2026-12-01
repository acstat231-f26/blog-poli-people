library(shiny)
library(tidyverse)
library(countrycode)
library(plotly)
library(scales)

# Load the prepared trade and voting agreement data.
trade <- read_rds("data/trade_agreement.rds")

# Display full country names; use codes for matching.
countries <- sort(unique(c(trade$country_a, trade$country_b)))
country_names <- countrycode(countries, "iso3c", "country.name")

ui <- fluidPage(
  
  sidebarLayout(
    sidebarPanel(
      selectInput(
        "country",
        "Select a country:",
        choices = setNames(countries, country_names),
        selected = "USA"
      ),
      sliderInput(
        "year",
        "Select a year:",
        min = 2010,
        max = 2024,
        value = 2019,
        step = 1,
        sep = ""
      ),
      helpText(
        "Each dot is a partner with at least 5 shared economic
        UN votes. Hover for country names and values."
      )
    ),
    mainPanel(
      plotlyOutput("scatter", height = "500px")
    )
  )
)

server <- function(input, output) {
  
  # Keep all years for the selected country.
  country_data <- reactive({
    trade |>
      filter(
        country_a == input$country | country_b == input$country,
        is.finite(trade_billions)
      ) |>
      mutate(
        partner = if_else(
          country_a == input$country, country_b, country_a
        ),
        partner_name = countrycode(partner, "iso3c", "country.name")
      )
  })
  
  output$scatter <- renderPlotly({
    
    # Select the year and create hover labels.
    plot_data <- country_data() |>
      filter(year == input$year, shared_votes >= 5) |>
      mutate(
        hover_text = paste0(
          partner_name,
          "<br>Voting Alignment: ", round(agreement * 100, 1), "%",
          "<br>Trade Volume: $",
          round(trade_billions, 3), " billion",
          "<br>Shared Votes: ", shared_votes
        )
      )
    
    validate(
      need(
        nrow(plot_data) > 0,
        "No matching data with at least 5 shared votes.
        Choose another country or year."
      )
    )
    
    # Fix the trade axis using this country's maximum across all years.
    max_trade <- max(country_data()$trade_billions)
    selected_name <- countrycode(
      input$country, "iso3c", "country.name"
    )
    
    p <- ggplot(
      plot_data,
      aes(x = agreement, y = trade_billions, text = hover_text)
    ) +
      geom_point(color = "steelblue", size = 1.5, alpha = 0.6) +
      scale_x_continuous(
        labels = percent,
        limits = c(0, 1),
        breaks = seq(0, 1, 0.25),
        expand = expansion(mult = 0.02)
      ) +
      scale_y_continuous(
        labels = label_number(),
        limits = c(0, max_trade),
        expand = expansion(mult = c(0.02, 0.05))
      ) +
      labs(
        title = paste("Economic Alignment with", selected_name),
        subtitle = paste("Year:", input$year),
        x = "UN Economic Voting Alignment",
        y = "Bilateral Trade Volume ($ Billions)"
      ) +
      theme_minimal()
    
    # Enable hover labels; disable zoom to keep the axes fixed.
    ggplotly(p, tooltip = "text") |>
      layout(
        xaxis = list(fixedrange = TRUE),
        yaxis = list(fixedrange = TRUE)
      ) |>
      config(displayModeBar = FALSE)
  })
}

shinyApp(ui, server)