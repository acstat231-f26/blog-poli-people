library(shiny)
library(tidyverse)
library(countrycode)

# Read voting data
votes <- read_csv("data/economic_votes.csv") |>
  mutate(year = as.integer(format(as.Date(date), "%Y"))) |>
  filter(vote %in% c("Y", "N", "A")) |>
  select(resolution, year, country, vote) |>
  distinct()

# Read the trade data you already aggregated
trade <- read_rds("data/trade_pairs.rds") |>
  mutate(
    country_a = countrycode(
      country_a, "iso3n", "iso3c",
      custom_match = c("251" = "FRA", "699" = "IND", "842" = "USA")
    ),
    country_b = countrycode(
      country_b, "iso3n", "iso3c",
      custom_match = c("251" = "FRA", "699" = "IND", "842" = "USA")
    )
  )

# Country choices
countries <- sort(intersect(
  unique(c(trade$country_a, trade$country_b)),
  unique(votes$country)
))

# App layout
ui <- fluidPage(
  titlePanel("Bilateral Trade and Economic UN Voting Agreement"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput(
        "country",
        "Select a country:",
        choices = setNames(
          countries,
          countrycode(countries, "iso3c", "country.name")
        ),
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
        "Each dot is a trading partner with at least
        5 shared economic UN votes."
      )
    ),
    
    mainPanel(
      plotOutput("scatter")
    )
  )
)

# Live calculations and plot
server <- function(input, output) {
  
  output$scatter <- renderPlot({
    
    votes_year <- votes |>
      filter(year == input$year)
    
    my_votes <- votes_year |>
      filter(country == input$country) |>
      select(resolution, my_vote = vote)
    
    other_votes <- votes_year |>
      filter(country != input$country) |>
      select(
        resolution,
        partner = country,
        their_vote = vote
      )
    
    alignment <- my_votes |>
      inner_join(other_votes, by = "resolution") |>
      group_by(partner) |>
      summarise(
        agreement = mean(my_vote == their_vote),
        shared_votes = n(),
        .groups = "drop"
      ) |>
      filter(shared_votes >= 5)
    
    # Find the selected country's trading partners
    partner_trade <- trade |>
      filter(
        year == input$year,
        country_a == input$country | country_b == input$country
      ) |>
      mutate(
        partner = if_else(
          country_a == input$country,
          country_b,
          country_a
        )
      ) |>
      select(partner, trade_billions)
    
    plot_data <- alignment |>
      inner_join(partner_trade, by = "partner") |>
      filter(is.finite(trade_billions))
    
    validate(
      need(
        nrow(plot_data) > 0,
        "No matching data. Choose another country or year."
      )
    )
    
    ggplot(
      plot_data,
      aes(x = agreement, y = trade_billions)
    ) +
      geom_point(
        color = "steelblue",
        size = 3,
        alpha = 0.6
      ) +
      scale_x_continuous(
        labels = scales::percent,
        limits = c(0, 1)
      ) +
      labs(
        title = paste(
          "Trade and agreement with", input$country, "in", input$year
        ),
        x = "Agreement on economic UN resolutions",
        y = "Bilateral merchandise trade ($ billions)"
      ) +
      theme_minimal()
  })
}

shinyApp(ui, server)