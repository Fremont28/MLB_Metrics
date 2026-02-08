library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)

# ---- Load Data ----
df <- read.csv("~/Downloads/stats-5.csv", stringsAsFactors = FALSE)

# Rename problematic column
df <- df %>%
  rename(player_name = `last_name..first_name`)

# ---- Column Names ----
season_col <- "year"
pa_col     <- "pa"
name_col   <- "player_name"

# Force season to character
df[[season_col]] <- as.character(df[[season_col]])

# Identify numeric metrics (exclude PA)
numeric_vars <- names(df)[sapply(df, is.numeric)]
numeric_vars <- setdiff(numeric_vars, pa_col)

# Player choices (All + players)
player_choices <- c(
  "All Players",
  sort(unique(df[[name_col]]))
)

# ---- UI ----
ui <- dashboardPage(
  dashboardHeader(title = "Player Metric Distributions"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Histograms by Season", tabName = "hist", icon = icon("chart-bar")),
      
      selectInput(
        "player",
        "Select Player",
        choices = player_choices,
        selected = "All Players"
      ),
      
      selectInput(
        "metric",
        "Select Metric",
        choices = numeric_vars,
        selected = numeric_vars[1]
      ),
      
      selectInput(
        "seasons",
        "Select Seasons",
        choices = sort(unique(df[[season_col]])),
        selected = tail(sort(unique(df[[season_col]])), 2),
        multiple = TRUE
      ),
      
      sliderInput(
        "bins",
        "Number of bins",
        min = 10,
        max = 100,
        value = 30
      ),
      
      sliderInput(
        "min_pa",
        "Minimum Plate Appearances",
        min = 0,
        max = max(df[[pa_col]], na.rm = TRUE),
        value = 100,
        step = 10
      )
    )
  ),
  
  dashboardBody(
    tabItems(
      tabItem(
        tabName = "hist",
        fluidRow(
          box(
            title = "League Distribution with Player Average",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            plotOutput("facet_hist", height = 650)
          )
        )
      )
    )
  )
)

# ---- Server ----
server <- function(input, output) {
  
  output$facet_hist <- renderPlot({
    
    req(input$metric, input$seasons)
    
    # ---- League data (always used for histogram) ----
    league_df <- df %>%
      filter(
        .data[[season_col]] %in% input$seasons,
        .data[[pa_col]] >= input$min_pa,
        !is.na(.data[[input$metric]])
      )
    
    validate(
      need(nrow(league_df) > 0,
           "No league data available with current filters")
    )
    
    # ---- Player averages by season ----
    player_avg <- NULL
    
    if (input$player != "All Players") {
      player_avg <- df %>%
        filter(
          player_name == input$player,
          .data[[season_col]] %in% input$seasons,
          .data[[pa_col]] >= input$min_pa,
          !is.na(.data[[input$metric]])
        ) %>%
        group_by(.data[[season_col]]) %>%
        summarize(
          avg_value = mean(.data[[input$metric]], na.rm = TRUE),
          .groups = "drop"
        )
    }
    
    # ---- Plot ----
    p <- ggplot(league_df, aes(x = .data[[input$metric]])) +
      geom_histogram(
        bins = input$bins,
        fill = "#2c7fb8",
        color = "white",
        alpha = 0.85
      ) +
      facet_wrap(vars(.data[[season_col]])) +
      theme_minimal(base_size = 14) +
      labs(
        title = ifelse(
          input$player == "All Players",
          paste("League Distribution of", input$metric),
          paste("League Distribution with", input$player, "Average")
        ),
        subtitle = paste("Minimum PA:", input$min_pa),
        x = input$metric,
        y = "Count"
      )
    
    # ---- Add player average line ----
    if (!is.null(player_avg) && nrow(player_avg) > 0) {
      p <- p +
        geom_vline(
          data = player_avg,
          aes(xintercept = avg_value),
          color = "red",
          linetype = "dashed",
          linewidth = 1.2
        )
    }
    
    p
  })
}

# ---- Run App ----
shinyApp(ui = ui, server = server)











