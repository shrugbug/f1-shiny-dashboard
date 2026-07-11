# STAT 385 Driver Performance Tracker (offline)
# Entry point for Shiny app submission (meets STAT 385 project structure requirements).
# Notes:
# - Uses only local data (data/openf1_season_2023.rds); no live API calls.

library(shiny)
library(tidyverse)
library(lubridate)
library(DT)
library(glue)

source(file.path("R", "utils.R"))

app_dir <- getwd()
data_path <- file.path(app_dir, "data", "openf1_season_2023.rds")

season_data_all <- readRDS(data_path)
available_seasons <- sort(unique(season_data_all$season))

ui <- navbarPage(
  "STAT 385 Driver Performance Tracker",
  tabPanel(
    "Dashboard",
    sidebarLayout(
      sidebarPanel(
        checkboxGroupInput("race_filter", "Race(s)", choices = NULL, selected = NULL),
        selectInput("driver_selection", "Highlight driver(s)", choices = NULL, multiple = TRUE),
        radioButtons("metric_view", "Plot metric", choices = c("Gap to leader (sec)" = "gap", "Fastest lap (sec)" = "lap"), selected = "gap"),
        tags$small(textOutput("data_status"))
      ),
      mainPanel(
        uiOutput("analysis_summary"),
        DTOutput("driver_summary_table"),
        plotOutput("gap_plot"),
        DTOutput("results_table")
      )
    )
  ),
  tabPanel(
    "About",
    uiOutput("about_page")
  )
)

server <- function(input, output, session) {
  season_data <- reactive({ season_data_all })

  # Initialize filters on startup using the full dataset
  observe({
    data <- season_data_all
    races <- data %>% distinct(race_label) %>% arrange(race_label)
    updateCheckboxGroupInput(session, "race_filter", choices = races$race_label, selected = races$race_label)

    drivers <- data %>%
      distinct(driver_number, full_name) %>%
      arrange(full_name) %>%
      mutate(display = glue("{driver_number} - {full_name}"))
    choices <- set_names(as.character(drivers$driver_number), drivers$display)
    default_selection <- drivers$driver_number[seq_len(min(3, nrow(drivers)))]
    updateSelectInput(session, "driver_selection", choices = choices, selected = as.character(default_selection))
  })

  filtered_sessions <- reactive({
    data <- season_data()
    req(nrow(data) > 0)
    selected_drivers <- as.integer(input$driver_selection)
    selected_races <- input$race_filter
    data %>%
      arrange(race_date) %>%
      filter(if (length(selected_races)) race_label %in% selected_races else TRUE) %>%
      filter(if (length(selected_drivers)) driver_number %in% selected_drivers else TRUE)
  })

  seasonal_summary <- reactive({
    data <- filtered_sessions()
    if (nrow(data) == 0) {
      return(list(races = 0, drivers = 0, best_gap = NA_real_, best_lap = NA_real_))
    }
    list(
      races = data %>% distinct(race_label) %>% nrow(),
      drivers = data %>% distinct(driver_number) %>% nrow(),
      best_gap = data %>% summarise(min_gap = safe_min(gap_to_leader_sec)) %>% pull(min_gap),
      best_lap = data %>% summarise(min_lap = safe_min(fastest_lap)) %>% pull(min_lap)
    )
  })

  output$analysis_summary <- renderUI({
    summary <- seasonal_summary()
    if (summary$races == 0) {
      return(tags$em("No data available with the current filters."))
    }
    season_label <- paste0("Season ", unique(season_data_all$season))
    tags$div(
      tags$p(
        class = "lead",
        paste0(season_label, " - ", summary$races, " race weekends - ", summary$drivers, " unique drivers (filtered).")
      ),
      tags$p(
        "The tidied dataset (excluding rows with missing positions) calculates fastest lap durations and gap-to-leader metrics so analysts can instantly compare consistency across races."
      ),
      tags$p(
        paste0(
          "Best gap observed: ", ifelse(is.na(summary$best_gap), "N/A", paste0(round(summary$best_gap, 2), " sec")),
          ", best fastest lap: ", ifelse(is.na(summary$best_lap), "N/A", paste0(round(summary$best_lap, 3), " sec")),
          "."
        )
      )
    )
  })

  output$data_status <- renderText({
    glue(
      "Local dataset: {basename(data_path)} (rows: {nrow(season_data_all)}, seasons: {length(available_seasons)})"
    )
  })

  output$results_table <- renderDT({
    table <- filtered_sessions()
    shiny::validate(
      need(nrow(table) > 0, "Adjust filters to see results.")
    )
    table %>%
      mutate(
        race_date = format(race_date, "%Y-%m-%d"),
        gap_to_leader = coalesce(gap_to_leader, "N/A")
      ) %>%
      select(
        race_date, race_label, session_name, country, circuit,
        position, broadcast_name, team_name, points,
        gap_to_leader, fastest_lap
      ) %>%
      arrange(race_date, position) %>%
      datatable(
        rownames = FALSE,
        options = list(pageLength = 10, scrollX = TRUE),
        caption = htmltools::tags$caption("Tidy table from cached OpenF1 session results and laps.")
      )
  })

  driver_metrics <- reactive({
    data <- filtered_sessions()
    req(nrow(data) > 0)
    data %>%
      group_by(driver_number, broadcast_name, team_name) %>%
      summarise(
        races = n(),
        mean_gap = mean(gap_to_leader_sec, na.rm = TRUE),
        mean_fastest_lap = mean(fastest_lap, na.rm = TRUE),
        best_fastest_lap = safe_min(fastest_lap),
        .groups = "drop"
      ) %>%
      mutate(across(starts_with("mean"), ~ ifelse(is.nan(.x), NA_real_, .x))) %>%
      arrange(mean_gap)
  })

  output$driver_summary_table <- renderDT({
    metrics <- driver_metrics()
    shiny::validate(
      need(nrow(metrics) > 0, "No driver metrics available with current filters.")
    )
    metrics %>%
      mutate(across(where(is.numeric), ~ round(.x, 3))) %>%
      select(broadcast_name, team_name, races, mean_gap, mean_fastest_lap, best_fastest_lap) %>%
      datatable(
        rownames = FALSE,
        options = list(pageLength = 5),
        caption = htmltools::tags$caption("Aggregated driver performance summary (filtered).")
      )
  })

  output$gap_plot <- renderPlot({
    table <- filtered_sessions()
    shiny::validate(
      need(nrow(table) > 0, "Gap plot will appear once data is available.")
    )
    metric_var <- if (input$metric_view == "gap") "gap_to_leader_sec" else "fastest_lap"
    y_label <- if (input$metric_view == "gap") "Gap to leader (sec)" else "Fastest lap (sec)"
    title_text <- if (input$metric_view == "gap") "Gap to leader by race" else "Fastest lap by race"
    table %>%
      filter(!is.na(.data[[metric_var]])) %>%
      ggplot(aes(x = race_date, y = .data[[metric_var]], color = broadcast_name)) +
      geom_line(linewidth = 1) +
      geom_point() +
      labs(
        title = title_text,
        x = "Race date",
        y = y_label,
        color = "Driver"
      ) +
      scale_x_datetime(date_labels = "%b %d") +
      theme_minimal()
  })

  output$about_page <- renderUI({
    html_file <- file.path(app_dir, "about.html")
    if (file.exists(html_file)) {
      includeHTML(html_file)
    } 
  })
}

shinyApp(ui, server)

