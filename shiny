library(shiny)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(lubridate)
library(maps)

# ---------------------------------------------------------------
# Data: NOAA HURDAT2 via the `storms` dataset in dplyr
# ---------------------------------------------------------------
storms_df <- dplyr::storms
world <- map_data("world")

yr_min <- min(storms_df$year)
yr_max <- max(storms_df$year)

# One row per storm
storm_summary <- storms_df %>%
  group_by(year, name) %>%
  summarise(peak_wind = max(wind, na.rm = TRUE), .groups = "drop") %>%
  mutate(
    intensity = cut(
      peak_wind,
      breaks = c(-Inf, 63, 95, Inf),
      labels = c("Tropical storm or weaker (<64 kt)",
                 "Hurricane, Cat 1-2 (64-95 kt)",
                 "Major hurricane, Cat 3+ (96+ kt)")
    )
  )

# Each observation tagged with its storm's peak wind (for the track map)
tracks <- storms_df %>%
  group_by(year, name) %>%
  mutate(peak = max(wind, na.rm = TRUE)) %>%
  ungroup()

# Choices for the storm explorer
storm_labels <- storm_summary %>%
  arrange(desc(year), name) %>%
  mutate(label = paste0(name, " (", year, ")")) %>%
  pull(label)

# ---------------------------------------------------------------
# UI
# ---------------------------------------------------------------
ui <- fluidPage(
  titlePanel("Atlantic Storms, 1975 to Present"),

  tabsetPanel(
    # ---- Track map ----
    tabPanel(
      "Track Map",
      sidebarLayout(
        sidebarPanel(
          sliderInput("map_years", "Years",
                      min = yr_min, max = yr_max,
                      value = c(2000, yr_max), sep = ""),
          radioButtons("map_strength", "Show storms that reached",
                       choices = c("Any strength" = 0,
                                   "Hurricane strength (64+ kt)" = 64,
                                   "Major hurricane (96+ kt)" = 96)),
          helpText("Hurricane tracks are colored by wind speed.",
                   "Weaker storms are drawn faintly in gray.")
        ),
        mainPanel(plotOutput("map_plot", height = "600px"))
      )
    ),

    # ---- Trends ----
    tabPanel(
      "Trends",
      sidebarLayout(
        sidebarPanel(
          sliderInput("trend_years", "Years",
                      min = yr_min, max = yr_max,
                      value = c(yr_min, yr_max), sep = ""),
          radioButtons("trend_metric", "View",
                       choices = c("Peak wind per storm",
                                   "Share reaching hurricane strength",
                                   "Storms per year, by intensity")),
          helpText("Wind speeds are in knots. Hurricane strength starts at 64 kt.")
        ),
        mainPanel(plotOutput("trend_plot", height = "500px"))
      )
    ),

    # ---- Seasonality ----
    tabPanel(
      "Seasonality",
      sidebarLayout(
        sidebarPanel(
          radioButtons("season_group", "Group by",
                       choices = c("Decade", "Year")),
          helpText("Each cell counts the storms active in that month.",
                   "A storm that spans two months counts in both.")
        ),
        mainPanel(plotOutput("season_plot", height = "550px"))
      )
    ),

    # ---- Storm explorer ----
    tabPanel(
      "Storm Explorer",
      sidebarLayout(
        sidebarPanel(
          selectInput("storm_pick", "Pick a storm (type to search)",
                      choices = storm_labels,
                      selected = "Katrina (2005)"),
          htmlOutput("storm_facts")
        ),
        mainPanel(plotOutput("storm_plot", height = "550px"))
      )
    ),

    # ---- About ----
    tabPanel(
      "About",
      br(),
      h4("What this app does"),
      p("An interactive look at 50 years of Atlantic storms, built around three questions:",
        "where storms travel, when they strike, and how strong they get."),
      h4("Where the data comes from"),
      p("NOAA's National Hurricane Center HURDAT2 database, accessed through the",
        code("storms"), "dataset in R's", code("dplyr"), "package.",
        "Each row is one observation of one storm, recorded every six hours."),
      h4("Things to keep in mind"),
      tags$ul(
        tags$li("Wind speed is in knots; pressure is in millibars (lower pressure means a stronger storm)."),
        tags$li("Satellite monitoring has improved over time, so early years likely undercount weaker storms."),
        tags$li("Fifty years is a short window for judging long-term climate trends.")
      )
    )
  )
)

# ---------------------------------------------------------------
# Server
# ---------------------------------------------------------------
server <- function(input, output, session) {

  # ---- Track map ----
  output$map_plot <- renderPlot({
    d <- tracks %>%
      filter(year >= input$map_years[1], year <= input$map_years[2],
             peak >= as.numeric(input$map_strength))

    ggplot() +
      geom_polygon(data = world, aes(long, lat, group = group),
                   fill = "grey35", color = "grey20", linewidth = 0.2) +
      geom_path(data = filter(d, peak < 64),
                aes(long, lat, group = interaction(year, name)),
                color = "grey70", alpha = 0.25, linewidth = 0.3) +
      geom_path(data = filter(d, peak >= 64),
                aes(long, lat, group = interaction(year, name), color = wind),
                alpha = 0.7, linewidth = 0.5) +
      scale_color_viridis_c(option = "plasma", name = "Wind (knots)",
                            limits = c(20, 165)) +
      coord_quickmap(xlim = c(-100, -10), ylim = c(5, 60)) +
      labs(title = paste0("Atlantic storm tracks, ",
                          input$map_years[1], " to ", input$map_years[2]),
           x = NULL, y = NULL) +
      theme_minimal(base_size = 14) +
      theme(panel.background = element_rect(fill = "#0b1d33", color = NA),
            panel.grid = element_line(color = "grey25", linewidth = 0.1))
  })

  # ---- Trends ----
  output$trend_plot <- renderPlot({
    d <- storm_summary %>%
      filter(year >= input$trend_years[1], year <= input$trend_years[2])

    validate(need(nrow(d) > 0, "No storms in this range."))

    if (input$trend_metric == "Peak wind per storm") {
      ggplot(d, aes(year, peak_wind)) +
        geom_jitter(width = 0.3, height = 0, alpha = 0.35, color = "#7e03a8") +
        geom_smooth(method = "loess", formula = y ~ x,
                    color = "#f89441", fill = "#f89441", alpha = 0.2) +
        geom_hline(yintercept = 64, linetype = "dashed", color = "grey40") +
        annotate("text", x = max(d$year), y = 58,
                 label = "Hurricane threshold (64 kt)",
                 hjust = 1, size = 4, color = "grey30") +
        labs(title = "Peak wind per storm",
             x = NULL, y = "Peak wind (knots)") +
        theme_minimal(base_size = 14)

    } else if (input$trend_metric == "Share reaching hurricane strength") {
      d %>%
        group_by(year) %>%
        summarise(pct = mean(peak_wind >= 64) * 100, .groups = "drop") %>%
        ggplot(aes(year, pct)) +
        geom_col(fill = "#7e03a8") +
        geom_smooth(method = "loess", formula = y ~ x, se = FALSE,
                    color = "#f89441") +
        labs(title = "Share of storms reaching hurricane strength",
             x = NULL, y = "% of storms") +
        theme_minimal(base_size = 14)

    } else {
      d %>%
        count(year, intensity) %>%
        ggplot(aes(year, n, fill = intensity)) +
        geom_col() +
        scale_fill_viridis_d(option = "plasma", end = 0.85, name = NULL) +
        labs(title = "Storms per year, by peak intensity",
             x = NULL, y = "Number of storms") +
        theme_minimal(base_size = 14) +
        theme(legend.position = "bottom")
    }
  })

  # ---- Seasonality ----
  output$season_plot <- renderPlot({
    base <- storms_df %>%
      distinct(year, month, name)

    if (input$season_group == "Decade") {
      d <- base %>%
        mutate(group = floor(year / 10) * 10) %>%
        count(group, month) %>%
        complete(group, month = 1:12, fill = list(n = 0))
      ylab <- "Decade"
    } else {
      d <- base %>%
        count(group = year, month) %>%
        complete(group, month = 1:12, fill = list(n = 0))
      ylab <- "Year"
    }

    ggplot(d, aes(month, factor(group), fill = n)) +
      geom_tile(color = "white") +
      scale_fill_viridis_c(option = "plasma", name = "Storms") +
      scale_x_continuous(breaks = 1:12, labels = month.abb) +
      labs(title = "Storm season peaks in late summer",
           x = NULL, y = ylab) +
      theme_minimal(base_size = 14)
  })

  # ---- Storm explorer ----
  storm_data <- reactive({
    storms_df %>%
      filter(paste0(name, " (", year, ")") == input$storm_pick) %>%
      mutate(time = make_datetime(year, month, day, hour))
  })

  output$storm_facts <- renderUI({
    s <- storm_data()
    req(nrow(s) > 0)
    peak_row <- s[which.max(s$wind), ]
    low_pres <- suppressWarnings(min(s$pressure, na.rm = TRUE))
    HTML(paste0(
      "<br><b>Peak wind:</b> ", max(s$wind, na.rm = TRUE), " kt<br>",
      "<b>Lowest pressure:</b> ",
      ifelse(is.finite(low_pres), paste0(low_pres, " mb"), "not recorded"), "<br>",
      "<b>Peak wind reached:</b> ", format(peak_row$time, "%b %d, %Y"), "<br>",
      "<b>Observations:</b> ", nrow(s)
    ))
  })

  output$storm_plot <- renderPlot({
    s <- storm_data()
    req(nrow(s) > 0)

    pad <- 6
    p_map <- ggplot() +
      geom_polygon(data = world, aes(long, lat, group = group),
                   fill = "grey35", color = "grey20", linewidth = 0.2) +
      geom_path(data = s, aes(long, lat), color = "grey80") +
      geom_point(data = s, aes(long, lat, color = wind), size = 2.5) +
      scale_color_viridis_c(option = "plasma", name = "Wind (kt)",
                            limits = c(20, 165)) +
      coord_quickmap(xlim = range(s$long) + c(-pad, pad),
                     ylim = range(s$lat) + c(-pad, pad)) +
      labs(title = "Path", x = NULL, y = NULL) +
      theme_minimal(base_size = 14) +
      theme(panel.background = element_rect(fill = "#0b1d33", color = NA),
            panel.grid = element_blank())

    p_wind <- ggplot(s, aes(time, wind)) +
      geom_line(color = "#7e03a8", linewidth = 1) +
      geom_hline(yintercept = 96, linetype = "dashed", color = "grey40") +
      annotate("text", x = max(s$time), y = 88,
               label = "Major hurricane (96 kt)", hjust = 1, size = 3.5) +
      labs(title = "Wind", x = NULL, y = "Knots") +
      theme_minimal(base_size = 14)

    p_pres <- ggplot(s, aes(time, pressure)) +
      geom_line(color = "#f89441", linewidth = 1, na.rm = TRUE) +
      labs(title = "Pressure (lower = stronger)", x = NULL, y = "Millibars") +
      theme_minimal(base_size = 14)

    p_map | (p_wind / p_pres)
  })
}

shinyApp(ui, server)
