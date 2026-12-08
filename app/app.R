# app.R: Chicago Traffic Crashes dashboard (STAT 440 final portfolio)
library(shiny)
library(shinydashboard)
library(tidyverse)
library(DT)
library(plotly)
library(leaflet)

# ===== GLOBAL: read app data once, from public GitHub Raw links =====
base_url <- "https://raw.githubusercontent.com/mmalo5/stat440-chicago-crashes/main/data/summaries/"
crashes_detail <- read_csv(paste0(base_url, "crashes-detail.csv"), show_col_types = FALSE)   # injury crashes, 2024+
by_hour        <- read_csv(paste0(base_url, "by-hour.csv"), show_col_types = FALSE)
by_weather     <- read_csv(paste0(base_url, "by-weather.csv"), show_col_types = FALSE)
by_spot        <- read_csv(paste0(base_url, "by-spot.csv"), show_col_types = FALSE)
by_street      <- read_csv(paste0(base_url, "by-street.csv"), show_col_types = FALSE)

# ===== Key numbers for the findings (computed from the summary files, all crashes 2018-2026) =====
pct <- function(x) paste0(round(x * 100, 1), "%")   # helper: 0.189 -> "18.9%"

# helper: hour 0-23 -> "12am", "3pm", etc. (CT in Chicago)
fmt_hour <- function(h) {
  case_when(h == 0  ~ "12am",
            h < 12  ~ paste0(h, "am"),
            h == 12 ~ "12pm",
            TRUE ~ paste0(h - 12, "pm"))
}

busiest_hour  <- by_hour |> slice_max(n_crashes,    n = 1, with_ties = FALSE)
riskiest_hour <- by_hour |> slice_max(injury_share, n = 1, with_ties = FALSE)
safest_hour   <- by_hour |> slice_min(injury_share, n = 1, with_ties = FALSE)

rain_share  <- by_weather |> filter(weather_condition == "RAIN")  |> pull(injury_share)
clear_share <- by_weather |> filter(weather_condition == "CLEAR") |> pull(injury_share)
snow_share  <- by_weather |> filter(weather_condition == "SNOW") |> pull(injury_share)

top_spot <- by_spot |> slice_max(injury_crashes, n = 1, with_ties = FALSE)

# ===== UI =====
ui <- dashboardPage(
  dashboardHeader(title = "Chicago Crash Explorer"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Overview",         tabName = "overview", icon = icon("list")),
      menuItem("Data Explorer",    tabName = "explorer", icon = icon("table")),
      menuItem("Results/Findings", tabName = "results",  icon = icon("chart-bar")),
      menuItem("Crash Map",        tabName = "map",      icon = icon("map")),
      menuItem("About",            tabName = "about",    icon = icon("circle-info"))
    ),
    # --- 4+ inputs (apply to every tab through ONE shared reactive) ---
    sliderInput("years", "Years (2026 = Jan-Nov only):",
                min = 2024, max = 2026, value = c(2024, 2026),
                step = 1, ticks = FALSE, sep = ""),
    checkboxGroupInput("weather", "Weather:",
                       choices = sort(unique(crashes_detail$weather_condition)),
                       selected = sort(unique(crashes_detail$weather_condition))),
    selectInput("lighting", "Lighting:",
                choices = c("All", sort(unique(crashes_detail$lighting_condition)))),
    radioButtons("time_of_day", "Time of day:", choices = c("All", "Day (6am-6pm)", "Night")),
    textInput("street", "Search street name:", placeholder = "e.g. WESTERN")
  ),
  dashboardBody(
    tabItems(
      tabItem(tabName = "overview",
              h2("Chicago Traffic Crashes Dashboard Overview"),
              p("Explore injury crash trends across Chicago from 2024 to 2026. Use the sidebar filters to explore how weather, lighting, time of day, and location relate to when and where injury crashes happen."),
              h4("Guiding questions"),
              tags$ul(
                tags$li("Where: Which locations in Chicago have the most injury crashes?"),
                tags$li("Which conditions: How do weather and lighting relate to whether a crash causes an injury?"),
                tags$li("When: At what times of day do injury crashes happen most, and when is injury risk highest?")
              ),
              fluidRow(
                valueBoxOutput("n_crashes_box",  width = 4),
                valueBoxOutput("n_injuries_box", width = 4),
                valueBoxOutput("top_type_box",   width = 4)
              )),
      tabItem(tabName = "explorer",
              h2("Data Explorer"),
              tabsetPanel(
                tabPanel("Injury crashes (filtered)",
                         DTOutput("detail_table")),
                tabPanel("Most dangerous spots",
                         p("Locations are rounded to a ~100 m grid (a proxy for intersections). Uses all crashes 2018-2026; not affected by the sidebar filters."),
                         DTOutput("spots_table"))
              )),
      tabItem(tabName = "results",
              h2("Results/Findings"),
              fluidRow(
                box(width = 6, plotlyOutput("hour_plot"), textOutput("hour_summary")),
                box(width = 6, plotlyOutput("share_plot"),
                    p("Injury share uses all 977,907 crashes (2018-2026) and is not affected by the filters."))
              ),
              h3("Key findings"),
              tags$ol(
                tags$li(paste0("When: Crashes are most common at ", fmt_hour(busiest_hour$hour),
                               " (", format(busiest_hour$n_crashes, big.mark = ","), " crashes), but the share causing an injury is highest at ",
                               fmt_hour(riskiest_hour$hour), " (", pct(riskiest_hour$injury_share), ") vs. ",
                               pct(safest_hour$injury_share), " at ", fmt_hour(safest_hour$hour), ".")),
                tags$li(paste0("Conditions: Rain is associated with a higher injury share (", pct(rain_share),
                               ") than clear weather (", pct(clear_share), "); snow is lower (",
                               pct(snow_share), "), possibly because drivers slow down.")),
                tags$li(paste0("Where: ", top_spot$street, " had the most injury crashes of any ~100 m spot (",
                               top_spot$injury_crashes, " injury crashes, 2018-2026)."))
              )),
      tabItem(tabName = "map",
              h2("Crash Map"),
              p("Blue clusters = injury crashes 2024-2026 matching your filters (click a cluster to zoom, a point for details).
                 Red circles = the 200 most dangerous ~100 m spots, 2018-2026, sized by injury crashes (not affected by filters).
                 Crashes without coordinates are not shown."),
              leafletOutput("crash_map", height = 600)),
      tabItem(tabName = "about",
              h2("About the Project"),
              h4("Data source"),
              p("City of Chicago, Traffic Crashes - Crashes (Chicago Data Portal): ",
                tags$a("data.cityofchicago.org/d/85ca-t3if", href = "https://data.cityofchicago.org/d/85ca-t3if", target = "_blank"),
                ". Downloaded November 22, 2026."),
              h4("How the data was prepared (ETL)"),
              tags$ul(
                tags$li("Raw file: 1,115,837 crashes × 49 columns, stored as a GitHub Release."),
                tags$li("Filtered to Jan 1, 2018 to Nov 21, 2026 (977,907 crashes); no duplicate crash IDs; coded columns joined to lookup tables."),
                tags$li("Summary tables built in R (app-data.R) and read by this app from public GitHub links.")
              ),
              h4("Limitations"),
              tags$ul(
                tags$li("45.1% of crashes have an unknown or 'not applicable' cause."),
                tags$li("Crashes without coordinates (mostly O'Hare roads and expressways) are not on the map."),
                tags$li("Results are descriptive associations, not causes; injury share does not account for traffic volume.")
              ),
              h4("Tools"),
              p("R: tidyverse, shiny, shinydashboard, DT, plotly, leaflet. Code: ",
                tags$a("github.com/mmalo5/stat440-chicago-crashes", href = "https://github.com/mmalo5/stat440-chicago-crashes", target = "_blank")),
              p("Developed by Miles Maloney, STAT 440 (Statistical Data Management), University of Illinois."))
    )
  )
)

# ===== SERVER =====
server <- function(input, output, session) {
  
  # ONE shared filtered dataset that every output uses
  filtered <- reactive({
    data <- crashes_detail |>
      filter(year(crash_date) >= input$years[1],
             year(crash_date) <= input$years[2],
             weather_condition %in% input$weather)
    
    # 1. Lighting filter
    if (input$lighting != "All") {
      data <- data |> filter(lighting_condition == input$lighting)
    }
    
    # 2. Time of day filter: "Day" = hours 6-17 (6:00am-5:59pm), "Night" = all other hours
    if (input$time_of_day == "Day (6am-6pm)") {
      data <- data |> filter(hour >= 6 & hour <= 17)
    } else if (input$time_of_day == "Night") {
      data <- data |> filter(hour < 6 | hour > 17)
    }
    
    # 3. Street search filter (case-insensitive search)
    if (!is.null(input$street) && input$street != "") {
      data <- data |> filter(str_detect(str_to_upper(street_name), fixed(str_to_upper(input$street))))
    }
    
    data
  })
  
  output$n_crashes_box <- renderValueBox({
    valueBox(format(nrow(filtered()), big.mark = ","), "Injury crashes matching your filters", icon = icon("car-crash"), color = "purple")  
    })
  
  # Box 2: total people injured in the filtered crashes
  output$n_injuries_box <- renderValueBox({
    valueBox(format(sum(filtered()$injuries_total, na.rm = TRUE), big.mark = ","),
             "People injured", icon = icon("user-injured"), color = "red")
  })
  
  # Box 3: most common first crash type under the current filters
  output$top_type_box <- renderValueBox({
    req(nrow(filtered()) > 0)
    top_type <- filtered() |>
      count(first_crash_type, sort = TRUE) |>
      slice(1)
    valueBox(tags$p(top_type$first_crash_type, style = "font-size: 60%"),
             "Most common crash type", icon = icon("car-side"), color = "orange")
  })
  
  # Table 1: filtered injury crashes with readable columns
  output$detail_table <- renderDT({
    req(nrow(filtered()) > 0)
    table_data <- filtered() |>
      mutate(crash_date = format(crash_date, "%Y-%m-%d %H:%M")) |>   # drop the misleading "Z"
      select(crash_date, weekday, street_name, weather_condition,
             lighting_condition, first_crash_type, injuries_total)
    datatable(table_data, rownames = FALSE,
              colnames = c("Date/time", "Weekday", "Street", "Weather",
                           "Lighting", "Crash type", "Injuries"),
              options = list(pageLength = 10, scrollX = TRUE))
  })
  
  # Table 2: top spots ranked by injury crashes (summary file, not filtered)
  output$spots_table <- renderDT({
    # Step 1: build the data (lat/lon show that repeated street names are different spots)
    spots <- by_spot |>
      arrange(desc(injury_crashes)) |>
      select(street, lat_r, lon_r, n_crashes, injury_crashes, injury_share)
    
    # Step 2: display it (column 6 = injury share, shown as %)
    datatable(spots, rownames = FALSE,
              colnames = c("Nearest street", "Latitude", "Longitude",
                           "Number of Crashes", "Injury Crashes", "Injury Share"),
              options = list(pageLength = 10)) |>
      formatPercentage(6, digits = 1)
  })
  
  output$hour_plot <- renderPlotly({
    req(nrow(filtered()) > 0)
    p <- filtered() |> count(hour) |>
      ggplot(aes(x = hour, y = n)) + geom_col(fill = "lightblue") +
      scale_x_continuous(breaks = seq(0, 21, by = 3), labels = fmt_hour(seq(0, 21, by = 3))) +
      labs(title = "Injury crashes peak in the afternoon", x = "Hour of day (CT)", y = "Injury crashes") +
      theme_minimal()
    ggplotly(p) |> config(displayModeBar = FALSE)
  })
  
  # Text under plot 1: peak hour under the current filters
  output$hour_summary <- renderText({
    req(nrow(filtered()) > 0)
    peak <- filtered() |> count(hour, sort = TRUE) |> slice(1)
    paste0("Under your filters, injury crashes peak at ", fmt_hour(peak$hour),
           " with ", format(peak$n, big.mark = ","), " crashes.")
  })
  
  # Plot 2: share of ALL crashes (2018-2026) that caused an injury, by hour (summary file, unfiltered)
  output$share_plot <- renderPlotly({
    p <- by_hour |>
      ggplot(aes(x = hour, y = injury_share)) +
      geom_line(color = "darkred") + geom_point(color = "darkred") +
      scale_y_continuous(labels = scales::percent) +
      scale_x_continuous(breaks = seq(0, 21, by = 3), labels = fmt_hour(seq(0, 21, by = 3))) +
      labs(title = "Injury risk is highest late at night",
           x = "Hour of day (CT)", y = "Share of crashes with an injury") +
      theme_minimal()
    ggplotly(p) |> config(displayModeBar = FALSE)
  })
  
  # Map: filtered injury crashes (clustered) + top dangerous spots layer (summary file)
  output$crash_map <- renderLeaflet({
    req(nrow(filtered()) > 0)
    leaflet(filtered(), options = leafletOptions(maxZoom = 16)) |>
      addProviderTiles(providers$Esri.WorldGrayCanvas, group = "Gray (default)") |>   # free, no API key
      addTiles(group = "Streets & labels") |>   
      # Layer 1: individual injury crashes (filtered), with popups
      addCircleMarkers(lng = ~longitude, lat = ~latitude, radius = 3, stroke = FALSE,
                       color = "steelblue", fillOpacity = 0.5,
                       popup = ~paste0("<b>", street_name, "</b><br>",
                                       format(crash_date, "%Y-%m-%d %H:%M"), "<br>",
                                       first_crash_type, "<br>Injuries: ", injuries_total),
                       clusterOptions = markerClusterOptions(),
                       group = "Injury crashes (filtered)") |>
      # Layer 2: top 200 spots, circle size = injury crashes (radius in meters)
      addCircles(data = by_spot, lng = ~lon_r, lat = ~lat_r,
                 radius = ~injury_crashes * 2, color = "firebrick", weight = 1, fillOpacity = 0.4,
                 popup = ~paste0("<b>", street, "</b><br>Injury crashes: ", injury_crashes,
                                 "<br>Total crashes: ", n_crashes,
                                 "<br>Injury share: ", pct(injury_share)),
                 group = "Most dangerous spots") |>
      # Let users turn each layer on/off, and explain the colors
      addLayersControl(baseGroups    = c("Gray (default)", "Streets & labels"),
                       overlayGroups = c("Injury crashes (filtered)", "Most dangerous spots"),
                       options = layersControlOptions(collapsed = FALSE)) |>
      addLegend(position = "bottomright", colors = c("steelblue", "firebrick"),
                labels = c("Injury crash (2024-2026, filtered)", "Top-200 spot (2018-2026)"),
                title = "Map layers")
  })
}

shinyApp(ui, server)