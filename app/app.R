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
    sliderInput("years", "Years:", min = 2024, max = 2026, value = c(2024, 2026), sep = ""),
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
              valueBoxOutput("n_crashes_box")),
      tabItem(tabName = "explorer",
              h2("Data Explorer"),
              DTOutput("detail_table")),
      tabItem(tabName = "results",
              h2("Results/Findings"),
              plotlyOutput("hour_plot")),
      tabItem(tabName = "map",
              h2("Crash Map"),
              leafletOutput("crash_map", height = 600)),
      tabItem(tabName = "about",
              h2("About the Project"),
              p("Data source: City of Chicago Traffic Crashes public dataset (processed for STAT 440). Downloaded: November 2026. Developed by Miles Maloney."))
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
    valueBox(nrow(filtered()), "Injury crashes matching your filters", icon = icon("car-crash"), color = "purple")
  })
  
  output$detail_table <- renderDT({
    req(nrow(filtered()) > 0)
    datatable(filtered(), rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
  })
  
  output$hour_plot <- renderPlotly({
    req(nrow(filtered()) > 0)
    p <- filtered() |> count(hour) |>
      ggplot(aes(x = hour, y = n)) + geom_col(fill = "lightblue") +
      labs(title = "Injury Crash Frequency by Hour of Day", x = "Hour of day", y = "Injury crashes") +
      theme_minimal()
    ggplotly(p)
  })
  
  output$crash_map <- renderLeaflet({
    req(nrow(filtered()) > 0)
    leaflet(filtered()) |>
      addProviderTiles(providers$CartoDB.Positron) |>
      addCircleMarkers(lng = ~longitude, lat = ~latitude, radius = 3, stroke = FALSE,
                       fillOpacity = 0.4, clusterOptions = markerClusterOptions())
  })
}

shinyApp(ui, server)