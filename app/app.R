
# app.R: Chicago Crash Explorer (STAT 440 final portfolio)
library(shiny)
library(tidyverse)
library(DT)
library(plotly)
library(leaflet)

### Global 
# read the 4 data files once, from public GitHub links
base_url <- "https://raw.githubusercontent.com/mmalo5/stat440-chicago-crashes/main/data/summaries/"
crash_cube <- read_csv(paste0(base_url, "crash-cube.csv"), show_col_types = FALSE) # all crashes 2018-2026, summarized
by_month <- read_csv(paste0(base_url, "by-month.csv"), show_col_types = FALSE) # monthly totals (chart 3)
by_spot <- read_csv(paste0(base_url, "by-spot.csv"), show_col_types = FALSE) # top 200 ~100 m spots
crashes_detail <- read_csv(paste0(base_url, "crashes-detail.csv"), show_col_types = FALSE) # injury crashes 2024-2026

# Chicago colors
flag_blue <- "#41B6E6"
flag_red  <- "#E4002B"
red_dark  <- "#981B1E"

# helpers
pct <- function(x) paste0(round(x*100, 1), "%") # 0.189 -> "18.9%"
fmt_hour <- function(h) { # 0-23 -> "12am", "3pm"
  case_when(h == 0 ~ "12am",
            h < 12 ~ paste0(h, "am"),
            h == 12 ~ "12pm",
            TRUE ~ paste0(h-12, "pm"))
}

# key numbers for the overview cards and charts for all crashes 2018-2026.
hour_totals <- crash_cube |>
  group_by(hour) |>
  summarize(n_crashes = sum(n_crashes), injury_crashes = sum(injury_crashes)) |>
  mutate(injury_share = injury_crashes / n_crashes)

weather_totals <- crash_cube |>
  group_by(weather_group) |>
  summarize(n_crashes = sum(n_crashes), injury_crashes = sum(injury_crashes)) |>
  mutate(injury_share = injury_crashes / n_crashes)


lighting_totals <- crash_cube |>
  filter(lighting_condition != "UNKNOWN") |> # unknown removed
  group_by(lighting_condition) |>
  summarize(n_crashes = sum(n_crashes), injury_crashes = sum(injury_crashes)) |>
  mutate(injury_share = injury_crashes / n_crashes)

busiest_hour <- hour_totals |> arrange(desc(n_crashes)) |> slice(1)
injury_peak_hour <- hour_totals |> arrange(desc(injury_crashes)) |> slice(1)
riskiest_hour <- hour_totals |> arrange(desc(injury_share)) |> slice(1)
safest_hour <- hour_totals |> arrange(injury_share) |> slice(1)

rain_share <- weather_totals |> filter(weather_group == "Rain")
rain_share <- rain_share$injury_share
clear_share <- weather_totals |> filter(weather_group == "Clear")
clear_share <- clear_share$injury_share
snow_share <- weather_totals |> filter(weather_group == "Snow/ice")
snow_share <- snow_share$injury_share

# hand-labeled cross streets for the top 10 spots (the data only lists one street)
spot_labels <- tibble(
  lat_r = c(41.751, 41.722, 41.901, 41.976, 41.791, 41.823, 41.773, 41.888, 41.871, 41.895),
  lon_r = c(-87.586, -87.585, -87.620, -87.905, -87.580, -87.685, -87.630, -87.621, -87.745, -87.746),
  intersection = c("Stony Island Ave & 79th St", "Stony Island Ave & 95th St",
                   "Lake Shore Dr NB (Oak St curve)", "O'Hare Terminal 2 roadway",
                   "Lake Shore Dr & 57th Dr", "Western Ave & Pershing Rd",
                   "Wentworth Ave & Marquette Rd", "Wacker Dr & Columbus Dr",
                   "Cicero Ave & Lexington St", "Cicero Ave & Chicago Ave"),
  detail = c("Near Skyway exit & entrance", "Near I-94 exit & entrance",
             "Sharp curve near Oak Street Beach", "Could include departures and arrivals decks",
             "Could include NB and SB Lake Shore Dr", "Divided lanes under train tracks",
             "Divided lanes merge", "Could include Upper and Lower Wacker",
             "Near I-290 exit ramp", "Both streets have multiple lanes"))

# top 10 spots by injury crashes, with the labels joined on
top_spots <- by_spot |>
  arrange(desc(injury_crashes)) |>
  slice(1:10) |>
  left_join(spot_labels, by = c("lat_r", "lon_r"))

# choices for the Results pulldowns
weather_choices <- sort(unique(crash_cube$weather_group))
lighting_choices <- c("All", sort(unique(crash_cube$lighting_condition)))
day_choices <- c("All days", "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
type_choices <- c("All crash types", sort(unique(crash_cube$crash_type_group)))
street_choices <- c("All streets", sort(unique(crashes_detail$street_name)))

### UI
ui <- navbarPage(
  title = "Chicago Crash Explorer",
  header = tags$head(
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Source+Sans+3:wght@400;600;700;800&display=swap"),
    tags$style(HTML("
      .navbar > .container-fluid,
      body > .container-fluid > .tab-content {
        max-width: 1280px; margin-left: auto; margin-right: auto;
        padding-left: 24px; padding-right: 24px;
      }
      .navbar-default { background: #41B6E6; border: none; }
      .navbar-default .navbar-brand { color: #003C68; font-weight: 800; font-size: 22px; }
      .navbar-default .navbar-nav > li > a { color: #003C68; font-weight: 600; font-size: 16px; }
      .navbar-default .navbar-nav > li > a:hover,
      .navbar-default .navbar-nav > li > a:focus { color: #003C68; background: rgba(255,255,255,.3); }
      .navbar-default .navbar-nav > .active > a,
      .navbar-default .navbar-nav > .active > a:hover,
      .navbar-default .navbar-nav > .active > a:focus {
        color: #003C68; background: transparent;
        box-shadow: inset 0 -4px 0 #003C68; font-weight: 800;
      }
      body { font-family: 'Source Sans 3', 'Helvetica Neue', Arial, sans-serif;
             font-size: 16px; line-height: 1.5; color: #1a1a1a; }
      h1, h2, h3, h4 { font-weight: 800; color: #000; letter-spacing: -0.2px; }
      h2 { font-size: 32px; margin-top: 24px; }
      h3 { font-size: 22px; margin-top: 32px; }
      h5 { font-weight: 700; text-transform: uppercase; letter-spacing: 1px; }
      .fact-row { display: flex; flex-wrap: wrap; }
      .fact-row > [class*='col-'] { display: flex; }
      .fact { flex: 1; border: none; border-radius: 0; box-shadow: none;
              padding: 22px; margin-bottom: 20px; }
      .fact h2 { font-size: 52px; font-weight: 800; margin: 6px 0; }
      .fact h5 { margin: 0; font-size: 18px; }
      .fact-where { background: #E4002B; color: #fff; }
      .fact-when  { background: #fdb81e; color: #000; }
      .fact-cond  { background: #005899; color: #fff; }
      .fact-where h2, .fact-cond h2 { color: #fff; }
      .marker-cluster-small, .marker-cluster-medium, .marker-cluster-large
        { background-color: rgba(164,213,238,.6) !important; }
      .marker-cluster-small div, .marker-cluster-medium div, .marker-cluster-large div
        { background-color: rgba(0,117,187,.85) !important; color: #fff; font-weight: 700; }
      table.dataTable thead th { background: #f1f1f1; font-weight: 700; }
      .nav-tabs > li.active > a { font-weight: 700; border-top: 3px solid #0075BB; }
    "))
  ),
  
  # Page 1: Overview (no sidebar)
  tabPanel("Overview",
           p(strong("CHICAGO TRAFFIC CRASHES · 2018 - NOV 2026")),
           h2("Where, when, and under what conditions vehicle crashes resulted in injuries"),
           p("Use the tabs above to explore charts, a crash map, and the data behind them."),
           fluidRow(class = "fact-row",
                    column(4, wellPanel(class = "fact fact-where",
                                        h5(icon("location-dot"), " Where?"),
                                        h2(top_spots$injury_crashes[1]),
                                        p(paste0("injury crashes near ", top_spots$intersection[1], ", the most of any location in the city (2018-2026).")))),
                    column(4, wellPanel(class = "fact fact-when",
                                        h5(icon("clock"), " When?"),
                                        h2(fmt_hour(busiest_hour$hour)),
                                        p(paste0("is the busiest hour for crashes. Injury crashes peak at ",
                                                 fmt_hour(injury_peak_hour$hour), ".")))),
                    column(4, wellPanel(class = "fact fact-cond",
                                        h5(icon("cloud-sun-rain"), " Which conditions?"),
                                        h2(pct(rain_share)),
                                        p(paste0("of crashes in rain involve an injury, vs ", pct(clear_share),
                                                 " in clear weather and ", pct(snow_share), " in snow/ice."))))),
           p("Charts and cards use all of the 977,907 crashes from 2018-2026. The map and crash table show the injury crashes from 2024-2026."),
           hr(),
           h3("Where injury crashes happen most"),
           plotlyOutput("spots_bars"),
           p("Injury crashes from 2018-2026. Cross streets were found manually, hover over a bar for details. 6 of 10 are near expressway ramps or road-design changes."),
           hr(),
           h3("Conditions linked to a higher share of injuries"),
           fluidRow(
             column(6, plotlyOutput("weather_bars")),
             column(6, plotlyOutput("lighting_bars"))),
           p("Share of crashes with an injury from all crashes 2018-2026. Unknown categories were removed.")),

  
  # Page 2: Results/Findings (sidebar = years + weather, used by every chart on this page)
  tabPanel("Results/Findings",
           sidebarLayout(
             sidebarPanel(width = 3,
                          sliderInput("res_years", "Years:", min = 2018, max = 2026,
                                      value = c(2018, 2026), step = 1, sep = ""),
                          checkboxGroupInput("res_weather", "Weather:",
                                             choices = weather_choices, selected = weather_choices),
                          p("Note: 2026 includes Jan-Nov only")),
             mainPanel(width = 9,
                       h3("When crashes happen, and when injuries occur"),
                       fluidRow(
                         column(4, selectInput("res_day", "Day of week:", choices = day_choices)),
                         column(4, selectInput("res_type", "Crash type:", choices = type_choices)),
                         column(4, selectInput("res_lighting", "Lighting:", choices = lighting_choices))),
                       h4("Crashes and injury crashes both peak in the late afternoon"),
                       plotlyOutput("hour_bars"),
                       textOutput("hour_text"),
                       h4("Fewer crashes happen at night, but a larger share of them injure someone"),
                       plotlyOutput("share_line"),
                       textOutput("share_text"),
                       p("With narrow filters, points during the night may only have a few crashes and may jump around."),
                       hr(),
                       h3("How crashes changed over time"),
                       p("This chart uses the filters on the sidebar: Years and Weather."),
                       radioButtons("res_measure", "Show:", choices = c("Crashes", "Injury share"), inline = TRUE),
                       plotlyOutput("month_line"),
                       p("There is a noticeable drop in Spring 2020 around the time of the pandemic's stay-at-home order."),
                       p("November 2026 is left out because it only has data through November 21st.")
             ))),
  
  # Page 3: Crash Map (sidebar, no year slider)
  tabPanel("Crash Map",
           sidebarLayout(
             sidebarPanel(width = 3,
                          radioButtons("map_time", "Time of day:", choices = c("All", "Day (6am-6pm)", "Night")),
                          selectizeInput("map_street", "Street:", choices = street_choices),
                          p("Injury crashes from 2024-2026: numbered circles = groups, color = group size, red circles = top 200 spots from 2018-2026. Hover over a red circle to see the street.")),
             mainPanel(width = 9,
                       leafletOutput("crash_map", height = 800)))),
  
  # Page 4: Data Explorer (no sidebar; DT filters)
  tabPanel("Data Explorer",
           h2("Data Explorer"),
           p("Search, filter, and sort the data behind the charts and map."),
           tabsetPanel(
             tabPanel("Injury crashes (2024-2026)", DTOutput("detail_table")),
             tabPanel("Most dangerous spots (2018-2026)",
                      p("Locations are rounded to a ~100 m grid (a proxy for intersections)."),
                      DTOutput("spots_table")))),
  
  # Page 5: About
  tabPanel("About",
           h2("About the Project"),
           h4("Data source"),
           p("City of Chicago, Traffic Crashes - Crashes (Chicago Data Portal): ",
             tags$a("data.cityofchicago.org/d/85ca-t3if", href = "https://data.cityofchicago.org/d/85ca-t3if"),
             ". Downloaded November 22, 2026."),
           h4("How the data was prepared (ETL)"),
           tags$ul(
             tags$li("Raw file: 1,115,837 crashes × 49 columns, stored as a GitHub Release."),
             tags$li("Filtered to Jan 1, 2018 to Nov 21, 2026 (977,907 crashes); no duplicate crash IDs; text columns split into lookup tables."),
             tags$li("Summary tables built in R (app-data.R) and read by this app from public GitHub links.")
           ),
           h4("Limitations"),
           tags$ul(
             tags$li("45.1% of crashes have an unknown or 'not applicable' cause."),
             tags$li("Crashes without coordinates (mostly O'Hare roads and expressways) are not on the map."),
             tags$li("The map and crash table show injury crashes from 2024-2026 only, to keep the map fast."),
             tags$li("Cross streets for the top 10 spots were looked up by hand; the data lists only one street per crash."),
             tags$li("Results are descriptive associations, not causes; injury share does not account for traffic volume.")
           ),
           h4("Future plans"),
           tags$ul(
             tags$li("Let the viewer choose a year range on the map."),
             tags$li("Add historic traffic volume data to compare crash rates.")
           ),
           h4("Tools"),
           p("R: tidyverse, shiny, DT, plotly, leaflet. Code: ",
             tags$a("github.com/mmalo5/stat440-chicago-crashes", href = "https://github.com/mmalo5/stat440-chicago-crashes")),
           p("Developed by Miles Maloney, STAT 440 (Statistical Data Management), University of Illinois.")
  )
)

### Server
server <- function(input, output) {
  
  # Results: cube filtered by the sidebar + pulldowns
  cube_filtered <- reactive({
    d <- crash_cube |>
      filter(year >= input$res_years[1], year <= input$res_years[2],
             weather_group %in% input$res_weather)
    if (input$res_lighting != "All") d <- d |> filter(lighting_condition == input$res_lighting)
    if (input$res_day != "All days") d <- d |> filter(weekday == input$res_day)
    if (input$res_type != "All crash types") d <- d |> filter(crash_type_group == input$res_type)
    d
  })
  
  # totals by hour for the current filters (share computed AFTER filtering)
  hour_summary <- reactive({
    cube_filtered() |>
      group_by(hour) |>
      summarize(n_crashes = sum(n_crashes), injury_crashes = sum(injury_crashes)) |>
      mutate(injury_share = injury_crashes / n_crashes)
  })
  
  # Chart 1: all crashes vs injury crashes by hour (side-by-side bars)
  output$hour_bars <- renderPlotly({
    req(nrow(hour_summary()) > 0)
    p <- hour_summary() |>
      pivot_longer(c(n_crashes, injury_crashes), names_to = "type", values_to = "count") |>
      mutate(type = if_else(type == "n_crashes", "All crashes", "Injury crashes")) |>
      ggplot(aes(x = hour, y = count, fill = type, text = paste0(fmt_hour(hour), " · ", type, ": ", scales::comma(count)))) +
      geom_col(position = "dodge") +
      scale_fill_manual(values = c("All crashes" = flag_blue, "Injury crashes" = flag_red)) +
      scale_x_continuous(breaks = seq(0, 21, by = 3), labels = fmt_hour(seq(0, 21, by = 3))) +
      scale_y_continuous(labels = scales::comma) +
      labs(x = "Hour of day (CT)", y = "Crashes", fill = NULL) +
      theme_minimal()
    ggplotly(p, tooltip = "text") |> config(displayModeBar = FALSE)
  })
  
  output$hour_text <- renderText({
    req(nrow(hour_summary()) > 0)
    top_all <- hour_summary() |> arrange(desc(n_crashes)) |> slice(1)
    top_inj <- hour_summary() |> arrange(desc(injury_crashes)) |> slice(1)
    paste0("For the selected filters, crashes peak at ", fmt_hour(top_all$hour),
           " and injury crashes peak at ", fmt_hour(top_inj$hour), ".")
  })
  
  # Chart 2: share of crashes with an injury by hour (y-axis starts at 0)
  output$share_line <- renderPlotly({
    req(nrow(hour_summary()) > 0)
    top_y <- max(0.25, max(hour_summary()$injury_share))   # at least 0-25%, taller if a filter needs it
    p <- ggplot(hour_summary(), aes(x = hour, y = injury_share)) +
      geom_line(color = flag_red) +
      geom_point(aes(text = paste0(fmt_hour(hour), ": ", pct(injury_share))), color = flag_red) +
      scale_y_continuous(limits = c(0, top_y), labels = scales::percent) +
      scale_x_continuous(breaks = seq(0, 21, by = 3), labels = fmt_hour(seq(0, 21, by = 3))) +
      labs(x = "Hour of day (CT)", y = "Share of crashes with an injury") +
      theme_minimal()
    ggplotly(p, tooltip = "text") |> config(displayModeBar = FALSE)
  })
  
  output$share_text <- renderText({
    req(nrow(hour_summary()) > 0)
    high <- hour_summary() |> arrange(desc(injury_share)) |> slice(1)
    low  <- hour_summary() |> arrange(injury_share) |> slice(1)
    paste0("Out of every 100 crashes at ", fmt_hour(high$hour), ", about ",
           round(high$injury_share * 100), " injure someone. At ", fmt_hour(low$hour),
           ", it is about ", round(low$injury_share * 100), ".")
  })
  
  # Chart 3: monthly totals, filtered by the sidebar only (years + weather)
  output$month_line <- renderPlotly({
    d <- by_month |>
      filter(year(month) >= input$res_years[1], year(month) <= input$res_years[2],
             weather_group %in% input$res_weather,
             month != as.Date("2026-11-01")) |>   # Nov 2026 is left out because it only has data through Nov 21.
      group_by(month) |>
      summarize(n_crashes = sum(n_crashes), injury_crashes = sum(injury_crashes)) |>
      mutate(injury_share = injury_crashes / n_crashes)
    req(nrow(d) > 0)
    if (input$res_measure == "Crashes") {
      p <- ggplot(d, aes(x = month, y = n_crashes, group = 1, text = paste0(format(month, "%b %Y"), ": ", scales::comma(n_crashes)))) +
        geom_line(color = flag_blue) +
        scale_y_continuous(limits = c(0, NA), labels = scales::comma) +
        labs(x = NULL, y = "Crashes per Month")
    } else {
      p <- ggplot(d, aes(x = month, y = injury_share, group = 1, text = paste0(format(month, "%b %Y"), ": ", pct(injury_share)))) +
        geom_line(color = flag_red) +
        scale_y_continuous(limits = c(0, NA), labels = scales::percent) +
        labs(x = NULL, y = "Share with an injury")
    }
    ggplotly(p + theme_minimal(), tooltip = "text") |> config(displayModeBar = FALSE)
  })
  
  # top 10 locations by injury crashes (static)
  output$spots_bars <- renderPlotly({
    p <- ggplot(top_spots, aes(x = reorder(intersection, injury_crashes), y = injury_crashes, text = paste0(intersection, ": ", injury_crashes, " injury crashes<br>", detail))) +
      geom_col(fill = red_dark) + 
      coord_flip() + labs(x = NULL, y = "Injury crashes (2018-2026)") +
      theme_minimal()
    ggplotly(p, tooltip = "text") |> config(displayModeBar = FALSE)
  })
  
  # injury share by weather static chart
  output$weather_bars <- renderPlotly({
    p <- weather_totals |>
      filter(weather_group != "Other/unknown") |>
      ggplot(aes(x = reorder(weather_group, injury_share), y = injury_share, text = paste0(weather_group, ": ", pct(injury_share)))) +
      geom_col(fill = flag_red) +
      coord_flip() + scale_y_continuous(labels = scales::percent) +
      labs(x = NULL, y = "Share of crashes with an injury", title = "Weather") +
      theme_minimal()
    ggplotly(p, tooltip = "text") |> config(displayModeBar = FALSE)
  })
  
  # injury share by lighting static chart
  output$lighting_bars <- renderPlotly({
    p <- lighting_totals |>
      ggplot(aes(x = reorder(lighting_condition, injury_share), y = injury_share, text = paste0(lighting_condition, ": ", pct(injury_share)))) +
      geom_col(fill = flag_red) + coord_flip() + scale_y_continuous(labels = scales::percent) +
      labs(x = NULL, y = "Share of crashes with an injury", title = "Lighting") +
      theme_minimal()
    ggplotly(p, tooltip = "text") |> config(displayModeBar = FALSE)
  })

  # Map: injury crashes filtered by time of day + street search
  map_filtered <- reactive({
    d <- crashes_detail
    if (input$map_time == "Day (6am-6pm)") {
      d <- d |> filter(hour >= 6 & hour <= 17)
    } else if (input$map_time == "Night") {
      d <- d |> filter(hour < 6 | hour > 17)
    }
    if (input$map_street != "All streets") d <- d |> filter(street_name == input$map_street)
    d
  })
  
  output$crash_map <- renderLeaflet({
    req(nrow(map_filtered()) > 0)
    leaflet(map_filtered(), options = leafletOptions(maxZoom = 16)) |>
      setView(lng = -87.68, lat = 41.84, zoom = 12) |>
      addProviderTiles(providers$Esri.WorldGrayCanvas, group = "Gray (default)") |>
      addTiles(group = "Streets & labels") |>
      addCircleMarkers(lng = ~longitude, lat = ~latitude, radius = 3, stroke = FALSE,
                       color = flag_blue, fillOpacity = 0.6,
                       popup = ~paste0("<b>", street_name, "</b><br>",
                                       format(crash_date, "%Y-%m-%d %H:%M"), "<br>",
                                       first_crash_type, "<br>Injuries: ", injuries_total),
                       clusterOptions = markerClusterOptions(),
                       group = "Injury crashes 2024-2026") |>
      addCircles(data = by_spot, lng = ~lon_r, lat = ~lat_r, label = ~street,
                 radius = ~injury_crashes * 2, color = red_dark, weight = 1, fillOpacity = 0.4,
                 popup = ~paste0("<b>", street, "</b><br>Injury crashes: ", injury_crashes,
                                 "<br>Total crashes: ", n_crashes,
                                 "<br>Injury share: ", pct(injury_share)),
                 group = "Most dangerous spots") |>
      addLayersControl(baseGroups = c("Gray (default)", "Streets & labels"),
                       overlayGroups = c("Injury crashes 2024-2026", "Most dangerous spots"),
                       options = layersControlOptions(collapsed = FALSE)) |>
      addLegend(position = "bottomright", colors = c(flag_blue, red_dark),
                labels = c("Injury crash (zoom in)", "Top-200 spot (2018-2026)"),
                title = "Map layers")
  })
  
  # Data Explorer: crash table with a filter box over each column
  output$detail_table <- renderDT({
    table_data <- crashes_detail |>
      mutate(crash_date = format(crash_date, "%Y-%m-%d %H:%M")) |>
      select(crash_date, weekday, street_name, weather_condition,
             lighting_condition, first_crash_type, injuries_total)
    datatable(table_data, rownames = FALSE, filter = "top", class = "compact stripe hover",
              colnames = c("Date/time", "Weekday", "Street", "Weather",
                           "Lighting", "Crash type", "Injuries"),
              options = list(pageLength = 10, scrollX = TRUE, order = list(list(0, "desc"))))
  })
  
  # Data Explorer: top spots, share as a rounded % number (sorts correctly)
  output$spots_table <- renderDT({
    spots <- by_spot |>
      arrange(desc(injury_crashes)) |>
      mutate(injury_share = round(injury_share * 100, 1)) |>
      select(street, lat_r, lon_r, n_crashes, injury_crashes, injury_share)
    datatable(spots, rownames = FALSE, class = "compact stripe hover",
              colnames = c("Nearest street", "Latitude", "Longitude",
                           "Crashes", "Injury crashes", "Injury share (%)"),
              options = list(pageLength = 10))
  })
}

shinyApp(ui, server)