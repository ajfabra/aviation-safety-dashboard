# loading libraries
pacman::p_load(shiny, shinydashboard, dplyr, ggplot2, tidyr, 
               stringr, lubridate, scales, 
               leaflet, sf, maps, viridis, DT)



# loading deployment data, three key .rds files for app functionality
df_clean <- readRDS("df_clean_app.rds")
weather_monthly_clean <- readRDS("weather_monthly_clean_app.rds")
accident_weather_daily <- readRDS("accident_weather_daily_app.rds")

if (!"state_abbr" %in% names(weather_monthly_clean)) {
  weather_monthly_clean <- weather_monthly_clean %>%
    mutate(state_abbr = state)
}

if (!"state_abbr" %in% names(accident_weather_daily)) {
  accident_weather_daily <- accident_weather_daily %>%
    mutate(state_abbr = state)
}

### lookups and standardization of observational values
state_lookup <- tibble(
  state_abbr = state.abb,
  state_name = state.name
) %>%
  mutate(
    state_abbr = str_to_upper(state_abbr),
    state_name = str_to_title(state_name)
  )

state_name_to_abbr <- setNames(state.abb, state.name)
state_abbr_to_name <- setNames(state.name, state.abb)


region_lookup <- c(
  "AL" = "South", "AK" = "West", "AZ" = "West", "AR" = "South",
  "CA" = "West", "CO" = "West", "CT" = "Northeast", "DE" = "South",
  "FL" = "South", "GA" = "South", "HI" = "West", "ID" = "West",
  "IL" = "Midwest", "IN" = "Midwest", "IA" = "Midwest", "KS" = "Midwest",
  "KY" = "South", "LA" = "South", "ME" = "Northeast", "MD" = "South",
  "MA" = "Northeast", "MI" = "Midwest", "MN" = "Midwest", "MS" = "South",
  "MO" = "Midwest", "MT" = "West", "NE" = "Midwest", "NV" = "West",
  "NH" = "Northeast", "NJ" = "Northeast", "NM" = "West", "NY" = "Northeast",
  "NC" = "South", "ND" = "Midwest", "OH" = "Midwest", "OK" = "South",
  "OR" = "West", "PA" = "Northeast", "RI" = "Northeast", "SC" = "South",
  "SD" = "Midwest", "TN" = "South", "TX" = "South", "UT" = "West",
  "VT" = "Northeast", "VA" = "South", "WA" = "West", "WV" = "South",
  "WI" = "Midwest", "WY" = "West", "DC" = "South"
)

### map geometry
us_map <- st_as_sf(map("state", plot = FALSE, fill = TRUE)) %>%
  st_transform(4326) %>%
  mutate(
    state_name = str_to_title(ID),
    state_abbr = state_name_to_abbr[state_name]
  )

## helpers for the dashboard charts and filters
all_years <- sort(unique(na.omit(df_clean$year)))
all_states <- sort(unique(na.omit(df_clean$state_abbr)))
state_choices <- setNames(all_states, all_states)

weather_year_choices <- sort(unique(na.omit(weather_monthly_clean$year)), decreasing = TRUE)
weather_year_choices <- weather_year_choices[weather_year_choices <= max(all_years, na.rm = TRUE)]

metric_choices <- c(
  "Total Events" = "total_events",
  "Accidents" = "accidents",
  "Incidents" = "incidents",
  "Fatal Accidents" = "fatal_accidents"
)

metric_labels <- c(
  total_events = "Total Events",
  accidents = "Accidents",
  incidents = "Incidents",
  fatal_accidents = "Fatal Accidents"
)

weather_metric_lookup <- c(
  "Total Precipitation" = "total_precipitation_in",
  "Average Visibility" = "avg_visibility_mi",
  "Average Wind Speed" = "avg_wind_speed_kt"
)

weather_metric_labels <- c(
  total_precipitation_in = "Total Precipitation",
  avg_visibility_mi = "Average Visibility",
  avg_wind_speed_kt = "Average Wind Speed"
)

weather_metric_y_labels <- c(
  total_precipitation_in = "Precipitation (inches)",
  avg_visibility_mi = "Visibility (miles)",
  avg_wind_speed_kt = "Wind Speed (knots)"
)

weather_condition_levels <- c("Visual (VMC)", "Instrument (IMC)")

base_chart_theme <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

state_label <- function(x) {
  if (length(x) == 0) {
    "All States"
  } else if (length(x) == 1) {
    x
  } else {
    paste(length(x), "Selected States")
  }
}

#### user interface
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "Aviation Safety Dashboard"),
  dashboardSidebar(
    sidebarMenu(
      id = "tabs",
      selected = "overview_tab",
      menuItem("Overview", tabName = "overview_tab", icon = icon("chart-bar")),
      menuItem("Map", tabName = "map_tab", icon = icon("globe-americas")),
      menuItem("Event Explorer", tabName = "events_tab", icon = icon("map-marker-alt")),
      menuItem("Accident Research", tabName = "research_tab", icon = icon("search")),
      menuItem("Weather", tabName = "weather_tab", icon = icon("cloud-sun-rain")),
      menuItem("Report Lookup", tabName = "report_tab", icon = icon("file-alt"))
    )
  ),
  dashboardBody(                               ####### UI CUSTOMIZATION
    tags$head(
      tags$style(HTML("
        .skin-blue .main-header .logo,
        .skin-blue .main-header .navbar { background-color: deepskyblue4 !important; }
        .skin-blue .main-header .logo { color: white !important; font-weight: bold; }
        .skin-blue .main-header .navbar .sidebar-toggle { color: white !important; }
        .skin-blue .main-header .navbar .sidebar-toggle:hover { background-color: dodgerblue !important; color: white !important; }
        .skin-blue .main-sidebar { background-color: darkslategray !important; }
        .skin-blue .sidebar-menu > li > a { color: whitesmoke !important; }
        .skin-blue .sidebar-menu > li.active > a { background-color: steelblue !important; color: white !important; font-weight: bold; }
        .skin-blue .sidebar-menu > li > a:hover { background-color: lightslategray !important; color: white !important; }
        .content-wrapper, .right-side { background-color: whitesmoke !important; }
        .box { border-radius: 6px !important; box-shadow: 0 2px 6px gainsboro !important; }
        .box.box-solid.box-primary > .box-header,
        .box.box-solid.box-info > .box-header,
        .box.box-solid.box-success > .box-header,
        .box.box-solid.box-warning > .box-header { background: steelblue !important; color: white !important; font-weight: bold; }
        .small-box { border-radius: 6px !important; }
      "))
    ),
    tabItems(
      tabItem(
        tabName = "overview_tab",
        fluidRow(
          box(
            width = 3,
            title = "Filters",
            status = "primary",
            solidHeader = TRUE,
            selectInput("overview_year", "Year", choices = c("All Years", rev(all_years)), selected = "All Years"),
          ),
          valueBoxOutput("overview_total_accidents", width = 3),
          valueBoxOutput("overview_fatal_accidents", width = 3),
          valueBoxOutput("overview_report_count", width = 3)
        ),
        fluidRow(
          box(width = 6, title = "Accidents by Month", status = "primary", solidHeader = TRUE, plotOutput("overview_month_plot", height = 320)),
          box(width = 6, title = "Accidents by Region", status = "primary", solidHeader = TRUE, plotOutput("overview_region_plot", height = 320))
        ),
        fluidRow(
          box(
            width = 12,
            title = "State Summary Table",
            status = "primary",
            solidHeader = TRUE,
            DT::dataTableOutput("overview_state_table")
          )
        )
    ),
    tabItem(
        tabName = "map_tab",
        fluidRow(
          box(
            width = 3,
            title = "Filters",
            status = "primary",
            solidHeader = TRUE,
            sliderInput("map_year_range", "Year Range", min = min(all_years), max = max(all_years), value = c(min(all_years), max(all_years)), step = 1, sep = ""),
            selectizeInput("excluded_states", "Excluded States", choices = state_choices, selected = NULL, multiple = TRUE, options = list(placeholder = "Leave blank to include all states")),
            actionButton("clear_excluded_states", "Clear Excluded States"),
            radioButtons("map_metric", "Map Metric", choices = metric_choices, selected = "accidents")
          ),
          box(
            width = 9,
            title = "Events by State",
            status = "primary",
            solidHeader = TRUE,
            leafletOutput("state_map", height = 560)
          )
        )
      ),
       tabItem(
        tabName = "events_tab",
        fluidRow(
          box(
            width = 3,
            title = "Filters",
            status = "primary",
            solidHeader = TRUE,
            sliderInput("event_year_range", "Year Range", min = min(all_years), max = max(all_years), value = c(min(all_years), max(all_years)), step = 1, sep = ""),
            selectizeInput("event_states", "States", choices = state_choices, selected = NULL, multiple = TRUE, options = list(placeholder = "Leave blank for all states")),
            radioButtons("event_type_filter", "Event Type", choices = c("All" = "ALL", "Accidents Only" = "ACC", "Incidents Only" = "INC"), selected = "ACC"),
            selectizeInput("event_aircraft_categories", "Aircraft Category", choices = sort(unique(na.omit(df_clean$air_craft_category))), selected = NULL, multiple = TRUE, options = list(placeholder = "Leave blank for all categories")),
            selectizeInput("event_purposes", "Purpose of Flight", choices = sort(unique(na.omit(df_clean$purpose_of_flight))), selected = NULL, multiple = TRUE, options = list(placeholder = "Leave blank for all purposes")),
            selectizeInput("event_weather_conditions", "Weather Condition", choices = sort(unique(na.omit(df_clean$weather_condition))), selected = NULL, multiple = TRUE, options = list(placeholder = "Leave blank for all weather conditions"))
          ),
          box(width = 9, title = "Event Explorer", status = "primary", solidHeader = TRUE, leafletOutput("event_map", height = 650))
        )
      ),
      tabItem(
        tabName = "research_tab",
        fluidRow(
          box(
            width = 12,
            title = "Research Filters",
            status = "primary",
            solidHeader = TRUE,
            selectizeInput("research_states", "States", choices = state_choices, selected = NULL, multiple = TRUE, options = list(placeholder = "Leave blank for all states"))
          )
        ),
        fluidRow(
          box(width = 6, title = "Accidents by Purpose of Flight", status = "primary", solidHeader = TRUE, plotOutput("purpose_accident_research_plot", height = 350)),
          box(width = 6, title = "Accidents by Aircraft Category", status = "primary", solidHeader = TRUE, plotOutput("aircraft_accident_research_plot", height = 350))
        ),
        fluidRow(
          box(width = 6, title = "Fatal Accident Rate by Purpose of Flight", status = "primary", solidHeader = TRUE, plotOutput("fatal_rate_purpose_plot", height = 350)),
          box(width = 6, title = "Fatal Accident Rate by Aircraft Category", status = "primary", solidHeader = TRUE, plotOutput("fatal_rate_aircraft_plot", height = 350))
        )
      ),
      tabItem(
        tabName = "weather_tab",
        fluidRow(
          box(
            width = 3,
            title = "Filters For Weather Trend",
            status = "primary",
            solidHeader = TRUE,
            selectizeInput("weather_states_filter", "States", choices = state_choices, selected = NULL, multiple = TRUE, options = list(placeholder = "Leave blank for all states")),
            selectInput("weather_year", "Year", choices = c("All Years", as.character(weather_year_choices)), selected = "All Years"),
            selectInput("weather_tab_metric", "Weather Metric", choices = weather_metric_lookup, selected = "total_precipitation_in"),
          ),
          box(width = 9, title = "Weather Trend Over Time", status = "primary", solidHeader = TRUE, plotOutput("weather_trend_plot", height = 320))
        ),
        fluidRow(
          box(width = 6, title = "Accidents by Weather Condition", status = "primary", solidHeader = TRUE, plotOutput("weather_condition_accident_plot", height = 280)),
          box(width = 6, title = "Fatal Accident Rate by Weather Condition", status = "primary", solidHeader = TRUE, plotOutput("weather_condition_fatal_rate_plot", height = 280))
        ),
        fluidRow(
          box(width = 6, title = "Accidents by Weather Type", status = "primary", solidHeader = TRUE, plotOutput("weather_type_accident_plot", height = 300)),
          box(width = 6, title = "Fatal Accident Rate by Weather Type", status = "primary", solidHeader = TRUE, plotOutput("weather_type_fatal_rate_plot", height = 300))
        )
      ),
      tabItem(
        tabName = "report_tab",
        fluidRow(
          box(
            width = 3,
            title = "Filters",
            status = "primary",
            solidHeader = TRUE,
            selectizeInput("report_states", "States", choices = state_choices, selected = NULL, multiple = TRUE, options = list(placeholder = "Leave blank for all states")),
            radioButtons("report_event_type", "Event Type", choices = c("All" = "ALL", "Accidents Only" = "ACC", "Incidents Only" = "INC"), selected = "ACC"),
            selectInput("report_year", "Year", choices = rev(all_years), selected = as.character(max(all_years))),
            selectInput("report_month", "Month", choices = setNames(as.character(1:12), month.abb), selected = as.character(1))
          ),
          box(width = 9, title = "Accident Reports", status = "primary", solidHeader = TRUE, tableOutput("report_table"))
        )
      )
    )
  )
)

##### server logic for filters and plots, reactive programming used here: 

server <- function(input, output, session) {
  
  observeEvent(input$clear_excluded_states, {
    updateSelectizeInput(session, "excluded_states", selected = character(0))
  })
  
  #### map tab
  filtered_map_data <- reactive({
    d <- df_clean %>%
      filter(year >= input$map_year_range[1], year <= input$map_year_range[2])
    
    if (length(input$excluded_states) > 0) {
      d <- d %>% filter(!state_abbr %in% input$excluded_states)
    }
    
    d
  })
  
  map_summary <- reactive({
    filtered_map_data() %>%
      filter(!is.na(state_abbr), state_abbr != "") %>%
      group_by(state_abbr) %>%
      summarise(
        total_events = n(),
        accidents = sum(accident_flag, na.rm = TRUE),
        incidents = sum(incident_flag, na.rm = TRUE),
        fatal_accidents = sum(fatal_flag, na.rm = TRUE),
        reports_available = sum(!is.na(report_url) & report_url != "" & report_url != "None", na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(fatal_rate = if_else(accidents > 0, fatal_accidents / accidents, 0))
  })
  
  map_data_joined <- reactive({
    us_map %>%
      left_join(map_summary(), by = "state_abbr") %>%
      mutate(
        total_events = replace_na(total_events, 0),
        accidents = replace_na(accidents, 0),
        incidents = replace_na(incidents, 0),
        fatal_accidents = replace_na(fatal_accidents, 0),
        reports_available = replace_na(reports_available, 0),
        fatal_rate = replace_na(fatal_rate, 0)
      )
  })
  
  output$state_map <- renderLeaflet({
    map_df <- map_data_joined()
    metric_used <- input$map_metric
    metric_label <- unname(metric_labels[metric_used])
    map_df$selected_metric <- map_df[[metric_used]]
    
    pal <- colorNumeric(palette = "viridis", domain = map_df$selected_metric, na.color = "gainsboro")
    
    leaflet(map_df) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      setView(lng = -98.5795, lat = 39.8283, zoom = 4) %>%
      addPolygons(
        layerId = ~state_abbr,
        fillColor = ~pal(selected_metric),
        fillOpacity = 0.8,
        color = ~ifelse(state_abbr %in% input$excluded_states, "black", "gray40"),
        weight = ~ifelse(state_abbr %in% input$excluded_states, 3.5, 1.2),
        smoothFactor = 0.2,
        popup = ~paste0(
          "<b>", state_name, " (", state_abbr, ")</b><br>",
          "Total Events: ", comma(total_events), "<br>",
          "Accidents: ", comma(accidents), "<br>",
          "Incidents: ", comma(incidents), "<br>",
          "Fatal Accidents: ", comma(fatal_accidents), "<br>",
          "Fatal Rate: ", percent(fatal_rate, accuracy = 0.1), "<br>",
          "Reports Available: ", comma(reports_available)
        ),
        highlightOptions = highlightOptions(weight = 2.5, color = "black", bringToFront = TRUE)
      ) %>%
      addLegend("bottomright", pal = pal, values = map_df$selected_metric, title = metric_label, opacity = 0.8)
  })
  
  ##### overview tab
  overview_data <- reactive({
    d <- df_clean %>% filter(event_type == "ACC")
    
    if (!is.null(input$overview_year) && input$overview_year != "All Years") {
      d <- d %>% filter(year == as.numeric(input$overview_year))
    }
    
    d
  })
  
  output$overview_total_accidents <- renderValueBox({
    valueBox(comma(nrow(overview_data())), "Accidents", icon = icon("plane"), color = "blue")
  })
  
  output$overview_fatal_accidents <- renderValueBox({
    valueBox(comma(sum(overview_data()$fatal_flag, na.rm = TRUE)), "Fatal Accidents", icon = icon("exclamation-triangle"), color = "yellow")
  })
  
  output$overview_report_count <- renderValueBox({
    d <- overview_data()
    report_count <- sum(!is.na(d$report_url) & d$report_url != "" & d$report_url != "None", na.rm = TRUE)
    valueBox(comma(report_count), "Reports Available", icon = icon("file-alt"), color = "aqua")
  })
  
  output$overview_month_plot <- renderPlot({
    overview_data() %>%
      filter(!is.na(month_num)) %>%
      count(month_num) %>%
      complete(month_num = 1:12, fill = list(n = 0)) %>%
      mutate(month_label = factor(month.abb[month_num], levels = month.abb)) %>%
      ggplot(aes(x = month_label, y = n)) +
      geom_col(fill = "steelblue3") +
      labs(
        title = "Accidents by Month",
        subtitle = input$overview_year,
        x = "Month",
        y = "Accidents"
      ) +
      base_chart_theme
  })
  
  output$overview_region_plot <- renderPlot({
    d <- overview_data() %>%
      filter(!is.na(state_abbr)) %>%
      mutate(region = unname(region_lookup[state_abbr])) %>%
      filter(!is.na(region)) %>%
      count(region, name = "accidents") %>%
      mutate(region = factor(region, levels = c("Northeast", "Midwest", "South", "West")))
    
    validate(need(nrow(d) > 0, "No regional accident data available."))
    
    ggplot(d, aes(x = region, y = accidents)) +
      geom_col(fill = "steelblue4") +
      labs(
        title = "Accidents by Region",
        subtitle = input$overview_year,
        x = "Region",
        y = "Accidents"
      ) +
      base_chart_theme
  })
  
  output$overview_state_table <- DT::renderDataTable({
    overview_data() %>%
      filter(!is.na(state_abbr)) %>%
      group_by(State = state_abbr) %>%
      summarise(
        Accidents = n(),
        `Fatal Accidents` = sum(fatal_flag, na.rm = TRUE),
        `Fatal Rate` = if_else(Accidents > 0, `Fatal Accidents` / Accidents, 0),
        `Reports Available` = sum(!is.na(report_url) & report_url != "" & report_url != "None", na.rm = TRUE),
        .groups = "drop"
      ) %>%
      arrange(desc(Accidents)) %>%
      mutate(`Fatal Rate` = percent(`Fatal Rate`, accuracy = 0.1)) 
    }, options = list(
      pageLength = 50,
      paging = FALSE,
      scrollY = "600px",
      scrollCollapse = TRUE
  ))
  
  #### weather tab
  weather_accident_data <- reactive({
    d <- df_clean %>%
      filter(event_type == "ACC", weather_condition %in% weather_condition_levels)
    
    if (!is.null(input$weather_year) && input$weather_year != "All Years") {
      d <- d %>% filter(year == as.numeric(input$weather_year))
    }
    
    if (length(input$weather_states_filter) > 0) {
      d <- d %>% filter(state_abbr %in% input$weather_states_filter)
    }
    
    d
  })
  
  weather_trend_data <- reactive({
    d <- weather_monthly_clean
    
    if (!is.null(input$weather_year) && input$weather_year != "All Years") {
      d <- d %>% filter(year == as.numeric(input$weather_year))
    }
    
    if (length(input$weather_states_filter) > 0) {
      d <- d %>% filter(state_abbr %in% input$weather_states_filter)
    }
    
    d
  })
  
  weather_type_data <- reactive({
    accident_weather_daily %>%
      filter(
        !is.na(event_day),
        !is.na(weather_type),
        weather_type != "None"
      )
  })
  
  output$weather_trend_plot <- renderPlot({
    d <- weather_trend_data()
    validate(need(nrow(d) > 0, "No weather data available for selected filter."))
    
    metric_used <- input$weather_tab_metric
    metric_label <- unname(weather_metric_labels[metric_used])
    y_label <- unname(weather_metric_y_labels[metric_used])
    
    plot_df <- d %>%
      group_by(month) %>%
      summarise(
        value = if (metric_used == "total_precipitation_in") {
          sum(.data[[metric_used]], na.rm = TRUE)
        } else {
          mean(.data[[metric_used]], na.rm = TRUE)
        },
        .groups = "drop"
      ) %>%
      arrange(month)
    
    ggplot(plot_df, aes(x = month, y = value)) +
      geom_line(linewidth = 1, color = "deepskyblue4") +
      geom_point(size = 1.8, color = "deepskyblue4") +
      scale_x_continuous(breaks = 1:12, labels = month.abb) +
      labs(
        title = paste(metric_label, "Over Time"),
        subtitle = paste(input$weather_year, "|", state_label(input$weather_states_filter)),
        x = "Month",
        y = y_label
      ) +
      base_chart_theme
  })
  
  output$weather_condition_accident_plot <- renderPlot({
    d <- weather_accident_data()
    validate(need(nrow(d) > 0, "No accident weather-condition data available for selected filter."))
    
    d %>%
      count(weather_condition) %>%
      complete(weather_condition = weather_condition_levels, fill = list(n = 0)) %>%
      mutate(weather_condition = factor(weather_condition, levels = weather_condition_levels)) %>%
      ggplot(aes(x = weather_condition, y = n)) +
      geom_col(fill = "steelblue3") +
      labs(
        title = "Accidents by Weather Condition",
        x = "Weather Condition",
        y = "Accidents"
      ) +
      base_chart_theme
  })
  
  output$weather_condition_fatal_rate_plot <- renderPlot({
  d <- weather_accident_data() %>%
    group_by(weather_condition) %>%
    summarise(
      accidents = n(),
      fatal_accidents = sum(fatal_flag, na.rm = TRUE),
      fatal_rate = if_else(accidents > 0, fatal_accidents / accidents, NA_real_),
      .groups = "drop"
    ) %>%
    tidyr::complete(
      weather_condition = weather_condition_levels,
      fill = list(accidents = 0, fatal_accidents = 0, fatal_rate = NA_real_)
    ) %>%
    filter(accidents >= 5)

  validate(
    need(
      nrow(d) > 0,
      "Not enough accident data for a reliable fatal accident rate under this filter. Try All Years or All States."
    )
  )

  d %>%
    mutate(weather_condition = factor(weather_condition, levels = weather_condition_levels)) %>%
    ggplot(aes(x = weather_condition, y = fatal_rate)) +
    geom_col(fill = "steelblue4") +
    scale_y_continuous(labels = scales::percent_format()) +
    labs(
      title = "Fatal Accident Rate by Weather",
      x = "Weather Condition",
      y = "Fatal Accident Rate"
    ) +
    theme_minimal(base_size = 12)
})

  
  output$weather_type_accident_plot <- renderPlot({
    d <- weather_type_data() %>%
      group_by(weather_type) %>%
      summarise(accidents = sum(accidents, na.rm = TRUE), .groups = "drop") %>%
      filter(accidents > 0) %>%
      arrange(desc(accidents)) %>%
      slice_head(n = 10)
    
    validate(need(nrow(d) > 0, "No weather-type accident data available for selected filter."))
    
    d %>%
      mutate(weather_type = reorder(weather_type, accidents)) %>%
      ggplot(aes(x = weather_type, y = accidents)) +
      geom_col(fill = "slateblue3") +
      coord_flip() +
      labs(
        title = "Accidents by Weather Type",
        x = "Weather Type",
        y = "Total Accidents"
      ) +
      base_chart_theme
  })
  
  output$weather_type_fatal_rate_plot <- renderPlot({
    d <- weather_type_data() %>%
      group_by(weather_type) %>%
      summarise(
        accidents = sum(accidents, na.rm = TRUE),
        fatal = sum(fatal, na.rm = TRUE),
        fatal_rate = if_else(accidents > 0, fatal / accidents, 0),
        .groups = "drop"
      ) %>%
      filter(accidents >= 3) %>%
      arrange(desc(fatal_rate)) %>%
      slice_head(n = 10)
    
    validate(need(nrow(d) > 0, "No weather-type fatal-rate data available for selected filter. Try All Years or all states."))
    
    d %>%
      mutate(weather_type = reorder(weather_type, fatal_rate)) %>%
      ggplot(aes(x = weather_type, y = fatal_rate)) +
      geom_col(fill = "slateblue4") +
      coord_flip() +
      scale_y_continuous(labels = percent_format()) +
      labs(
        title = "Fatal Accident Rate by Weather Type",
        x = "Weather Type",
        y = "Fatal Accident Rate"
      ) +
      base_chart_theme
  })
  
  ##### event explorer tab
  event_data <- reactive({
    d <- df_clean %>%
      filter(
        year >= input$event_year_range[1],
        year <= input$event_year_range[2],
        !is.na(latitude),
        !is.na(longitude)
      )
    
    if (length(input$event_states) > 0) {
      d <- d %>% filter(state_abbr %in% input$event_states)
    }
    
    if (input$event_type_filter != "ALL") {
      d <- d %>% filter(event_type == input$event_type_filter)
    }
    
    if (length(input$event_aircraft_categories) > 0) {
      d <- d %>% filter(air_craft_category %in% input$event_aircraft_categories)
    }
    
    if (length(input$event_purposes) > 0) {
      d <- d %>% filter(purpose_of_flight %in% input$event_purposes)
    }
    
    if (length(input$event_weather_conditions) > 0) {
      d <- d %>% filter(weather_condition %in% input$event_weather_conditions)
    }
    
    d
  })
  
  output$event_map <- renderLeaflet({
    events <- event_data()
    
    base_map <- leaflet() %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      setView(lng = -98.5795, lat = 39.8283, zoom = 4)
    
    if (nrow(events) == 0) {
      return(base_map)
    }
    
    popup_vec <- paste0(
      "<b>Date:</b> ", as.character(events$event_day), "<br>",
      "<b>State:</b> ", coalesce(events$state_abbr, "Unknown"), "<br>",
      "<b>Aircraft:</b> ", coalesce(events$air_craft_category, "Unknown"), "<br>",
      "<b>Purpose:</b> ", coalesce(events$purpose_of_flight, "Unknown"), "<br>",
      "<b>Weather:</b> ", coalesce(events$weather_condition, "Unknown"), "<br>",
      "<b>Fatalities:</b> ", ifelse(is.na(events$fatal_injury_count), 0, events$fatal_injury_count), "<br><br>",
      ifelse(
        !is.na(events$report_url) & events$report_url != "" & events$report_url != "None",
        paste0("<a href='", events$report_url, "' target='_blank'>View Report</a>"),
        "No report available"
      )
    )
    
    marker_colors <- ifelse(events$event_type == "ACC", "darkorange", "steelblue")
    
    base_map %>%
      addCircleMarkers(
        lng = events$longitude,
        lat = events$latitude,
        radius = 4,
        color = marker_colors,
        stroke = FALSE,
        fillOpacity = 0.7,
        popup = popup_vec
      )
  })
  
  ##### research tab
  accident_data <- reactive({
    d <- df_clean %>% filter(event_type == "ACC")
    
    if (length(input$research_states) > 0) {
      d <- d %>% filter(state_abbr %in% input$research_states)
    }
    
    d
  })
  
  output$purpose_accident_research_plot <- renderPlot({
    accident_data() %>%
      count(purpose_of_flight, sort = TRUE, .drop = TRUE) %>%
      filter(!is.na(purpose_of_flight), purpose_of_flight != "", purpose_of_flight != "Unknown") %>%
      slice_head(n = 5) %>%
      mutate(purpose_of_flight = reorder(purpose_of_flight, n)) %>%
      ggplot(aes(x = purpose_of_flight, y = n)) +
      geom_col(fill = "slateblue") +
      coord_flip() +
      labs(title = "Top Flight Purposes for Accidents", x = "Purpose of Flight", y = "Accidents") +
      base_chart_theme
  })
  
  output$aircraft_accident_research_plot <- renderPlot({
    accident_data() %>%
      count(air_craft_category, sort = TRUE, .drop = TRUE) %>%
      filter(!is.na(air_craft_category), air_craft_category != "", air_craft_category != "Unknown") %>%
      slice_head(n = 5) %>%
      mutate(air_craft_category = reorder(air_craft_category, n)) %>%
      ggplot(aes(x = air_craft_category, y = n)) +
      geom_col(fill = "slateblue3") +
      coord_flip() +
      labs(title = "Top Aircraft Categories for Accidents", x = "Aircraft Category", y = "Accidents") +
      base_chart_theme
  })
  
  output$fatal_rate_aircraft_plot <- renderPlot({
    accident_data() %>%
      group_by(air_craft_category) %>%
      summarise(accidents = n(), fatal_accidents = sum(fatal_flag, na.rm = TRUE), fatal_rate = if_else(accidents > 0, fatal_accidents / accidents, 0), .groups = "drop") %>%
      filter(accidents >= 5, !is.na(air_craft_category), air_craft_category != "", air_craft_category != "Unknown") %>%
      arrange(desc(fatal_rate)) %>%
      slice_head(n = 5) %>%
      mutate(air_craft_category = reorder(air_craft_category, fatal_rate)) %>%
      ggplot(aes(x = air_craft_category, y = fatal_rate)) +
      geom_col(fill = "slateblue2") +
      coord_flip() +
      scale_y_continuous(labels = percent_format()) +
      labs(title = "Fatal Accident Rate by Aircraft Category", subtitle = "Categories with at least 5 accidents", x = "Aircraft Category", y = "Fatal Accident Rate") +
      base_chart_theme
  })
  
  output$fatal_rate_purpose_plot <- renderPlot({
    accident_data() %>%
      group_by(purpose_of_flight) %>%
      summarise(accidents = n(), fatal_accidents = sum(fatal_flag, na.rm = TRUE), fatal_rate = if_else(accidents > 0, fatal_accidents / accidents, 0), .groups = "drop") %>%
      filter(accidents >= 5, !is.na(purpose_of_flight), purpose_of_flight != "", purpose_of_flight != "Unknown") %>%
      arrange(desc(fatal_rate)) %>%
      slice_head(n = 5) %>%
      mutate(purpose_of_flight = reorder(purpose_of_flight, fatal_rate)) %>%
      ggplot(aes(x = purpose_of_flight, y = fatal_rate)) +
      geom_col(fill = "slateblue4") +
      coord_flip() +
      scale_y_continuous(labels = percent_format()) +
      labs(title = "Fatal Accident Rate by Purpose of Flight", subtitle = "Categories with at least 5 accidents", x = "Purpose of Flight", y = "Fatal Accident Rate") +
      base_chart_theme
  })
  
  ##### report lookup
  report_data <- reactive({
    d <- df_clean %>%
      filter(year == as.numeric(input$report_year), lubridate::month(event_day) == as.numeric(input$report_month))
    
    if (length(input$report_states) > 0) {
      d <- d %>% filter(state_abbr %in% input$report_states)
    }
    
    if (input$report_event_type != "ALL") {
      d <- d %>% filter(event_type == input$report_event_type)
    }
    
    d %>% filter(!is.na(report_url), report_url != "", report_url != "None")
  })
  
  output$report_table <- renderTable({
    report_data() %>%
      mutate(
        Date = as.character(event_day),
        State = state_abbr,
        Aircraft = str_trim(paste(coalesce(make, ""), coalesce(model, ""))),
        Airport = airport_name,
        Report = paste0("<a href='", report_url, "' target='_blank'>View Report</a>")
      ) %>%
      select(Date, State, Aircraft, Airport, Report) %>%
      arrange(desc(Date)) %>%
      head(50)
  }, sanitize.text.function = function(x) x)
}

#### launching the app
shinyApp(ui, server)

