library(shiny)
library(shinyBS)
library(shinyWidgets)
library(shinythemes)
library(shinydashboard)
library(bslib)
library(RColorBrewer)
library(Polychrome)
library(jsonlite)
library(rvest)
library(leaflet)
library(leaflet.extras)
library(sf)
library(lubridate)
library(plotly)
library(tidyr)
library(stringr)
library(httr)
library(mgcv)
library(MASS)
library(fitdistrplus)
library(writexl)
library(dplyr)

############## Loading functions ############## 

source("what.data_processing.R")
source("what.plot_functions.R")
source("what.ui.R")

source("when.data_processing.R")
source("when.plot_functions.R")

source("where.data_processing.R")
source("where.plot_functions.R")


############## Loading data ############## 

# "What to do" page
GOOGLE_API_KEY <- "AIzaSyA4te8EjK1ayEojOrrF6IecJvpsJMh5Wjk"
museums <- st_read(MAP_DATA_PATHS$museums)
museums <- process_place_data(museums, "museums") %>%
  mutate(Category = "Museum", Type = "museum")

attractions <- st_read(MAP_DATA_PATHS$attractions)
attractions <- process_place_data(attractions, "attractions")
attractions <- classify_attractions(attractions)

mrt <- st_read(MAP_DATA_PATHS$mrt)
mrt <- process_mrt_data(mrt)

# "When to go" page
visitors_data <- load_visitor_data()
country_data <- load_country_data()
room_prices <- load_roomrate_data()
weather_df <- process_weather_data()
sim_data <- prepare_simulation_data()
iconSet <- create_icon_set()
station_coords <- read.csv("rain_stations.csv")


# "Where to stay" page

# Replace with your actual RapidAPI key 
rapidapi_key <- 'f16ca56955msh32070c800d86c5ep1708fejsn5dceb94be643'


############## UI ############## 

ui <- bootstrapPage(
  navbarPage(theme = shinytheme("sandstone"), collapsible = TRUE,
             HTML('<a style="text-decoration:none;cursor:default;color:#FFFFFF;" class="active" href="#">WanderWise App</a>'), id="nav",
             windowTitle = "WanderWise App",
             
             #### What Page ####
             tabPanel("What to do?",
                      div(class="outer",
                          tags$head(includeCSS("styles.css"),
                                    tags$style(HTML(map_html_string))),
                          leafletOutput("LECIA_MAP", width="100%", height="100%"),
                          
                          bw_toggle_panel(),
                          filter_legend_panel(),
                          side_panel_ui(),
                          # Remove if we don't want to keep this filter
                          # absolutePanel(id = "controls", class = "panel panel-default",
                          #               top = 75, left = 55, width = 250, fixed=TRUE,
                          #               draggable = TRUE, height = "auto",
                          #               
                          #               span(tags$i(h6("This is a long disclaimer that is important for the audience to read first.")), style="color:#045a8d"),
                          #               sliderTextInput("NAME_OF_INPUT_1",
                          #                               label = h5("Select date of arrival"),
                          #                               choices = format(seq(Sys.Date(), Sys.Date()+365, by="days"), "%Y/%m/%d"),
                          #                               selected = format(Sys.Date(), "%Y/%m/%d"),
                          #                               grid = FALSE,
                          #                               animate=animationOptions(interval = 3000, loop = FALSE))
                          # )
                      )
                      ),
             #### When Page ####
             tabPanel("When to go?",
                      tabsetPanel(
                        id = "whenToGoTabs",
                        tabPanel("Crowds",
                                 fluidRow(
                                   column(6,
                                          box(title = "Visitor Rates by Month", width = NULL, status = "primary",
                                              plotlyOutput("monthly_trends_plot"),
                                              footer = "Note: COVID years were excluded from this visualisation as the data is unrepresentative of future trends")
                                          ),
                                   column(6,
                                          box(title = "Tourist Numbers by Country", width = NULL, status = "primary",
                                              plotlyOutput("country_visitor_plot"),
                                              footer = "Meta Data: 2024 data showing regional visitor patterns")
                                          )
                                   ),
                                 hr(),
                                 fluidRow(
                                   column(12,
                                          box(width = NULL, status = "info", "Key Insights:",
                                              tags$ul(
                                                tags$li("Visitor numbers typically peak in July"),
                                                tags$li("The July surge is driven by Greater Chinese tourists during their summer school holidays (For example, Beijing calendar: Jul 8-Aug 31 2024)"),
                                                tags$li("2024 numbers show recovery of prior trends post-pandemic")
                                                )
                                              ),
                                          hr(),
                                          box(width = NULL, status = "warning", "Meta Data:",
                                              tags$ul(
                                                tags$li("Data Source: SINGAPORE TOURISM BOARD"),
                                                tags$li("Data for 2020-2023 excluded due to COVID anomalies"),
                                                tags$li("Data for international visitor arrivals are compiled from SG Arrival Cards completed by all visitors arriving in Singapore at the points of entry, excluding arrivals of Malaysians by land"),
                                                tags$li("Data only refers to visitors who left Singapore where length of stay is less than a year")
                                                )
                                              )
                                          )
                                   )
                                 ),
                        tabPanel("Hotel Rates",
                                 fluidRow(
                                   column(12,
                                          box(title = "Hotel Room Rates by Size", width = NULL, status = "primary",
                                              plotlyOutput("room_rates_plot")),
                                          hr()
                                   )
                                 ),
                                 fluidRow(
                                   column(12,
                                          box(width = NULL, status = "info", "Key Insights from 2024:",
                                              tags$ul(
                                                tags$li("Rates peak in the months of September and March"),
                                                tags$li("Best deals can be found in April to June")
                                              )
                                          ),
                                          hr(),
                                          box(width = NULL, status = "warning", "Meta Data:",
                                              tags$ul(
                                                tags$li("Data Source: SINGAPORE TOURISM BOARD"),
                                                tags$li("Data reflects monthly standard average room rates across Singapore from 2015 to 2024"),
                                                tags$li("Data figures refer to gazetted hotels. Large: 300+ rooms, Medium: 101-299 rooms, Small: ≤100 rooms"),
                                                tags$li("Standard Average Room Rate: Refers to total room revenue divided by gross lettings")
                                              )
                                          )
                                   )
                                 )
                        ),
                        tabPanel("Weather",
                                 sidebarLayout(
                                   # Sidebar panel with controls
                                   sidebarPanel(
                                     width = 3,
                                     bsCollapse(
                                       id = "historicalFilterCollapse",
                                       open = "historicalFilters",
                                       bsCollapsePanel(
                                         title = "Historical Filters", 
                                         value = "historicalFilters",
                                         sliderInput(inputId = "year_range",
                                                     label = "Year range used for calculations: ",
                                                     min = 1975,
                                                     max = 2025,
                                                     value = c(2015, 2024),
                                                     step = 1,
                                                     sep = ""),
                                         radioButtons("secondary_metric", "Secondary Y-Axis Metric:",
                                                      choices = c("Number of Rainy Days" = "rainy_days",
                                                                  "Monthly Total Rainfall" = "total_rainfall"),
                                                      selected = "rainy_days")
                                       )
                                     ),
                                     
                                     hr(),
                                     bsCollapse(
                                       id = "simulationFilterCollapse",
                                       open = "simulationFilters",
                                       bsCollapsePanel(
                                         title = "Simulation Filters", 
                                         value = "simulationFilters",
                                         dateInput("sim_start_date", 
                                                   "Estimated Date of Arrival:", 
                                                   value = Sys.Date()),
                                         numericInput("sim_days", 
                                                      "Trip Length (Days):", 
                                                      value = 7, 
                                                      min = 1, 
                                                      max = 30),
                                         actionButton("run_simulation", 
                                                      "Run Rainfall Simulation", 
                                                      class = "btn-primary"),
                                         tags$div(
                                           style = "margin-top: 10px;",
                                           downloadButton("download_sim", "Download Results")
                                         ),
                                         tags$div(
                                           style = "margin-top: 10px; color: #666;",
                                           tags$small("Note: Choose your estimated arrival date and length of stay, then run the simulation to forecast the rainfall pattern for your trip!")
                                         )
                                       )
                                     )
                                   ),
                                   
                                   # Main panel with the plots
                                   mainPanel(
                                     width = 9,
                                     box(title = "Historical Weather Patterns", width = NULL, status = "primary",
                                         plotlyOutput("weather_plot", height = "500px")),
                                     box(width = NULL, status = "info",
                                         tags$ul(
                                           tags$li("Note: Click on Autoscale and Reset axes in the Mode Bar to adjust the y-axis scale")
                                         )
                                     ),
                                     hr(),
                                     h3("Simulation"),
                                     tabsetPanel(
                                       id = "sim_results_tabs",
                                       tabPanel("Hourly Rainfall",
                                                box(width = NULL, status = "primary",
                                                    plotlyOutput("sim_hourly_plot", height = "600px")),
                                                box(width = NULL, status = "info",
                                                    tags$ul(
                                                      tags$li("Note: Double click on any location in the legend to isolate that location's data"),
                                                      tags$li("Note: Click on other locations to add them to the graph for comparison"),
                                                      tags$li("Note: To return to original graph, double click on any unselected area of the legend")    
                                                    )
                                                )),
                                       tabPanel("Daily Totals",
                                                box(width = NULL, status = "primary",
                                                    plotlyOutput("sim_daily_plot", height = "500px"))),
                                       tabPanel("Map Visualisation",
                                                box(width = NULL, status = "primary",
                                                    sliderInput(
                                                      "sim_map_time",
                                                      "Select Time:",
                                                      min = as.POSIXct(paste(Sys.Date(), "00:00:00")),
                                                      max = as.POSIXct(paste(Sys.Date() + 7, "23:59:59")),
                                                      value = as.POSIXct(paste(Sys.Date(), "00:00:00")),
                                                      step = 28800,  # Step in seconds (3600 = 1 hour)
                                                      timeFormat = "%Y-%m-%d %H:%M"
                                                    ),
                                                    leafletOutput("weatherMap", height = "700px"),
                                                    plotOutput('wetday_one')))
                                     ),
                                     uiOutput("sim_message")
                                   )
                                 )
                        )
                        )
                      ),
             #### Where Page ####
             tabPanel("WHERE TO STAY?",
                      div(class = "container-fluid",
                          div(class = "row",
                              div(class = "col-md-3",
                                  div(class = "sidebar-panel",
                                      h4(class = "section-title", "Hotel Search Criteria"),
                                      div(class = "filter-toggle",
                                          actionBttn("toggle", "Show/Hide Filters", 
                                                     class = "btn-light",  
                                                     size = "sm",
                                                     block = TRUE)
                                      ),
                                      conditionalPanel(
                                        condition = "input.toggle % 2 == 1",
                                        div(class = "input-label", "Check-in Date:"),
                                        dateInput("check_in_date", label = NULL, 
                                                  value = Sys.Date() + 7,
                                                  width = "100%"),
                                        
                                        div(class = "input-label", "Check-out Date:"),
                                        dateInput("check_out_date", label = NULL, 
                                                  value = Sys.Date() + 10,
                                                  width = "100%"),
                                        
                                        div(class = "input-label", "Number of Adults:"),
                                        numericInput("num_adults", label = NULL, 
                                                     value = 2, min = 1, max = 10,
                                                     width = "100%"),
                                        
                                        div(class = "input-label", "Number of Rooms:"),
                                        numericInput("num_rooms", label = NULL, 
                                                     value = 1, min = 1, max = 5,
                                                     width = "100%"),
                                        
                                        div(class = "input-label", "Budget Range for Entire Stay (SGD):"),
                                        sliderInput("budget_range", label = NULL,
                                                    min = 0, max = 5000, value = c(100, 500),
                                                    width = "100%"),
                                        
                                        div(class = "input-label", "Sort By:"),
                                        selectInput("sortby", label = NULL, 
                                                    choices = c("Price" = "price", "Central" = "distance", "Highly Rated" = "bayesian_review_score", "Popularity" = "popularity"),
                                                    selected = "price",
                                                    width = "100%"),
                                        
                                        div(class = "input-label", "Minimum Star Rating:"),
                                        sliderInput("stars", label = NULL, 
                                                    min = 0, max = 5, value = 3, step = 1,
                                                    width = "100%"),
                                        
                                        actionButton("search", "Search Hotels", 
                                                     class = "btn-primary btn-block")
                                      ),
                                      hr(),
                                      # Add an accordion panel for attractions after your hotel search inputs
                                      div(
                                        class = "attractions-panel",
                                        actionBttn("toggle_attractions", "Show Attractions on Map",
                                                   class = "btn-light",
                                                   size = "sm",
                                                   block = TRUE)
                                      ),
                                      conditionalPanel(
                                        condition = "input.toggle_attractions % 2 == 1",
                                        div(
                                          class = "filter-group",
                                          checkboxGroupInput("show_layers", "",
                                                             choices = c("Museums" = "Museum", 
                                                                         "MRT Stations" = "MRT Station",
                                                                         "Heritage Sites" = "Heritage",
                                                                         "Shopping" = "Shopping",
                                                                         "Nature" = "Nature",
                                                                         "Entertainment" = "Entertainment",
                                                                         "Landmarks" = "Landmark"),
                                                             selected = NULL)
                                        )
                                      )
                                  )
                              ),
                              
                              div(class = "col-md-9",
                                  div(class = "main-panel",
                                      leafletOutput("hotel_map", height = "800px"),
                                      textOutput("error_message")
                                  )
                              )
                          )
                      )
             ),
             
             footer = div(class = "footer",
                          tags$hr(),
                          tags$p("  WanderWise App © 2025")
             )
             
             )
  )

############## Server ############## 


server <- function(input, output, session) {
  
  #### What Page ####
  
  map_mod <- map_module(input, output, session)
  
  output$LECIA_MAP <- renderLeaflet({
    leaflet() %>%
      addTiles() %>% 
      map_mod$init_map()
  })
  
  active_categories <- reactive({
    categories <- c()
    if (isTRUE(input$museum_filter)) categories <- c(categories, "Museum")
    if (isTRUE(input$heritage_filter)) categories <- c(categories, "Heritage")
    if (isTRUE(input$shopping_filter)) categories <- c(categories, "Shopping")
    if (isTRUE(input$nature_filter)) categories <- c(categories, "Nature")
    if (isTRUE(input$entertainment_filter)) categories <- c(categories, "Entertainment")
    if (isTRUE(input$landmark_filter)) categories <- c(categories, "Landmark")
    if (isTRUE(input$mrt_filter)) categories <- c(categories, "MRT Station")
    return(categories)
  })
  
  # Apply BW toggle
  observe({
    map_mod$toggle_bw_map(input$bw_map)
  })
  
  # Apply markers based on active categories
  observe({
    map_mod$update_markers(active_categories())
  })
  
  # Handle marker clicks
  observeEvent(input$LECIA_MAP_marker_click, {
    map_mod$handle_marker_click(input$LECIA_MAP_marker_click)
  })
  
  # Close panel button
  observeEvent(input$closePanel, {
    map_mod$rv$panelVisible <- FALSE
  })
  
  # Tab switching
  observeEvent(input$tabSwitch, {
    map_mod$rv$activeTab <- input$tabSwitch
  })
  
  # Sort by change
  observeEvent(input$sortBy, {
    map_mod$rv$sortBy <- input$sortBy
  })
  
  # Render side panel
  output$sidePanelUI <- renderUI({
    map_mod$create_side_panel_ui()
  })
  
  #### When Page ####
  # Crowd Data
  output$monthly_trends_plot <- renderPlotly({
    create_monthly_trends_plot(visitors_data)
  })
  
  output$country_visitor_plot <- renderPlotly({
    create_country_visitor_plot(country_data)
  })
  
  # Room Rate Data
  
  output$room_rates_plot <- renderPlotly({
    create_hotel_rates_plot(room_prices)
  })
  
  # Historical Weather ====
  # Calculate statistics based on selected year range
  monthly_avg_summary <- reactive({
    calculate_monthly_stats(weather_df, input$year_range[1], input$year_range[2])
  })
  
  # Create and render the plot
  output$weather_plot <- renderPlotly({
    create_weather_plot(monthly_avg_summary(), input$secondary_metric)
  })
  
  ## Weather Simulation ====
  # Reactive values to store simulation results
  sim_results <- reactiveVal(NULL)
  sim_summary <- reactiveVal(NULL)
  rain_map_df <- reactiveVal(NULL)
  
  
  # Run simulation when button clicked ====
  observeEvent(input$run_simulation, {
    
    # Try-catch block to identify the error
    tryCatch({
      # Validate inputs - using need() directly instead of validate()
      req(input$sim_days > 0 && input$sim_days <= 30, "Days must be between 1 and 30")
      
      # Show a progress indication
      withProgress(message = 'Running Simulation', value = 0, {
        
        # Call your simulate_rainfall_sequence function
        results <<- simulate_rainfall_sequence(
          start_date = input$sim_start_date,  
          n_days = as.numeric(input$sim_days),  # Ensure this is numeric
          sim_data = sim_data
        )
        
        # Store the results
        sim_results(results)
        
        # Calculate summary - MOVED inside the tryCatch block
        summary <- aggregate_to_daily(results)
        sim_summary(summary)
        
        # Generate map data
        sim_map <<- create_rain_map_data(results)
        rain_map_df(sim_map)
        
        # Update the UI
        output$sim_message <- renderUI({
          div(
            style = "margin-top: 15px; color: green;",
            icon("check-circle"), 
            paste("Simulation completed :-)")
          )
        })
      })
    }, error = function(e) {
      # Print error details to console
      print(paste("Error in simulation:", e$message))
      
      # Display error message to user
      output$sim_message <- renderUI({
        div(
          style = "margin-top: 15px; color: red;",
          icon("exclamation-triangle"),
          ifelse(input$sim_days <= 0 | input$sim_days > 30,
                 "Days must be between 1 and 30",  # Show validation message directly
                 paste("Simulation error:", e$message))  # Prefix for other errors
        )
      })
    })
  })
  
  
  # Hourly simulation plot ====
  output$sim_hourly_plot <- renderPlotly({
    req(sim_results())
    create_hourly_sim_plot(sim_results())
  })
  
  # Daily simulation plot ====
  output$sim_daily_plot <- renderPlotly({
    req(sim_summary())
    
    # Create daily rainfall plot 
    create_daily_sim_plot(sim_summary())
    
  })
  
  # Spatial Visualisation on Map ====
  output$weatherMap <- renderLeaflet({
    leaflet() %>%
      addTiles() %>%
      setView(lng = 103.8198, lat = 1.3521, zoom = 11) # Center on Singapore
  })
  
  # Observer to update slider when data becomes available
  observe({
    req(rain_map_df())
    # Ensure timestamps are POSIXct
    dates_raw <- rain_map_df()$Timestamp
    dates <- as.POSIXct(dates_raw, origin="1970-01-01", tz="Asia/Singapore")
    
    # Get unique timestamps for the slider
    unique_timestamps <- unique(dates)
    unique_range <- range(unique_timestamps)
    
    # Update slider with proper timestamps
    updateSliderInput(
      session, 
      "sim_map_time",
      min = unique_range[1],
      max = unique_range[2],
      value = unique_range[1],
      step = 3600  # Step in seconds (3600 = 1 hour)
    )
    
  })
  
  # Reactive filtered data
  rain_time_df <- reactive({
    req(input$sim_map_time, rain_map_df())
    
    # Get hour from slider input
    input_time <<- input$sim_map_time + 28800
    slider_hour <- format(input_time, "%Y-%m-%d %H")
    
    # First pass: try to find exact hour match
    result <- rain_map_df() %>%
      dplyr::filter(grepl(paste0("^", slider_hour), Timestamp))
    
    return(result)
  })
  
  
  output$wetday_one <- renderPlot({
    req(rain_time_df(), nrow(rain_time_df()) > 0)  # Ensure data exists
    
    # Filter the dataframe to exclude rows with missing weather values
    valid_data <- rain_time_df()[!is.na(rain_time_df()$Rainfall), ]
    
    leafletProxy("weatherMap") %>%
      clearMarkers() %>%
      addWeatherMarkers(
        data = valid_data,
        lng = ~location.longitude,
        lat = ~location.latitude,
        label = lapply(
          sprintf("Station: %s<br>Rainfall: %.1f mm<br>Time: %s",
                  valid_data$name, 
                  valid_data$Rainfall, 
                  valid_data$Timestamp),
          htmltools::HTML),
        icon = ~iconSet[weather]
      )
  })
  
  # Download handler for simulation results ====
  output$download_sim <- downloadHandler(
    filename = function() {
      paste("rainfall_simulation_", format(Sys.time(), "%Y%m%d_%H%M"), ".xlsx", sep = "")
    },
    content = function(file) {
      req(sim_results(), sim_summary())
      write_xlsx(
        list("Summary Statistics" = sim_summary(), 
             "Simulation Results" = sim_results()),  # Named list of dataframes
        file            # Output file
      )
    }
  )
  
  #### Where Page ####
  
  # Initialize the map module for the hotel page
  hotel_map_module <- map_module(input, output, session, map_id = "hotel_map")
  
  # Define a reactive expression that only updates when search button is pressed
  hotel_data <- eventReactive(input$search, {
    # Input validation
    req(input$check_in_date, input$check_out_date, input$num_adults, input$num_rooms)
    
    # Check if dates are valid and in correct order
    if (inherits(input$check_in_date, "Date") && inherits(input$check_out_date, "Date")) {
      if (input$check_out_date <= input$check_in_date) {
        return(NULL)
      }
    }
    
    # Format dates - handle both Date objects and strings
    check_in <- if(inherits(input$check_in_date, "Date")) {
      format(input$check_in_date, "%Y-%m-%d")
    } else {
      input$check_in_date  # Assume it's already a properly formatted string
    }
    
    check_out <- if(inherits(input$check_out_date, "Date")) {
      format(input$check_out_date, "%Y-%m-%d")
    } else {
      input$check_out_date  # Assume it's already a properly formatted string
    }
    
    # Extract budget range
    budgetmin <- input$budget_range[1]
    budgetmax <- input$budget_range[2]
    
    # Fetch data
    withProgress(message = 'Fetching hotel data...', {
      fetch_hotel_data(
        check_in_date = check_in, 
        check_out_date = check_out, 
        num_adults = input$num_adults, 
        num_rooms = input$num_rooms, 
        budgetmin = budgetmin, 
        budgetmax = budgetmax, 
        stars = input$stars, 
        sortby = input$sortby,
        rapidapi_key = rapidapi_key
      )
    })
  })
  
  # Create processed_data as an eventReactive that depends on hotel_data()
  processed_data <- eventReactive(input$search, {
    data <- hotel_data()
    req(data)
    if (is.null(data)) {
      return(NULL)
    }
    
    # Handle date formatting with error checking
    check_in <- if(inherits(input$check_in_date, "Date")) {
      format(input$check_in_date, "%Y-%m-%d")
    } else {
      as.character(input$check_in_date)
    }
    
    check_out <- if(inherits(input$check_out_date, "Date")) {
      format(input$check_out_date, "%Y-%m-%d")
    } else {
      as.character(input$check_out_date)
    }
    
    tryCatch({
      process_hotel_data(data, check_in, check_out)
    }, error = function(e) {
      message("Error in processing hotel data: ", e$message)
      NULL
    })
  })
  
  # Render the map for manual search
  output$hotel_map <- renderLeaflet({
    data <- processed_data()
    
    # Create an initial map if no data
    if (is.null(data)) {
      return(leaflet() %>% 
               addTiles() %>% 
               setView(lng = 103.8198, lat = 1.3521, zoom = 12) %>%
               addControl("Search for hotels to display them on the map", position = "topright"))
    }
    
    # Isolate sortby to prevent updates when only sortby changes (without search)
    sortby_value <- isolate(input$sortby)
    
    # Pass the legend title to the create_hotel_map function
    create_hotel_map(data, sortby_value)
  })
  
  # Error message for manual search tab
  output$error_message <- renderText({
    if (!is.null(input$search) && input$search > 0 && is.null(hotel_data())) {
      return("No hotels were found with the current filters. Please adjust your desired accommodation features and try again.")
    }
    return("")
  })
  
  # Update the checkout date when check-in date changes
  observeEvent(input$check_in_date, {
    if (inherits(input$check_in_date, "Date")) {
      updateDateInput(session, "check_out_date", 
                      min = input$check_in_date + 1,
                      value = if (inherits(input$check_out_date, "Date") && 
                                  input$check_out_date <= input$check_in_date) {
                        input$check_in_date + 1
                      } else {
                        input$check_out_date
                      })
    }
  })
  
  # Error message for manual search tab
  output$error_message <- renderText({
    if (!is.null(input$search) && input$search > 0 && is.null(hotel_data())) {
      return("No hotels were found with the current filters. Please adjust your desired accommodation features and try again.")
    }
    return("")
  })
  
  # Update the checkout date when check-in date changes
  observeEvent(input$check_in_date, {
    if (inherits(input$check_in_date, "Date")) {
      updateDateInput(session, "check_out_date", 
                      min = input$check_in_date + 1,
                      value = if (inherits(input$check_out_date, "Date") && 
                                  input$check_out_date <= input$check_in_date) {
                        input$check_in_date + 1
                      } else {
                        input$check_out_date
                      })
    }
  })
  
  # Apply markers based on active categories
  observe({
    hotel_map_module$update_markers(input$show_layers)
  })
  
  # Handle marker clicks
  observeEvent(input$hotel_map_marker_click, {
    click <- input$hotel_map_marker_click
    
    # Check if click exists and has an ID
    if (is.null(click) || is.null(click$id)) return()
    
    # Known prefixes for attraction markers
    known_prefixes <- c("museum_", "attraction_")
    
    # Check if the ID starts with any of the known prefixes
    if (is.character(click$id) && any(sapply(known_prefixes, function(prefix) startsWith(click$id, prefix)))) {
      # For attraction markers with known prefixes, use the module handler
      hotel_map_module$handle_marker_click(click)
    } else {
      # For any other markers (including hotels), take no action
      # This deliberately ignores hotel markers or any other unknown marker types
      return()
    }
  })
  
  # Render the side panel UI
  output$hotelPageSidePanelUI <- renderUI({
    hotel_map_module$create_side_panel_ui()
  })
  
  # Insert the side panel UI into the page
  insertUI(
    selector = "#hotel_map",
    where = "afterEnd",
    ui = uiOutput("hotelPageSidePanelUI")
  )
  
  # Close panel button handler
  observeEvent(input$closePanel, {
    hotel_map_module$rv$panelVisible <- FALSE
  })
  
  # Toggle the attractions panel
  observeEvent(input$toggle_attractions, {
    # This is handled by the conditionalPanel in the UI
  })
}

############## Run App ############## 
shinyApp(ui = ui, server = server)
