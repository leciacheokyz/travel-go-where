# WanderWise App

## Overview

WanderWise is an interactive R Shiny application designed to help travelers plan their visit to Singapore. The app provides comprehensive information about tourist attractions, MRT stations, hotel rates, visitor statistics, and weather patterns. Users can search for accommodations via Booking.com API integration, with results that can be overlaid with nearby attractions and transit options on the interactive map. All these features help users make informed decisions about when to visit, what to do, and where to stay.

## App Navigation Structure

The application is organized into three main sections:

1.  **WHAT TO DO?** - Explore attractions and points of interest in Singapore
2.  **WHEN TO GO?** - Analyze visitor trends, hotel rates, and weather patterns to determine optimal travel timing
    -   Sub-tabs:
        -   CROWDS: Visitor statistics by month and country
        -   HOTEL RATES: Hotel pricing trends by property size
        -   WEATHER: Temperature and rainfall patterns with customizable simulation
3.  **WHERE TO STAY?** - Find and filter hotels based on your preferences and budget

## File Structure

    Final Final Project Files/
    ├── R Source Files
    │   ├── app.R                     # Main application file
    │   ├── prerun.data_preparation.R # Data preprocessing script
    │   ├── what.data_processing.R    # "What to do" section data processing
    │   ├── what.plot_functions.R     # "What to do" section visualization functions
    │   ├── what.ui.R                 # "What to do" section UI components
    │   ├── when.data_processing.R    # "When to go" section data processing
    │   ├── when.plot_functions.R     # "When to go" section visualization functions
    │   ├── where.data_processing.R   # "Where to stay" section data processing
    │   └── where.plot_functions.R    # "Where to stay" section visualization functions
    │   
    ├── Data Files
    │   ├── GeoJSON Files
    │   │   ├── LTAMRTStationExitGEOJSON.geojson   # MRT station location data
    │   │   ├── MuseumsGEOJSON.geojson             # Museum location data
    │   │   └── TouristAttractions.geojson         # Tourist attraction data
    │   │
    │   ├── CSS Files
    │   │   └── styles.css            # Main application styling
    │   │
    │   └── CSV Files
    │       ├── all_readings.csv              # Hourly rainfall data for 2024
    │       ├── all_weather.csv               # Processed monthly weather data (1975-2024) optimized for graphing
    │       ├── hotel.csv                     # Hotel information
    │       ├── MonthlyWeatherSummary.csv     # Raw monthly weather data
    │       ├── rain_stations.csv             # Rainfall station data
    │       └── sgvisitors_nationality.csv    # Visitor nationality data

## Features

### Interactive Map Visualization

-   **Customizable map view** with filter options for different types of points of interest:
    -   MRT Stations
    -   Museums
    -   Heritage sites
    -   Shopping areas
    -   Nature spots
    -   Entertainment venues
    -   Landmarks
-   **Map style options** including "Black & White" theme
-   **Hotel visualization** with color-coded markers based on customisable ranges for:
    -   Price

    -   Popularity

    -   Review Scores

    -   Distance to City Center

### Tourism Data Analysis

-   **Visitor Rates by Month**
    -   Historical trends from 2015-2018 compared with current 2024 data
    -   Visualization of monthly visitor patterns
    -   Note: COVID years (2020-2023) excluded as they're unrepresentative of normal trends
-   **Tourist Numbers by Country**
    -   Breakdown of monthly tourist arrivals by region
    -   Includes data for Africa, Americas, Europe, Greater China, North Asia, Oceania, South Asia, Southeast Asia, and West Asia
    -   Shows seasonal patterns in visitation from different regions

### Hotel Information

-   **Hotel Room Rates by Size**
    -   Historical pricing data from 2015-2024
    -   Categorized by hotel size (Large: 300+ rooms, Medium: 101-299 rooms, Small: ≤100 rooms)
    -   Interactive plotly visualization with rangeslider for custom date range selection
    -   Button shortcuts for quick access to 1-year, 5-years, or all historical data views
    -   Identifies seasonal pricing patterns and best times for deals
-   **Hotel Search Functionality**
    -   Integration with Booking.com API to fetch real-time accommodation data
    -   Search criteria including:
        -   Check-in/out dates
        -   Number of adults
        -   Number of rooms
        -   Budget range
        -   Minimum star rating
    -   Sort options by price, popularity, distance to city center, and review scores
    -   Results displayed on interactive map with price-based color coding
    -   Option to overlay hotels with attractions and MRT stations for optimal location planning

### Weather Information

-   **Historical Weather Patterns**
    -   Temperature trends by month
    -   Rainfall data (number of rainy days or monthly total rainfall)
    -   Year range selection for analysis (1975-2024)
-   **Weather Simulation**
    -   Customisable arrival date and trip length
    -   Advanced rainfall forecasting based on historical patterns
    -   Multiple visualization options:
        -   Hourly rainfall charts with data from multiple monitoring stations
        -   Daily rainfall totals shown in bar chart format
        -   Interactive map visualization with time slider to see rainfall patterns across locations
    -   Interactive features like legend isolation and comparison between locations
    -   Option to download simulation results

## Data Sources

-   **What To Do Page:**
    -   Museums and Heritage Sites: [National Heritage Board via data.gov.sg](https://data.gov.sg/datasets?query=museums&page=1&resultId=d_800f80592dc0b8eb0c784b1122dad45e)
    -   Tourist Attractions: [Singapore Tourism Board (STB) via data.gov.sg](https://data.gov.sg/datasets?query=tourist+attractions&page=1&resultId=d_0f2f47515425404e6c9d2a040dd87354)
    -   MRT Station Locations: [Land Transport Authority (LTA) DataMall](https://datamall.lta.gov.sg)
-   **When To Go Page:**
    -   Visitor Statistics by Nationality: [Singapore Tourism Board via Singapore Department of Statistics](https://tablebuilder.singstat.gov.sg/table/TS/M550001)
    -   Hotel Room Rates: [Singapore Tourism Board via Singapore Department of Statistics](https://tablebuilder.singstat.gov.sg/table/TS/M550081)
    -   Hourly Rainfall Data: [National Environment Agency (NEA) via data.gov.sg](https://data.gov.sg/datasets/d_6580738cdd7db79374ed3152159fbd69/view)
    -   Monthly Temperature and Rainfall: [National Environment Agency via Singapore Department of Statistics](https://data.gov.sg/datasets/d_1744ca68dc7ed37221b17c441042405e/view)
-   **Where To Stay Page:**
    -   Accommodation Data: [Booking.com API via RapidAPI](https://rapidapi.com/DataCrawler/api/booking-com15)

## Running the Application

1.  Open app.R in RStudio

2.  Install required packages if not already installed:

    ``` r
    install.packages(c("shiny", "shinyBS", "shinyWidgets", "shinythemes", 
                      "shinydashboard", "bslib", "RColorBrewer", "Polychrome", 
                      "jsonlite", "rvest", "leaflet", "leaflet.extras", "sf", 
                      "lubridate", "plotly", "tidyr", "stringr", "httr", 
                      "mgcv", "MASS", "fitdistrplus", "writexl", "dplyr"))
    ```

3.  Source all files and load data (this happens automatically in app.R)

4.  Click the "Run App" button in RStudio
