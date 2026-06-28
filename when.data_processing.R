# Visitor Data =====

# Load and clean visitor data
load_visitor_data <- function() {
  tourist_df <- read.csv("sgvisitors_nationality.csv")
  
  # Process total visitors data
  visitors <- data.frame(t(tourist_df[10:11,1:ncol(tourist_df)]), row.names=NULL)
  colnames(visitors) <- visitors[1, ]
  visitors <- visitors %>%
    slice(-1) %>%
    separate(`Data Series`, into = c("Year", "Month"), sep=" ") %>%
    mutate(Year = as.numeric(Year)) %>%
    rename("Total Visitors" = `Total International Visitor Arrivals By Inbound Tourism Markets`) %>%
    mutate(`Total Visitors` = as.numeric(`Total Visitors`))
  
  return(visitors)
}

# Load and clean country-specific visitor data
load_country_data <- function() {
  tourist_df <- read.csv("sgvisitors_nationality.csv")
  
  markets <- c("Southeast Asia", "Greater China", "North Asia", "South Asia", 
               "West Asia", "Americas", "Europe", "Oceania", "Africa")
  
  visitors <- data.frame(t(tourist_df[10:nrow(tourist_df),1:ncol(tourist_df)]), row.names = NULL)
  colnames(visitors) <- trimws(visitors[1, ])
  visitors <- visitors[-1, ] %>%
    dplyr::select(all_of(c("Data Series", markets))) %>%
    separate(`Data Series`, into = c("Year", "Month"), sep = " ") %>%
    mutate(Year = as.numeric(Year)) %>%
    filter(Year == 2024) %>%
    mutate_at(vars(-Year, -Month), as.numeric)
  
  # Reshape to long format
  visitors_long <- visitors %>%
    pivot_longer(cols = -c(Year, Month), 
                 names_to = "Country", 
                 values_to = "Visitors")
  
  return(visitors_long)
}

# Hotel Data =====

load_roomrate_data <- function() {
  Roomdate <- read.csv("hotel.csv")
  Roomdate <- Roomdate %>%
    mutate(Date = parse_date_time(DataSeries, orders = "Yb"),
           Year = format(Date, "%Y")) %>%
    filter(Year >= "2015")
  
  return(Roomdate)
}

# Weather Data =====
# Historical Weather Data =====
# Function to read and process weather data
process_weather_data <- function() {
  message("Loading data and preparing simulation inputs...")
  
  monthly_weather_df <- read.csv("MonthlyWeatherSummary.csv")
  colnames(monthly_weather_df) <- gsub("^X", "", colnames(monthly_weather_df))
  
  monthly_weather_df[,-1] <- monthly_weather_df[,-1] %>%
    mutate(across(where(is.character), ~ na_if(., "na"))) %>%
    mutate(across(everything(), as.double))
  
  # Pivot longer to make date into a column, then wider to give each type of weather data its own column
  monthly_weather_df <- monthly_weather_df %>%
    pivot_longer(-DataSeries, names_to = "YearMonth", values_to = "Value") %>%
    pivot_wider(names_from = DataSeries, values_from = Value)
  
  # Get a year and a month column 
  weather_df <- monthly_weather_df %>%
    mutate(
      # Create parsed date from original YearMonth string
      ParsedDate = parse_date_time(YearMonth, orders = "Yb"),
      
      # Extract month and year from parsed date
      Month = month(ParsedDate, label = TRUE, abbr = TRUE),
      Year = year(ParsedDate)
    ) %>%
    mutate(`AvgDailyTemp` = (`Air Temperature Means Daily Maximum` + `Air Temperature Means Daily Minimum`) / 2) %>% 
    dplyr::select(YearMonth, Year, Month, `AvgDailyTemp`, everything())
  
  return(weather_df)
}

# Function to calculate monthly statistics for a given year range
calculate_monthly_stats <- function(weather_df, start_year = 2015, end_year = 2024) {
  monthly_avg_summary <- weather_df %>%
    filter(Year >= start_year, Year <= end_year) %>%
    group_by(Month) %>%
    summarise(
      `Mean Daily Temperature`   = round(mean(`AvgDailyTemp`, na.rm = TRUE), 2),
      `Highest Air Temperature`  = round(max(`Air Temperature Absolute Extremes Maximum`, na.rm = TRUE), 2),
      `Lowest Air Temperature`   = round(min(`Air Temperature Absolute Extremes Minimum`, na.rm = TRUE), 2),
      `Monthly Total Rainfall`   = round(mean(`Total Rainfall`, na.rm = TRUE), 2),
      `Number of Rainy Days`     = round(mean(`Number Of Rainy Days`, na.rm = TRUE), 2),
      .groups = "drop"
    )
  
  return(monthly_avg_summary)
}

## Weather Simulation ====
prepare_simulation_data <- function() {
  
  hourly_data <- read.csv("all_readings.csv")
  monthly_historical <- read.csv("all_weather.csv")
  
  # Clean and prepare hourly data
  hourly_clean <- hourly_data %>%
    distinct() %>%
    dplyr::mutate(timestamp = parse_date_time(timestamp, orders = "ymdHMSz", tz = "Etc/GMT-8"),
                  timestamp = round_date(timestamp, unit = "hour"))
  
  # Fill in missing values
  complete_timestamps <- seq(
    from = floor_date(min(hourly_clean$timestamp)),
    to = ceiling_date(max(hourly_clean$timestamp)),
    by = "1 hour")
  
  complete_timeloc <- expand_grid(
    timestamp = complete_timestamps,
    stationId = unique(hourly_clean$stationId))
  
  hourly_filled <- complete_timeloc %>%
    left_join(hourly_clean, by = c("timestamp", "stationId")) %>%
    distinct(timestamp, stationId, .keep_all = TRUE) %>%
    dplyr::mutate(value = replace_na(value, 0))
  
  # Calculate average rainfall per rainy day
  monthly_prepared <- monthly_historical %>%
    dplyr::mutate(
      AvgRainPerRainyDay = Total.Rainfall / Number.Of.Rainy.Days,
      Month = factor(Month, levels = month.abb)
    )
  
  # Model trends in total monthly rainfall
  total_rain_model <- gam(Total.Rainfall ~ s(Year) + factor(Month),
                          data = monthly_prepared)
  
  # Prepare future predictions
  monthly_2025 <- data.frame(
    Year = 2025,
    Month = factor(month.abb, levels = month.abb)
  ) %>%
    dplyr::mutate(
      TotalRainfall = predict(total_rain_model, newdata = .),
      # Get historical averages for other parameters
      RainyDays = sapply(Month, function(m) {
        mean(monthly_prepared$Number.Of.Rainy.Days[monthly_prepared$Month == m])
      }),
      AvgRainPerRainyDay = sapply(Month, function(m) {
        mean(monthly_prepared$Total.Rainfall[monthly_prepared$Month == m] /
               monthly_prepared$Number.Of.Rainy.Days[monthly_prepared$Month == m])
      })
    ) %>%
    dplyr::mutate(
      RainProb = RainyDays / days_in_month(format(as.Date(paste0("01", Year, Month), 
                                                          format = "%d%Y%b"), "%Y-%m-%d")),
      DailyShape = 2,  # Shape parameter
      DailyRate = DailyShape / AvgRainPerRainyDay
    )
  
  # Hourly patterns within day
  hourly_profiles <- hourly_filled %>%
    dplyr::filter(value > 0) %>%
    dplyr::mutate(
      Hour = hour(timestamp),
      Month = month(timestamp)
    ) %>%
    dplyr::group_by(Month, Hour) %>%
    dplyr::summarise(
      ProbRain = mean(value > 0),
      AvgRain = mean(value),
      .groups = 'drop'
    ) %>%
    dplyr::group_by(Month) %>%
    dplyr::mutate(
      Profile = AvgRain / sum(AvgRain)  # Normalized hourly profile
    )
  
  # Spatial correlation
  location_corr <- hourly_filled %>%
    pivot_wider(names_from = stationId, values_from = value) %>%
    dplyr::select(!timestamp) %>%
    cor(use = "pairwise.complete.obs")
  
  # Return list of prepared objects
  return(list(
    monthly_prediction = monthly_2025,
    hourly_profiles = hourly_profiles,
    stations = unique(hourly_clean$stationId),
    location_corr = location_corr
  )
  )
}

#' Sample hourly rainfall profile for a given month
#' 
#' @param month Integer (1-12) representing the month
#' @return Vector of hourly rainfall distribution proportions
#' @export
sample_hourly_profile <- function(month, hourly_profiles) {
  profile <- hourly_profiles %>%
    dplyr::filter(Month == month) %>%
    arrange(Hour) %>%
    pull(Profile)
  
  # Add some randomness to the profile
  profile * runif(length(profile), 0.8, 1.2)
}

#' Simulate rainfall sequence for multiple locations
#' 
#' @param start_date Character string in format "YYYY-MM-DD"
#' @param n_days Number of days to simulate
#' @param locations Character vector of station IDs
#' @param seed Optional random seed for reproducibility
#' @return Dataframe with simulated hourly rainfall values
#' @export


simulate_rainfall_sequence <- function(start_date, n_days, sim_data) {
  locations <- sim_data$stations
  location_corr <- sim_data$location_corr
  monthly_2025 <- sim_data$monthly_prediction 
  hourly_profiles <- sim_data$hourly_profiles
  
  n_locations <- length(locations)
  
  # Initialize results
  ts <- seq(from = floor_date(start_date),
            by = "1 hour",
            length.out = n_days * 24)
  
  results <- expand.grid(
    Timestamp = ts,
    Station.ID = locations,
    Rainfall = 0,
    stringsAsFactors = FALSE
  ) %>%
    dplyr::mutate(
      Date = as.Date(Timestamp),
      Month = month(Timestamp),
      Hour = hour(Timestamp)
    )
  
  # Get unique dates in the sequence
  simulation_dates <- unique(results$Date)
  
  for (n in 1:length(simulation_dates)) {
    current_date <- simulation_dates[n]
    current_month <- month(current_date)
    month_params <- monthly_2025 %>% 
      dplyr::filter(Month == month.abb[current_month])
    
    # Determine if day is rainy
    is_rainy <- rbinom(1, 1, month_params$RainProb)
    
    if (is_rainy) {
      # Simulate daily total rainfall (gamma distribution)
      daily_total <- rgamma(1,
                            shape = month_params$DailyShape,
                            rate = month_params$DailyRate)
      
      # Get hourly profile for this month
      hourly_profile <- sample_hourly_profile(current_month, hourly_profiles)
      
      # Generate spatial pattern (multivariate normal)
      spatial_factors <- exp(mvrnorm(1,
                                     mu = rep(0, n_locations),
                                     Sigma = location_corr))
      spatial_factors <- spatial_factors / sum(spatial_factors) * n_locations
      
      # Distribute rainfall across hours and locations
      for (h in 0:23) {
        hour_idx <- which(results$Date == current_date & results$Hour == h)
        
        # Calculate base rainfall for this hour
        hour_rain <- daily_total * hourly_profile[h+1]
        
        # Apply spatial distribution
        results$Rainfall[hour_idx] <- hour_rain * spatial_factors
      }
    }
  }
  
  results <- merge(results, station_coords, by.x = 'Station.ID', by.y = 'id',  all.y = TRUE)
  
  return(results %>% 
           dplyr::select(!deviceId) %>%  # Removes deviceId column if it exists
           dplyr::arrange(Timestamp)            # Sorts by Timestamp in ascending order
  ) 
}

#' Aggregate simulated rainfall to daily totals
#' 
#' @param sim_results Dataframe of hourly simulation results
#' @return Dataframe with daily rainfall totals by station
#' @export
aggregate_to_daily <- function(sim_results) {
  sim_results %>%
    dplyr::group_by(Date) %>%
    dplyr::summarize(
      Daily_Rainfall = sum(Rainfall, na.rm = T),
      .groups = 'drop'
    )
}