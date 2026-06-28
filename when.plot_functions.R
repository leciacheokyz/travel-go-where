library(plotly)
library(dplyr)
library(tidyr)

# Visitor Tab =====
# Create monthly visitor trends plot
create_monthly_trends_plot <- function(visitors_data) {
  visitors_hist <- visitors_data %>%
    filter(Year %in% c(2015:2018, 2024)) %>%
    mutate(Month = factor(Month, levels = month.abb))
  
  Line_color <- c("lightblue", "cadetblue", "cornflowerblue", "deepskyblue2", "red")
  
  fig <- plot_ly(visitors_hist, 
                 x = ~Month, 
                 y = ~`Total Visitors`,
                 color = ~factor(Year),
                 type = 'scatter',
                 mode = 'lines',
                 line = list(width = 1.5),
                 colors = Line_color) %>%
    layout(
      title = list(
        text = "Monthly Visitor Trends (2015-2018 +2024)",
        font = list(size = 14)
      ),
      xaxis = list(
        title = "Month",
        tickangle = -45
      ),
      yaxis = list(
        title = "Number of Visitors",
        range = list(0, 1.1*max(visitors_hist$`Total Visitors`))
      ),
      showlegend = TRUE,
      legend = list(title = list(text = "Year")),
      hovermode = "x unified",
      plot_bgcolor = 'white',
      paper_bgcolor = 'white',
      annotations = list(
        x = 1, y = -0.3,
        text = "Note: COVID year data unrepresentative of future trends",
        showarrow = FALSE,
        xref = 'paper', yref = 'paper',
        font = list(size = 10, color = "red")
      )
    )
  
  return(fig)
}

# Create country visitor plot
create_country_visitor_plot <- function(country_data) {
  fig <- plot_ly(country_data, 
                 x = ~Month, 
                 y = ~Visitors,
                 color = ~factor(Country),
                 type = 'scatter',
                 mode = 'lines',
                 line = list(width = 1.5),
                 colors = "Set1") %>%
    layout(
      title = list(
        text = "Monthly Tourist Arrivals in Singapore (2024) by Country",
        font = list(size = 14)
      ),
      xaxis = list(
        title = "Month",
        categoryorder = "array",
        categoryarray = month.abb[1:12],
        tickangle = -45
      ),
      yaxis = list(
        title = "Number of Visitors",
        tickformat = ",.0f"
      ),
      hovermode = "x",
      legend = list(
        orientation = "h",
        y = -0.3
      ),
      margin = list(b = 100)
    )
  
  return(fig)
}


# Hotel Tab =====

create_hotel_rates_plot <- function(room_data) {
  fig <- plot_ly(room_data, x = ~Date) %>%
    add_lines(y = ~StandardAverageRoomRate..AverageRoomRate.HotelWith300OrMoreRooms, name = "Large Hotels") %>%
    add_lines(y = ~StandardAverageRoomRate..AverageRoomRate.HotelWith101.299Rooms, name = "Medium Hotels") %>%
    add_lines(y = ~StandardAverageRoomRate..AverageRoomRate.HotelWith100RoomsAndLess, name = "Small Hotels") %>%
    layout(
      title = "Monthly Average Room Rates in Singapore",
      xaxis = list(
        rangeslider = list(type = "date"),
        rangeselector = list(
          buttons = list(
            list(
              count = 1,
              label = "1 year",
              step = "year",
              stepmode = "backward"),
            list(
              count = 5,
              label = "5 years",
              step = "year",
              stepmode = "backward"),
            list(label = "Display All", step = "all"))
        ),
        tickangle = -45
      ),
      
      yaxis = list(title = "Average Room Rate per Night (SGD)",
                   range = list(0,360)),
      hovermode = "x unified"
    )
  return(fig)
}

# Weather Tab ====
# Historical Weather Data =====
### Hist Weather Graph with double axes
create_weather_plot <- function(monthly_avg_summary,
                                secondary_metric = "rainy_days", 
                                width = 900, 
                                height = 500) {
  # Start with your base temperature plot
  fig <- plot_ly(monthly_avg_summary, 
                 x = ~Month, y = ~`Highest Air Temperature`, 
                 type = 'scatter', mode = 'lines',
                 line = list(color = 'transparent'),
                 showlegend = FALSE, name = 'High')
  
  fig <- fig %>% add_trace(y = ~`Lowest Air Temperature`, 
                           type = 'scatter', mode = 'lines',
                           fill = 'tonexty', 
                           fillcolor = 'rgba(205,79,57,0.2)', 
                           line = list(color = 'transparent'),
                           showlegend = FALSE, name = 'Low')
  
  fig <- fig %>% add_trace(y = ~`Mean Daily Temperature`, 
                           type = 'scatter', mode = 'lines',
                           line = list(color = 'rgb(205,79,57)', width = 1.4),
                           name = 'Average Temperature')
  
  # Determine which metric to use for secondary y-axis
  if (secondary_metric == "rainy_days") {
    secondary_name <- "Number of Rainy Days"
    secondary_value <- ~`Number of Rainy Days`
    y_range <- list(0, 30)
  } else {  # total_rainfall
    secondary_name <- "Monthly Total Rainfall (mm)"
    secondary_value <- ~`Monthly Total Rainfall`
    # Set appropriate range based on data
    max_val <- max(monthly_avg_summary$`Monthly Total Rainfall`, na.rm = TRUE)
    y_range <- list(0, ceiling(max_val * 1.3))
  }
  # Add bar chart for secondary metric on secondary y-axis
  fig <- fig %>% add_trace(
    x = ~Month,
    y = secondary_value,
    type = 'bar',
    marker = list(
      color = 'rgba(141,182,205,0.6)',  
      line = list(color = 'rgba(74,112,139,0.5)', width = 0.6)  
    ),
    name = secondary_name,
    yaxis = 'y2'
  )
  
  # Update layout to include the secondary y-axis with adjusted dimensions
  fig <- fig %>% layout(
    title = list(
      text = paste("Temperature and", secondary_name, "by Month"),
      x = 0.45,  # Center the title
      xanchor = "center"
    ),
    paper_bgcolor = 'rgb(255,255,255)',
    plot_bgcolor = 'rgb(229,229,229)',
    
    # Set overall width and height
    width = 900,  # Wider overall figure
    height = 500,
    
    # Add margins to create space for axis titles
    margin = list(
      l = 0,   # Left margin
      r = 60,   # Right margin - increase for y2 axis title
      b = 80,   # Bottom margin
      t = 50,   # Top margin
      pad = 2   # Padding
    ),
    
    # Define the overall plot domain to make the graph narrower within the wider figure
    xaxis = list(
      title = "Month",
      gridcolor = 'rgb(255,255,255)',
      showgrid = TRUE,
      showline = FALSE,
      showticklabels = TRUE,
      tickcolor = 'rgb(127,127,127)',
      ticks = 'outside',
      zeroline = FALSE,
      domain = c(0.1, 0.85)  # Make graph area narrower within the figure
    ),
    
    yaxis = list(
      title = "Temperature (°C)",
      gridcolor = 'rgb(255,255,255)',
      showgrid = TRUE,
      showline = FALSE,
      showticklabels = TRUE,
      tickcolor = 'rgb(139,54,38)',
      titlefont = list(color = 'rgb(139,54,38)'),
      tickfont = list(color = 'rgb(139,54,38)'),
      ticks = 'outside',
      zeroline = FALSE,
      range = c(0, 40)
    ),
    
    # Right y-axis with extra spacing
    yaxis2 = list(
      title = list(
        text = secondary_name,
        standoff = 20  # Add space between title and axis
      ),
      overlaying = "y",
      side = "right",
      showgrid = FALSE,
      showticklabels = TRUE,
      ticks = 'outside',
      range = y_range,
      tickcolor = 'rgb(74,112,139)',
      titlefont = list(color = 'rgb(74,112,139)'),
      tickfont = list(color = 'rgb(74,112,139)')
    ),
    
    legend = list(
      orientation = "h",
      x = 0.5,
      xanchor = "center",
      y = -0.2,  # Moved down slightly for better spacing
      yanchor = "top"
    ),
    barmode = 'group'
  )
  
  return(fig)
}

## Weather Simulation ====
create_hourly_sim_plot <- function(dataframe){
  plot_data <- dataframe %>%
    dplyr::mutate(Station.ID = factor(Station.ID))
  
  # Get unique stations after cleaning
  unique_stations <- levels(plot_data$Station.ID)
  n_stations <- length(unique_stations)
  
  # Create color palette - now using a more robust method
  color_palette <- Polychrome::createPalette(n_stations, c("#EE2C2C", "#228B22", "#4876FF"))
  names(color_palette) <- unique_stations  # Explicitly name colors
  
  # Create hourly rainfall plot
  plot_ly() %>%
    add_lines(
      data = plot_data,
      x = ~Timestamp,
      y = ~Rainfall,
      color = ~Station.ID,
      colors = color_palette,
      name = ~name,
      hovertemplate = paste(
        "<b>%{text}</b><br>",  # Location name
        "Time: %{x|%Y %b %d, %H:%M:%S}<br>",
        "Rainfall: %{y:.2f} mm",
        "<extra></extra>"  # Hides trace name
      ),
      text = ~name
    ) %>%
    layout(
      title = "Simulated Hourly Rainfall",
      xaxis = list(
        title = "Time",
        rangeslider = list(type = "date"),
        rangeselector = list(
          buttons = list(
            list(count = 1,
                 label = "1 day",
                 step = "day",
                 stepmode = "backward"),
            list(count = 3,
                 label = "3 days",
                 step = "day",
                 stepmode = "backward"),
            list(label = "Display All", step = "all"))
        )
      ),
      yaxis = list(title = "Rainfall (mm)"),
      hovermode = "closest"
    )
}

create_daily_sim_plot <- function(dataframe) {
  # Create daily rainfall plot 
  plot_ly() %>%
    add_bars(
      data = dataframe,
      x = ~Date,
      y = ~Daily_Rainfall,
      hovertemplate = "%{x|%b %d, %Y}:<br>%{y:.0f} mm<extra></extra>"
    ) %>%
    layout(
      title = "Simulated Daily Rainfall Totals",
      xaxis = list(title = "Date"),
      yaxis = list(title = "Daily Rainfall (mm)")
    )
}

create_rain_map_data <- function(sim_results){
  rain_map_df <- sim_results %>%
    dplyr::mutate(
      Timestamp = format(Timestamp, "%Y-%m-%d %H:%M:%S"),
      day_night = ifelse(hour(Timestamp) >= 7 & hour(Timestamp) < 19, "day", "night"),
      weather = case_when(
        Rainfall == 0 & day_night == "day" ~ "sunny",
        Rainfall == 0 & day_night == "night" ~ "clear_night",
        Rainfall > 0 & Rainfall <= 2.54 ~ "light_rain",
        Rainfall > 2.54 & Rainfall <= 6 ~ "rain",
        Rainfall > 6 ~ "heavy_rain",
        TRUE ~ NA_character_
      )
    )
  return(rain_map_df)
}

create_icon_set <- function(){ # Define icons
  weatherIconList(
    sunny = makeWeatherIcon(icon = "day-sunny",
                            markerColor = "orange",
                            iconColor = "white",
                            extraClasses = NULL),
    clear_night = makeWeatherIcon(icon = "night-clear",
                                  markerColor = "darkblue",
                                  iconColor = "white",
                                  extraClasses = NULL),
    light_rain = makeWeatherIcon(icon = "sprinkle",
                                 markerColor = "lightblue",
                                 iconColor = "royalblue4",
                                 extraClasses = NULL),
    rain = makeWeatherIcon(icon = "rain-mix",
                           markerColor = "gray",
                           iconColor = "white",
                           extraClasses = NULL),
    heavy_rain = makeWeatherIcon(icon = "hail",
                                 markerColor = "black",
                                 iconColor = "white",
                                 extraClasses = NULL)
  )
}

