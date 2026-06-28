render_bw_map <- renderLeaflet({
  leaflet() %>% 
    addTiles(group = "Color") %>%
    addTiles(
      urlTemplate = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
      options = tileOptions(
        className = "grayscale-tiles",
        opacity = 0  # Initially hidden
      ),
      group = "Black & White"
    ) %>% 
    setView(lng = 103.8198, lat = 1.3521, zoom = 12) %>%
    # Add CSS for grayscale effect
    htmlwidgets::onRender("
      function(el, x) {
        var styleSheet = document.createElement('style');
        styleSheet.innerHTML = '.grayscale-tiles { filter: grayscale(100%) !important; -webkit-filter: grayscale(100%) !important; }';
        document.head.appendChild(styleSheet);
      }
    ")
})

# Helper functions
get_category_icon <- function(category) {
  marker_color <- CATEGORY_COLORS[[category]]
  if(is.null(marker_color)) marker_color <- "gray"
  
  awesomeIcons(
    icon = case_when(
      category == "Museum" ~ "building",
      category == "Heritage" ~ "university",
      category == "Shopping" ~ "shopping-cart",
      category == "Nature" ~ "tree",
      category == "Entertainment" ~ "ticket",
      category == "Landmark" ~ "map-marker",
      category == "Nature Reserve" ~ "tree",
      category == "MRT Station" ~ "train",
      TRUE ~ "camera"
    ),
    iconColor = "white",
    markerColor = marker_color,
    library = "fa"
  )
}

calculate_distance <- function(lat1, lng1, lat2, lng2) {
  # Earth radius in kilometers
  R <- 6371
  
  # Convert degrees to radians
  lat1_rad <- lat1 * pi / 180
  lng1_rad <- lng1 * pi / 180
  lat2_rad <- lat2 * pi / 180
  lng2_rad <- lng2 * pi / 180
  
  # Haversine formula
  dlat <- lat2_rad - lat1_rad
  dlng <- lng2_rad - lng1_rad
  a <- sin(dlat/2)^2 + cos(lat1_rad) * cos(lat2_rad) * sin(dlng/2)^2
  c <- 2 * atan2(sqrt(a), sqrt(1-a))
  distance <- R * c
  
  if (distance < 1) {
    return(round(distance * 1000))  # return meters
  } else {
    return(round(distance, 2))  # return km rounded to 2 decimals
  }
}

format_price_level <- function(price_level) {
  if (is.na(price_level)) {
    return("Price: Information not available")
  } else {
    price_text <- paste(rep("$", price_level), collapse = "")
    price_description <- case_when(
      price_level == 1 ~ "Very Affordable",
      price_level == 2 ~ "Affordable",
      price_level == 3 ~ "Pricey",
      price_level == 4 ~ "Luxurious",
      TRUE ~ "Unknown"
    )
    return(paste0(price_text, " (", price_description, ")"))
  }
}

get_nearby_places <- function(lat, lng, api_key, type = "food", radius = 5000) {
  url <- paste0(
    "https://maps.googleapis.com/maps/api/place/nearbysearch/json?",
    "location=", lat, ",", lng,
    "&radius=", radius,
    "&type=", type,
    "&key=", api_key
  )
  
  response <- GET(url)
  content <- content(response, "text")
  result <- fromJSON(content)
  
  if (result$status == "OK" && length(result$results) > 0) {
    places <- result$results
    n <- length(places$name)
    
    # Initialize vectors with NAs to ensure consistent length
    ratings <- rep(NA, n)
    price_levels <- rep(NA, n)
    lats <- rep(NA, n)
    lngs <- rep(NA, n)
    distances <- rep(NA, n)
    place_ids <- rep(NA, n) 
    place_urls <- rep(NA, n)
    
    # Extract ratings if they exist
    if ("rating" %in% names(places)) {
      for (i in 1:n) {
        if (!is.null(places$rating[i]) && !is.na(places$rating[i])) {
          ratings[i] <- places$rating[i]
        }
      }
    }
    
    # Extract price levels if they exist
    if ("price_level" %in% names(places)) {
      for (i in 1:n) {
        if (!is.null(places$price_level[i]) && !is.na(places$price_level[i])) {
          price_levels[i] <- places$price_level[i]
        }
      }
    }
    
    # Extract place IDs for creating URLs
    if ("place_id" %in% names(places)) {
      for (i in 1:n) {
        if (!is.null(places$place_id[i]) && !is.na(places$place_id[i])) {
          place_ids[i] <- places$place_id[i]
          # Create Google Maps URL from place_id
          place_urls[i] <- paste0("https://www.google.com/maps/place/?q=place_id:", place_ids[i])
        }
      }
    }
    
    # Extract coordinates and calculate distances
    for (i in 1:n) {
      if (!is.null(places$geometry$location$lat[i]) && !is.null(places$geometry$location$lng[i])) {
        lats[i] <- places$geometry$location$lat[i]
        lngs[i] <- places$geometry$location$lng[i]
        distances[i] <- calculate_distance(lat, lng, lats[i], lngs[i])
      }
    }
    
    # Create dataframe with consistent dimensions
    places_df <- data.frame(
      name = places$name,
      rating = ratings,
      vicinity = places$vicinity,
      type = type,
      price_level = price_levels,
      lat = lats,
      lng = lngs,
      distance = distances,
      place_id = place_ids,
      url = place_urls,
      stringsAsFactors = FALSE
    )
    
    # Sort by distance
    places_df <- places_df[order(places_df$distance), ]
    
    return(places_df)
  } else {
    return(data.frame(
      name = character(0), 
      rating = numeric(0), 
      vicinity = character(0), 
      type = character(0), 
      price_level = numeric(0),
      lat = numeric(0),
      lng = numeric(0),
      distance = numeric(0),
      url = numeric(0),
      stringsAsFactors = FALSE
    ))
  }
}

sort_places <- function(places_df, sort_by = "distance") {
  if (nrow(places_df) == 0) {
    return(places_df)
  }
  
  if (sort_by == "rating") {
    # Sort by rating (descending), handling NA values (they go to the end)
    places_df <- places_df[order(-places_df$rating, na.last = TRUE), ]
  } else {
    # Default sort by distance (ascending)
    places_df <- places_df[order(places_df$distance), ]
  }
  
  return(places_df)
}