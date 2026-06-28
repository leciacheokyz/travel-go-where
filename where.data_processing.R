## ---------------------------
## DATA PROCESSING FUNCTIONS
## ---------------------------

fetch_hotel_data <- function(check_in_date, check_out_date, num_adults, num_rooms, 
                             budgetmin, budgetmax, stars, sortby, rapidapi_key) {
  # Input validation
  if (!is.character(check_in_date) || !is.character(check_out_date)) {
    stop("Check-in and check-out dates must be character strings in format YYYY-MM-DD")
  }
  
  if (is.null(rapidapi_key) || rapidapi_key == "") {
    stop("API key is required but was not provided")
  }
  
  # API endpoint
  url <- "https://booking-com15.p.rapidapi.com/api/v1/hotels/searchHotels"
  
  # Common query parameters
  queryString <- list(
    dest_id = "-73635",
    search_type = "CITY",
    arrival_date = check_in_date,
    departure_date = check_out_date,
    adults = num_adults,
    room_qty = num_rooms,
    price_min = budgetmin,
    price_max = budgetmax,
    page_number = "1",
    categories_filter = as.character(paste(paste0("class::", stars:5), collapse = ",")),
    sort_by = sortby,
    units = "metric",
    temperature_unit = "c",
    languagecode = "en-us",
    currency_code = "SGD",
    location = "SG"
  )
  
  tryCatch({
    # First API call
    response <- VERB("GET", 
                     "https://booking-com15.p.rapidapi.com/api/v1/hotels/searchHotels", 
                     query = queryString, 
                     add_headers('x-rapidapi-key' = rapidapi_key, 
                                 'x-rapidapi-host' = 'booking-com15.p.rapidapi.com'), 
                     content_type("application/octet-stream"))
    
    content_hotel <- content(response, "text")
    first_parsed_hotel <- fromJSON(content_hotel)
    
    # Second API call for page 2
    queryString$page_number <- "2"
    response_2 <- VERB("GET", 
                       "https://booking-com15.p.rapidapi.com/api/v1/hotels/searchHotels", 
                       query = queryString, 
                       add_headers('x-rapidapi-key' = rapidapi_key, 
                                   'x-rapidapi-host' = 'booking-com15.p.rapidapi.com'), 
                       content_type("application/octet-stream"))
    
    content_hotel2 <- content(response_2, "text")
    second_parsed_hotel <- fromJSON(content_hotel2)
    
    list(first = first_parsed_hotel, second = second_parsed_hotel)
  }, error = function(e) {
    stop("API request failed: ", e$message)
  })
}


process_hotel_data <- function(api_data, check_in_date, check_out_date) {
  data1 <- api_data$first$data$hotels
  if (length(data1) == 0) {
    stop("No hotels were found with the current filters.")
  }
  
  data2 <- api_data$second$data$hotels
  data1$urgency_message <- NULL
  data1 <- data1[, order(colnames(data1))]
  rownames(data1) <- seq(1, nrow(data1))
  
  if (length(data2) > 0) {
    data2 <- data2[, order(colnames(data2))]
    rownames(data2) <- seq(21, 20 + nrow(data2))
  }
  
  # Merge the data
  if (length(data2) > 0) {
    hotel_data_merged <- bind_rows(data1, data2)
  } else {
    hotel_data_merged <- data1
  }
  
  # Calculate nights stay
  nights <- as.numeric(as.Date(check_out_date) - as.Date(check_in_date))
  
  # Extract and process hotel information
  process_hotel_properties(hotel_data_merged, nights)
}

process_hotel_properties <- function(hotel_data, nights) {
  # Extract properties
  properties <- hotel_data$property
  
  data.frame(
    name = properties$name,
    latitude = properties$latitude,
    longitude = properties$longitude,
    min_price = round(properties$priceBreakdown$grossPrice$value, 2),
    review_score = properties$reviewScore,
    review_count = properties$reviewCount,
    label = hotel_data$accessibilityLabel,
    min_price_per_night = round((properties$priceBreakdown$grossPrice$value / nights), 2),
    photo = sapply(properties$photoUrls, function(x) x[1]),
    ranking = seq(1, nrow(properties)),
    stars = sapply(hotel_data$accessibilityLabel, extract_stars),
    distancedt = sapply(hotel_data$accessibilityLabel, extract_distance)
  ) %>% 
    filter(!is.na(latitude) & !is.na(longitude) & !is.na(min_price))
}

extract_stars <- function(label) {
  match <- regmatches(label, regexpr("([0-9]+ out of [0-9]+ stars)", label))
  ifelse(length(match) > 0 && !is.na(match), match, "not specified")
}

extract_distance <- function(label) {
  match <- regmatches(label, regexpr("(\\d+(\\.\\d+)?\\s?(km|m)\\sfrom downtown|In downtown)", label))
  ifelse(length(match) > 0 && !is.na(match), match, "not specified")
}