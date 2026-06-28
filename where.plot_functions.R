## ---------------------------
## MAP RENDERING FUNCTIONS
## ---------------------------

create_hotel_popup <- function(df) {
  paste0(
    "<strong>", df$name, "</strong><br>",
    "<img src='", df$photo, "' width='200px'><br><br>",
    "<b>Minimum Price:</b> ", df$min_price, " SGD<br>",
    "<b>Minimum price per night:</b> ", df$min_price_per_night, " SGD<br>",
    "<b>Review Score (out of 10):</b> ", df$review_score, "<br>",
    "<b>Review Count:</b> ", df$review_count, "<br>",
    "<b>Stars:</b> ", df$stars, "<br>",
    "<b>Distance from downtown:</b> ", df$distancedt, "<br>",
    "<b>Ranking:</b> ", df$ranking
  )
}

create_hotel_map <- function(df, sort_by) {
  
  legend_title <- if (sort_by == "price") {
    "Hotel ranking by price"
  } else if (sort_by == "popularity") {
    "Hotel ranking by popularity"
  } else if (sort_by == "bayesian_review_score") {
    "Hotel ranking by review score"
  } else if (sort_by == "distance") {
    "Hotel ranking by distance to center"
  } else {
    "Hotel ranking"
  }
  
  # Define color palette based on ranking
  color_palette <- colorNumeric(
    palette = rev(brewer.pal(9, "RdYlGn")),
    domain = df$ranking
  )
  
  # Create the map
  leaflet(df) %>%
    addTiles() %>%
    addCircleMarkers(
      ~longitude, ~latitude,
      clusterOptions = markerClusterOptions(
        maxClusterRadius = 10,
        spiderfyDistanceMultiplier = 15,
        iconCreateFunction = JS(
          "function(cluster) {
            var count = cluster.getChildCount();
            var size = count < 10 ? 25 : count < 50 ? 40 : 50;
            var color = '#000000';  // Black
            return L.divIcon({
              html: '<div style=\"background-color: rgba(190, 190, 190, 0.7); width:' + size + 'px; height:' + size + 'px; border-radius:50%; display:flex; align-items:center; justify-content:center; color:black; font-weight:bold; font-size:14px;\">' + count + '</div>',
              className: '',  // Remove default Leaflet classes to avoid box
              iconSize: [size, size]
            });
          }"
        )
      ),
      radius = 10,
      color = ~color_palette(ranking),
      fillOpacity = 0.9,
      popup = create_hotel_popup(df)
    ) %>%
    addLegend(
      position = "topright", 
      pal = color_palette, 
      values = ~ranking,
      title = legend_title,
      opacity = 1
    )
}