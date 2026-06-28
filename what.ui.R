###########################################
# What to do (UI & Server)
###########################################
map_html_string <- "
      body {
        font-family: Roboto, sans-serif;
      }
      
      .outer {
        position: fixed; top: 50px; left: 0; right: 0; bottom: 0;
        overflow: hidden; padding: 0; background: #f8f9fa;
      }
      
      .leaflet-tooltip {
        font-size: 16px !important;
        font-weight: bold !important;
        background: rgba(255, 255, 255, 0.8) !important;
        border-radius: 5px !important;
        padding: 5px !important;
      }
      
      #map { width: 100%; height: 100%; }
      #sidePanel {
        position: fixed; right: 0; top: 50px; bottom: 0;
        width: 40%; background: white; padding: 30px;
        box-shadow: -5px 0 10px rgba(0,0,0,0.2);
        overflow-y: auto;
        font-family: Roboto, sans-serif;
        transition: transform 0.3s ease-in-out;
      }
      #sidePanel.hidden {
        transform: translateX(100%);
      }
      #sidePanel img { width: 100%; height: auto; border-radius: 10px; margin-bottom: 15px; }
      .location-title { font-size: 24px; font-weight: bold; margin-bottom: 15px; }
      .location-description { font-size: 16px; line-height: 1.6; margin-bottom: 10px; }
      .location-address { font-weight: bold; font-size: 14px; margin-top: 10px; }
      .website-link { margin-top: 15px; display: block; color: #007bff; font-weight: bold; }
      
      .close-btn {
        position: absolute;
        top: 10px;
        right: 10px;
        background-color: #f44336;
        color: white;
        border: none;
        border-radius: 50%;
        width: 30px;
        height: 30px;
        font-size: 16px;
        cursor: pointer;
        display: flex;
        align-items: center;
        justify-content: center;
        box-shadow: 0 2px 5px rgba(0,0,0,0.2);
      }
      .close-btn:hover {
        background-color: #d32f2f;
      }
      
      #filter-legend {
        position: fixed;
        bottom: 20px;
        left: 10px;
        background-color: white;
        padding: 10px;
        border-radius: 5px;
        box-shadow: 0 2px 10px rgba(0,0,0,0.2);
        z-index: 1000;
        max-height: 70vh;
        overflow-y: auto;
      }
      .filter-item {
        display: flex;
        align-items: center;
        margin-bottom: 4px;
        cursor: pointer;
      }
      .filter-color {
        width: 16px;
        height: 16px;
        margin-right: 8px;
        border-radius: 50%;
      }
      .filter-icon {
        margin-right: 8px;
        width: 20px;
        text-align: center;
      }
      .filter-label {
        flex-grow: 1;
      }
      .filter-checkbox {
        margin-left: 10px;
      }
      .legend-item {
        display: flex;
        align-items: center;
        margin-bottom: 4px;
      }
      
      .nearby-section {
        margin-top: 10px;
      }
      .nearby-title {
        font-size: 20px;
        font-weight: bold;
        margin-bottom: 15px;
      }
      .place-card {
        background-color: #f9f9f9;
        border-radius: 8px;
        padding: 15px;
        margin-bottom: 10px;
        box-shadow: 0 1px 3px rgba(0,0,0,0.1);
      }
      .place-name {
        font-weight: bold;
        margin-bottom: 5px;
      }
      .place-rating {
        color: #ff9800;
        margin-bottom: 5px;
      }
      .place-price {
        color: #4CAF50;
        margin-bottom: 5px;
        font-weight: bold;
      }
      .place-address {
        font-size: 14px;
        color: #666;
      }
      .category-heading {
        font-size: 18px;
        font-weight: bold;
        margin: 15px 0 10px 0;
        color: #333;
      }
      .nav-tabs {
        margin-bottom: 20px;
      }
      .tab-content {
        padding: 15px;
        background-color: #fff;
        border: 1px solid #ddd;
        border-top: none;
        border-radius: 0 0 5px 5px;
      }
    "

side_panel_ui <- function() {
  uiOutput("sidePanelUI")
}

filter_legend_panel <- function() {
  absolutePanel(
    id = "filter-legend",
    # Add a fieldset with legend like in your example
    tags$fieldset(
      tags$legend(class = "mt-4", "Filter & Legend"),
      
      # MRT Station filter
      div(class = "form-check filter-item",
          tags$input(class = "form-check-input", type = "checkbox", id = "mrt_filter", checked = FALSE),
          tags$label(class = "form-check-label", `for` = "mrt_filter",
                     div(style = "display: flex; align-items: center;",
                         div(class = "filter-color", style = "background-color: white; border: 3px solid black; padding: 1px;"),
                         tags$i(class = "filter-icon fa fa-train", style = "margin: 0 5px;"),
                         span(class = "filter-label", "MRT Station")
                     )
          )
      ),
      
      # Museum filter
      div(class = "form-check filter-item",
          tags$input(class = "form-check-input", type = "checkbox", id = "museum_filter", checked = TRUE),
          tags$label(class = "form-check-label", `for` = "museum_filter",
                     div(style = "display: flex; align-items: center;",
                         div(class = "filter-color", style = "background-color: lightblue;"),
                         tags$i(class = "filter-icon fa fa-building", style = "margin: 0 5px;"),
                         span(class = "filter-label", "Museum")
                     )
          )
      ),
      
      # Heritage filter
      div(class = "form-check filter-item",
          tags$input(class = "form-check-input", type = "checkbox", id = "heritage_filter", checked = TRUE),
          tags$label(class = "form-check-label", `for` = "heritage_filter",
                     div(style = "display: flex; align-items: center;",
                         div(class = "filter-color", style = "background-color: beige;"),
                         tags$i(class = "filter-icon fa fa-university", style = "margin: 0 5px;"),
                         span(class = "filter-label", "Heritage")
                     )
          )
      ),
      
      # Shopping filter
      div(class = "form-check filter-item",
          tags$input(class = "form-check-input", type = "checkbox", id = "shopping_filter", checked = TRUE),
          tags$label(class = "form-check-label", `for` = "shopping_filter",
                     div(style = "display: flex; align-items: center;",
                         div(class = "filter-color", style = "background-color: pink;"),
                         tags$i(class = "filter-icon fa fa-shopping-cart", style = "margin: 0 5px;"),
                         span(class = "filter-label", "Shopping")
                     )
          )
      ),
      
      # Nature filter
      div(class = "form-check filter-item",
          tags$input(class = "form-check-input", type = "checkbox", id = "nature_filter", checked = TRUE),
          tags$label(class = "form-check-label", `for` = "nature_filter",
                     div(style = "display: flex; align-items: center;",
                         div(class = "filter-color", style = "background-color: lightgreen;"),
                         tags$i(class = "filter-icon fa fa-tree", style = "margin: 0 5px;"),
                         span(class = "filter-label", "Nature")
                     )
          )
      ),
      
      # Entertainment filter
      div(class = "form-check filter-item",
          tags$input(class = "form-check-input", type = "checkbox", id = "entertainment_filter", checked = TRUE),
          tags$label(class = "form-check-label", `for` = "entertainment_filter",
                     div(style = "display: flex; align-items: center;",
                         div(class = "filter-color", style = "background-color: orange;"),
                         tags$i(class = "filter-icon fa fa-ticket", style = "margin: 0 5px;"),
                         span(class = "filter-label", "Entertainment")
                     )
          )
      ),
      
      # Landmark filter
      div(class = "form-check filter-item",
          tags$input(class = "form-check-input", type = "checkbox", id = "landmark_filter", checked = TRUE),
          tags$label(class = "form-check-label", `for` = "landmark_filter",
                     div(style = "display: flex; align-items: center;",
                         div(class = "filter-color", style = "background-color: red;"),
                         tags$i(class = "filter-icon fa fa-map-marker", style = "margin: 0 5px;"),
                         span(class = "filter-label", "Landmark")
                     )
          )
      )
    )
  )
}

bw_toggle_panel <- function() {
  absolutePanel(
    id = "bw-toggle-panel",
    style = "position: fixed; top: 60px; left: 10px; background-color: white; padding: 10px; border-radius: 5px; box-shadow: 0 2px 10px rgba(0,0,0,0.2); z-index: 1001;",
    div(
      style = "display: flex; align-items: center;",
      span("Map Style:", style = "margin-right: 8px; font-weight: bold;"),
      div(
        style = "display: flex; align-items: center;",
        checkboxInput("bw_map", NULL, value = FALSE, width = "20px"),
        span("Black & White", style = "margin-left: 2px;")
      )
    )
  )
}

CATEGORY_COLORS <- list(
  "Museum" = "lightblue",
  "Heritage" = "beige",
  "Shopping" = "pink",
  "Nature" = "lightgreen",
  "Entertainment" = "orange",
  "Landmark" = "red",
  "Nature Reserve" = "darkgreen",
  "MRT Station" = "white"
)

# Create a module for the map functionality that accesses variables from the global environment
map_module <- function(input, output, session, map_id = "LECIA_MAP") {
  
  # Reactive values accessible to the parent
  rv <- reactiveValues(
    location = NULL,
    panelVisible = FALSE,
    nearbyFood = NULL,
    nearbyAttractions = NULL,
    sortBy = "distance",
    activeTab = "info"
  )
  
  # Function to initialize the map
  init_map <- function(base_map) {
    base_map %>% 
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
  }
  
  # Function to toggle black and white map
  toggle_bw_map <- function(bw_enabled) {
    if(bw_enabled) {
      # Switch to black and white
      leafletProxy(map_id) %>%
        hideGroup("Color") %>%
        showGroup("Black & White") %>%
        addTiles(
          urlTemplate = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
          options = tileOptions(
            className = "grayscale-tiles",
            opacity = 1
          ),
          group = "Black & White"
        )
    } else {
      # Switch to colour
      leafletProxy(map_id) %>%
        showGroup("Color") %>%
        hideGroup("Black & White") %>%
        addTiles(
          urlTemplate = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
          options = tileOptions(
            className = "grayscale-tiles",
            opacity = 0
          ),
          group = "Black & White"
        )
    }
  }
  
  # Function to update markers based on active categories
  update_markers <- function(active_cats) {    
    # Access museums, mrt, attractions from parent environment
    museums <- get("museums", envir = parent.frame(2))
    mrt <- get("mrt", envir = parent.frame(2))
    attractions <- get("attractions", envir = parent.frame(2))
    get_category_icon <- get("get_category_icon", envir = parent.frame(2))
    
    # Clear all marker groups
    proxy <- leafletProxy(map_id) %>% 
      clearGroup("Museums") %>%
      clearGroup("Heritage") %>%
      clearGroup("Shopping") %>%
      clearGroup("Nature") %>%
      clearGroup("Entertainment") %>%
      clearGroup("Landmark") %>%
      clearGroup("MRT Stations")
    
    # 1. Add museums if filtered
    if ("Museum" %in% active_cats) {
      proxy %>% addAwesomeMarkers(
        data = museums,
        popup = ~paste0("<b>", Name, "</b>"),
        group = "Museums",
        icon = get_category_icon("Museum"),
        layerId = ~paste0("museum_", Name),
        label = ~Name
      )
    }
    
    # 2. Add MRT stations if filtered
    if ("MRT Station" %in% active_cats) {
      proxy %>% addAwesomeMarkers(
        data = mrt,
        group = "MRT Stations",
        icon = get_category_icon("MRT Station"),
        popup = ~paste0("<b>", StationName, "</b><br>MRT Station"),
        label = ~StationName,
        layerId = ~paste0("mrt_", StationName)
      )
    }
    
    # 3. Add other attractions by category
    for (category in setdiff(active_cats, c("Museum", "MRT Station"))) {
      category_data <- attractions %>% filter(Category == category)
      
      if (nrow(category_data) > 0) {
        proxy %>% addAwesomeMarkers(
          data = category_data,
          popup = ~paste0("<b>", Name, "</b>"),
          group = category,
          icon = get_category_icon(category),
          layerId = ~paste0("attraction_", Name),
          label = ~Name
        )
      }
    }
  }
  
  # Function to handle marker clicks
  handle_marker_click <- function(click) {
    if (is.null(click)) return()
    
    # Access objects from parent environment
    museums <- get("museums", envir = parent.frame(2))
    mrt <- get("mrt", envir = parent.frame(2))
    attractions <- get("attractions", envir = parent.frame(2))
    get_nearby_places <- get("get_nearby_places", envir = parent.frame(2))
    GOOGLE_API_KEY <- get("GOOGLE_API_KEY", envir = parent.frame(2))
    
    # Identify clicked location and fetch data
    if (startsWith(click$id, "museum_")) {
      loc_name <- sub("museum_", "", click$id)
      rv$location <- museums %>% filter(Name == loc_name) %>% slice(1)
      rv$panelVisible <- TRUE
      rv$activeTab <- "info"
      
      # Get coordinates for API call
      point <- st_coordinates(rv$location$geometry)[1, ]
      
      # Fetch nearby places
      rv$nearbyFood <- get_nearby_places(point[2], point[1], GOOGLE_API_KEY, "restaurant")
      rv$nearbyAttractions <- get_nearby_places(point[2], point[1], GOOGLE_API_KEY, "tourist_attraction")
      
    } else if (startsWith(click$id, "attraction_")) {
      loc_name <- sub("attraction_", "", click$id)
      rv$location <- attractions %>% filter(Name == loc_name) %>% slice(1)
      rv$panelVisible <- TRUE
      rv$activeTab <- "info"
      
      # Get coordinates for API call
      point <- st_coordinates(rv$location$geometry)[1, ]
      
      # Fetch nearby places
      rv$nearbyFood <- get_nearby_places(point[2], point[1], GOOGLE_API_KEY, "restaurant")
      rv$nearbyAttractions <- get_nearby_places(point[2], point[1], GOOGLE_API_KEY, "tourist_attraction")
      
    } else if (startsWith(click$id, "mrt_")) {
      loc_name <- sub("mrt_", "", click$id)
      rv$location <- mrt %>% filter(StationName == loc_name) %>% slice(1)
      rv$panelVisible <- TRUE
      rv$activeTab <- "info"
      
      # Get coordinates for API call
      point <- st_coordinates(rv$location$geometry)[1, ]
      
      # Fetch nearby places
      rv$nearbyFood <- get_nearby_places(point[2], point[1], GOOGLE_API_KEY, "restaurant")    
      rv$nearbyAttractions <- get_nearby_places(point[2], point[1], GOOGLE_API_KEY, "tourist_attraction")
    }
  }
  
  # Function to create side panel UI
  create_side_panel_ui <- function() {
    req(rv$location)
    
    # Access functions from parent environment
    format_price_level <- get("format_price_level", envir = parent.frame(2))
    sort_places <- get("sort_places", envir = parent.frame(2))
    
    panelClass <- if(rv$panelVisible) "sidePanel" else "sidePanel hidden"
    
    div(id = "sidePanel", class = panelClass,
        tags$button(
          id = "closePanel", 
          class = "close-btn",
          HTML("&times;"),
          onclick = "Shiny.setInputValue('closePanel', Math.random());"
        ),
        
        h3(class = "location-title", rv$location$Name),
        
        # Tabbed interface
        tabsetPanel(
          id = "tabSwitch", 
          selected = rv$activeTab,
          
          # Information Tab
          tabPanel(
            "Information",
            value = "info",
            div(
              style = "padding-top: 15px;",
              if (!is.na(rv$location$PhotoURL) && rv$location$PhotoURL != "") {
                tags$img(src = rv$location$PhotoURL)
              } else {
                p("No photo available")
              },
              
              p(class = "location-description", rv$location$PlaceDescr),
              p(class = "location-address", paste("Address:", rv$location$Address)),
              
              if (!is.na(rv$location$Website) && rv$location$Website != "") {
                a(class = "website-link", "For more information, click here.", 
                  href = rv$location$Website, target = "_blank")
              } else {
                p("No website available")
              }
            )
          ),
          
          # Nearby Places Tab
          tabPanel(
            "Nearby Places",
            value = "nearby",
            div(
              style = "padding-top: 15px;",
              
              # Add sorting controls at the top
              div(class = "sort-controls", style = "margin-bottom: 15px;",
                  radioButtons(session$ns("sortBy"), "Sort top 5 places by:", 
                               choices = list("Distance" = "distance", "Rating" = "rating"), 
                               selected = rv$sortBy,
                               inline = TRUE)
              ),
              
              # Nearby Food Section
              div(class = "nearby-section",
                  h4(class = "nearby-title", "Food Near Me"),
                  if (is.null(sort_places(rv$nearbyFood, rv$sortBy)) || nrow(sort_places(rv$nearbyFood, rv$sortBy)) == 0) {
                    p("No food places found nearby.")
                  } else {
                    nearby_food <- sort_places(rv$nearbyFood, rv$sortBy)
                    tagList(
                      lapply(1:min(5, nrow(nearby_food)), function(i) {
                        place <- nearby_food[i, ]
                        div(class = "place-card",
                            p(class = "place-name", place$name),
                            if (!is.na(place$rating)) {
                              p(class = "place-rating", paste("Rating:", place$rating, "⭐"))
                            },
                            if (!is.na(place$price_level)) {
                              p(class = "place-price", format_price_level(place$price_level))
                            },
                            p(class = "place-address", paste(
                              place$vicinity,
                              ifelse(!is.na(place$distance),
                                     paste0(" (", 
                                            if (place$distance %% 1 == 0) {
                                              paste0(place$distance, " meters away")
                                            } else {
                                              paste0(place$distance, " km away")
                                            },
                                            ")"),
                                     "")
                            )),
                            if (!is.na(place$url)) {
                              a(href = place$url, target = "_blank", "View on Google Maps", class = "place-link")
                            }
                        )
                      })
                    )
                  }
              ),
              
              # Nearby Attractions Section
              div(class = "nearby-section",
                  h4(class = "nearby-title", "Places Near Me"),
                  if (is.null(rv$nearbyAttractions) || nrow(rv$nearbyAttractions) == 0) {
                    p("No other attractions found nearby.")
                  } else {
                    # Apply sorting to attractions - FIXED HERE
                    nearby_attractions <- sort_places(rv$nearbyAttractions, rv$sortBy)
                    tagList(
                      lapply(1:min(5, nrow(nearby_attractions)), function(i) {
                        place <- nearby_attractions[i, ]
                        div(class = "place-card",
                            p(class = "place-name", place$name),
                            if (!is.na(place$rating)) {
                              p(class = "place-rating", paste("Rating:", place$rating, "⭐"))
                            },
                            if (!is.na(place$price_level)) {
                              p(class = "place-price", format_price_level(place$price_level))
                            },
                            p(class = "place-address", paste(
                              place$vicinity,
                              ifelse(!is.na(place$distance),
                                     paste0(" (", 
                                            if (place$distance %% 1 == 0) {
                                              paste0(place$distance, " meters away")
                                            } else {
                                              paste0(place$distance, " km away")
                                            },
                                            ")"),
                                     "")
                            )),
                            if (!is.na(place$url)) {
                              a(href = place$url, target = "_blank", "View on Google Maps", class = "place-link")
                            }
                        )
                      })
                    )
                  }
              )
            )
          )
        )
    )
  }
  
  # Return the module's functions and reactive values
  return(list(
    rv = rv,
    init_map = init_map,
    toggle_bw_map = toggle_bw_map,
    update_markers = update_markers,
    handle_marker_click = handle_marker_click,
    create_side_panel_ui = create_side_panel_ui
  ))
}