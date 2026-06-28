# =============================================
# DATA LOADING
# =============================================
MAP_DATA_PATHS <- list(
  museums = "MuseumsGEOJSON.geojson",
  attractions = "TouristAttractions.geojson",
  mrt = "LTAMRTStationExitGEOJSON.geojson"
)

# =============================================
# DATA PRE-PROCESSING FOR LOCATIONS
# =============================================
process_place_data <- function(df, type = c("museums", "attractions")) {
  type <- match.arg(type)
  
  if (type == "museums") {
    df <- df %>%
      mutate(
        Category = "Museum", 
        Type = "museum",
        Name = str_extract(Description, "(?<=<th>NAME</th> <td>).*?(?=</td>)") %>% replace_na(""),
        PlaceDescr = str_extract(Description, "(?<=<th>DESCRIPTION</th> <td>).*?(?=</td>)") %>% 
          replace_na("") %>%
          str_replace_all("â€™", "'"),
        Website = str_extract(Description, "(?<=<th>HYPERLINK</th> <td>).*?(?=</td>)") %>% replace_na(""),
        PhotoURL = str_extract(Description, "(?<=<th>PHOTOURL</th> <td>).*?(?=</td>)") %>% replace_na(""),
        Address = sapply(Description, function(desc) {
          extract_val <- function(pattern) {
            val <- regmatches(desc, regexpr(paste0(pattern, "([^<]+)"), desc, perl = TRUE))
            ifelse(length(val) > 0, sub(paste0(pattern, "([^<]+)"), "\\1", val), "")
          }
          
          components <- c(
            extract_val("<th>ADDRESSBLOCKHOUSENUMBER</th> <td>"),
            extract_val("<th>ADDRESSBUILDINGNAME</th> <td>"),
            paste0(extract_val("<th>ADDRESSSTREETNAME</th> <td>"), ","),
            "Singapore",
            extract_val("<th>ADDRESSPOSTALCODE</th> <td>")
          )
          
          components <- components[components != ""]
          address <- paste(components, collapse = " ")
          
          gsub("\\s+,", ",", address) %>% 
            gsub("\\s{2,}", " ", .)
        })
      )
  } else {
    df <- df %>%
      mutate(
        Name = str_extract(Description, "(?<=<th>PAGETITLE</th> <td>).*?(?=</td>)") %>% replace_na(""),
        PhotoURL = str_extract(Description, "(?<=<th>IMAGE_PATH</th> <td>).*?(?=</td>)") %>% replace_na(""),
        Website = str_extract(Description, "(?<=<th>EXTERNAL_LINK</th> <td>).*?(?=</td>)") %>% replace_na(""),
        Address = sapply(Description, function(desc) {
          extract_val <- function(pattern) {
            val <- regmatches(desc, regexpr(paste0(pattern, "([^<]+)"), desc, perl = TRUE))
            ifelse(length(val) > 0, sub(paste0(pattern, "([^<]+)"), "\\1", val), "")
          }
          
          components <- c(
            extract_val("<th>ADDRESS</th> <td>"),
            paste0("Singapore ", extract_val("<th>POSTALCODE</th> <td>"))
          )
          
          components <- components[components != ""]
          address <- paste(components, collapse = " ")
          
          gsub("\\s+,", ",", address) %>% 
            gsub("\\s{2,}", " ", .)
        }),
        
        PlaceDescr = sapply(Description, function(desc) {
          meta_desc <- ifelse(
            grepl("<th>META_DESCRIPTION</th> <td>([^<]+)</td>", desc),
            gsub(".*<th>META_DESCRIPTION</th> <td>([^<]+)</td>.*", "\\1", desc),
            ""
          )
          
          if (grepl("^\\s*$", meta_desc) && 
              grepl("<th>OVERVIEW</th> <td>([^<]+)</td>", desc)) {
            meta_desc <- gsub(".*<th>OVERVIEW</th> <td>([^<]+)</td>.*", "\\1", desc)
          }
          
          trimws(meta_desc) %>% 
            gsub("\\s{2,}", " ", .) %>%
            str_replace_all("â€™", "'")
        })
      )
  }
  
  return(df)
}

process_mrt_data <- function(df) {
  df <- df %>%
    mutate(
      StationName = str_extract(Description, "(?<=<th>STATION_NA</th> <td>).*?(?=</td>)") %>% replace_na(""),
    ) %>%
    group_by(StationName) %>%
    slice(1) %>%  # Keep only the first exit per station
    ungroup() %>%
    filter(StationName != "", str_detect(StationName, "MRT")) %>%
    mutate(
      Type = "mrt",
      Category = "MRT Station",
      Name = StationName  # Add Name for consistency with other datasets
    )
  
  return(df)
}

classify_attractions <- function(df) {
  df %>%
    mutate(
      IsShopping = case_when(
        grepl("shopping|mall|market|boutique|retail|store|marina bay|capitol|shop|orchard", 
              paste(Name, PlaceDescr), ignore.case = TRUE) ~ 1,
        TRUE ~ 0
      ),
      
      IsNature = case_when(
        grepl("natural|eco|park|garden|nature|botanic|forest|reserve|wildlife|marina barrage|waves|hilltop", 
              paste(Name, PlaceDescr), ignore.case = TRUE) & 
          !Name %in% c("Merlion Park", "Pinnacle@Duxton") ~ 1,
        TRUE ~ 0
      ),
      IsHeritage = case_when(
        grepl("heritage|culture|museum|gallery|monument|memorial|historical|history|temple|
            shophouse|temple|masjid|synagogue|church|lau pa sat|gillman barracks|arts|tribute|mosques|tiong bahru|kampong glam|historic", 
              paste(Name, PlaceDescr), ignore.case = TRUE) ~ 1,
        TRUE ~ 0
      ),
      
      IsEntertainment = case_when(
        grepl("theme park|zoo|aquarium|attraction|ride|show|entertainment|family|kids|children", 
              paste(Name, PlaceDescr), ignore.case = TRUE) ~ 1,
        TRUE ~ 0
      ),
      
      IsLandmark = case_when(
        grepl("architectural|icon|tower|bridge|statue|landmark|iconic|merlion|gardens by the bay", 
              paste(Name, PlaceDescr), ignore.case = TRUE) ~ 1,
        TRUE ~ 0
      ),
      
      Category = case_when(
        IsHeritage == 1 ~ "Heritage",
        IsLandmark == 1 ~ "Landmark",
        IsNature == 1 ~ "Nature",
        IsEntertainment == 1 ~ "Entertainment",
        IsShopping == 1 ~ "Shopping",
        TRUE ~ "Landmark"
      )
    ) %>%
    filter(!grepl("museum", Website, ignore.case = TRUE),
           !grepl("museum", PlaceDescr, ignore.case = TRUE))
}
