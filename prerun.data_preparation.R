# File Description =====
#### This file contains code that was used to prepare dataset used in the app. The app loads the prepared datasets directly from csv files generated. This R script does not need to be ran again.


## Extracting 2024 Rainfall Data from API and saving to csv file =====
hours <- sprintf("%02d", 0:23)
times <- paste0(hours, ":00:00")

start_date <- as.Date("2024-01-01")
end_date <- as.Date("2024-12-31")
date_seq <- seq(start_date, end_date, by="days")
all_datetimes <- as.vector(outer(date_seq, times, paste, sep="T"))

url <- ("https://api-open.data.gov.sg/v2/real-time/api/rainfall?date=")
all_url <- paste0(url, all_datetimes)

# print(all_datetimes) # to check that the formatting is correct

# print(all_url) # to check that the formatting is correct 

# loop through all the timestamps (in url form), extract readings from api, bind to data frame all_readings
for (url in all_url) {
  data <- fromJSON(url)
  times <- data$data$readings$timestamp
  readings <- data$data$readings$data
  readings <- Map(function(df, str) {
    df$timestamp <- str
    return(df)
  }, readings, times)
  if(!exists("all_readings")) {
    all_readings <- bind_rows(readings)
  } else {
    all_readings <- bind_rows(all_readings, readings)
  }
}

write.csv(all_readings, "all_readings.csv", row.names = FALSE)





