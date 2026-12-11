
WeeklyAE_Final <- Demographic %>% 
  left_join(Referrals, by = c("WeekEndingDate", "Country", "HBT", "TreatmentLocation", "NumberOfAttendancesEpisode", "DepartmentType", "MonthEnd"))


# Identify all attendance targets
Target_Columns <- c(
  "NumberOfAttendancesEpisode",
  names(WeeklyAE_Final)[
    grepl("_Attendances$", names(WeeklyAE_Final))
  ]
)


XGBoost_Data <- WeeklyAE_Final %>%
  select(
    WeekEndingDate,
    Country,
    HBT,
    TreatmentLocation,
    DepartmentType,
    all_of(Target_Columns)
  ) %>%
  mutate(
    WeekEndingDate = as.Date(
      as.character(WeekEndingDate),
      format = "%Y%m%d"
    )
  ) %>%
  arrange(
    HBT,
    TreatmentLocation,
    DepartmentType,
    WeekEndingDate
  )


XGBoost_Data <- XGBoost_Data %>%
  mutate(
    Week = isoweek(WeekEndingDate),
    Month = month(WeekEndingDate),
    Year = year(WeekEndingDate),
    
    Week_Sin = sin(2 * pi * Week / 52.18),
    Week_Cos = cos(2 * pi * Week / 52.18)
  )


XGBoost_Data <- XGBoost_Data %>%
  group_by(
    HBT,
    TreatmentLocation,
    DepartmentType
  ) %>%
  arrange(WeekEndingDate, .by_group = TRUE) %>%
  mutate(
    
    across(
      all_of(Target_Columns),
      
      list(
        Lag_1 = ~ lag(.x, 1),
        Lag_2 = ~ lag(.x, 2),
        Lag_4 = ~ lag(.x, 4),
        Lag_13 = ~ lag(.x, 13),
        Lag_26 = ~ lag(.x, 26),
        Lag_52 = ~ lag(.x, 52)
      )
    ),
    
    across(
      all_of(Target_Columns),
      
      list(
        Rolling_4 = ~ zoo::rollapplyr(
          lag(.x),
          4,
          mean,
          fill = NA
        ),
        
        Rolling_13 = ~ zoo::rollapplyr(
          lag(.x),
          13,
          mean,
          fill = NA
        ),
        
        Rolling_52 = ~ zoo::rollapplyr(
          lag(.x),
          52,
          mean,
          fill = NA
        )
      )
    )
    
  ) %>%
  ungroup()

XGBoost_Data <- XGBoost_Data %>%
  mutate(
    Month = lubridate::month(WeekEndingDate),
    
    Season = case_when(
      Month %in% c(12, 1, 2) ~ "Winter",
      Month %in% c(3, 4, 5) ~ "Spring",
      Month %in% c(6, 7, 8) ~ "Summer",
      Month %in% c(9, 10, 11) ~ "Autumn"
    ),
    
    Season = factor(
      Season,
      levels = c(
        "Winter",
        "Spring",
        "Summer",
        "Autumn"
      )
    )
  )

XGBoost_Data <- XGBoost_Data %>%
  mutate(
    Month = lubridate::month(WeekEndingDate),
    WeekOfYear = lubridate::isoweek(WeekEndingDate),
    Quarter = lubridate::quarter(WeekEndingDate),
    Year = lubridate::year(WeekEndingDate)
  )


################# WEATHER 

library(httr2)
library(jsonlite)
library(dplyr)
library(tidyr)
library(purrr)
library(lubridate)


Scotland_Locations <- tibble(
  Location = c(
    "Edinburgh",
    "Glasgow",
    "Inverness",
    "Aberdeen",
    "Dumfries"
  ),
  Latitude = c(
    55.9533, 55.8642, 57.4778,
    57.1497, 55.0709
  ),
  Longitude = c(
    -3.1883, -4.2518, -4.2247,
    -2.0943, -3.6051
  )
)


Start_Date <- min(
  XGBoost_Data$WeekEndingDate,
  na.rm = TRUE
) - 6

End_Date <- max(
  XGBoost_Data$WeekEndingDate,
  na.rm = TRUE
)

Response <- request(
  "https://archive-api.open-meteo.com/v1/archive"
) %>%
  req_url_query(
    latitude = paste(
      Scotland_Locations$Latitude,
      collapse = ","
    ),
    longitude = paste(
      Scotland_Locations$Longitude,
      collapse = ","
    ),
    start_date = as.character(Start_Date),
    end_date = as.character(End_Date),
    daily = paste(
      c(
        "temperature_2m_mean",
        "temperature_2m_min",
        "temperature_2m_max",
        "precipitation_sum",
        "snowfall_sum",
        "wind_speed_10m_mean",
        "wind_speed_10m_max",
        "relative_humidity_2m_mean",
        "precipitation_hours"
      ),
      collapse = ","
    ),
    timezone = "Europe/London",
    models = "era5"
  ) %>%
  req_perform()

Weather_Response <- fromJSON(
  resp_body_string(Response),
  simplifyVector = FALSE
)

Weather_Daily <- purrr::map2_dfr(
  Weather_Response,
  Scotland_Locations$Location,
  
  function(x, Location) {
    
    Weather <- x$daily
    
    tibble(
      Date = as.Date(unlist(Weather$time)),
      
      temperature_2m_mean =
        as.numeric(unlist(Weather$temperature_2m_mean)),
      
      temperature_2m_min =
        as.numeric(unlist(Weather$temperature_2m_min)),
      
      temperature_2m_max =
        as.numeric(unlist(Weather$temperature_2m_max)),
      
      precipitation_sum =
        as.numeric(unlist(Weather$precipitation_sum)),
      
      snowfall_sum =
        as.numeric(unlist(Weather$snowfall_sum)),
      
      wind_speed_10m_mean =
        as.numeric(unlist(Weather$wind_speed_10m_mean)),
      
      wind_speed_10m_max =
        as.numeric(unlist(Weather$wind_speed_10m_max)),
      
      relative_humidity_2m_mean =
        as.numeric(unlist(Weather$relative_humidity_2m_mean)),
      
      precipitation_hours =
        as.numeric(unlist(Weather$precipitation_hours)),
      
      Location = Location
    )
    
  }
)


Scotland_Weather_Daily <- Weather_Daily %>%
  group_by(Date) %>%
  summarise(
    Avg_Temperature = mean(
      temperature_2m_mean,
      na.rm = TRUE
    ),
    
    Min_Temperature = mean(
      temperature_2m_min,
      na.rm = TRUE
    ),
    
    Max_Temperature = mean(
      temperature_2m_max,
      na.rm = TRUE
    ),
    
    Total_Rainfall = mean(
      precipitation_sum,
      na.rm = TRUE
    ),
    
    Total_Snowfall = mean(
      snowfall_sum,
      na.rm = TRUE
    ),
    
    Avg_Wind_Speed = mean(
      wind_speed_10m_mean,
      na.rm = TRUE
    ),
    
    Max_Wind_Speed = mean(
      wind_speed_10m_max,
      na.rm = TRUE
    ),
    
    Avg_Humidity = mean(
      relative_humidity_2m_mean,
      na.rm = TRUE
    ),
    
    Precipitation_Hours = mean(
      precipitation_hours,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )

Scotland_Weather_Weekly <- Scotland_Weather_Daily %>%
  mutate(
    WeekEndingDate = Date +
      days((7 - wday(Date, week_start = 1)) %% 7)
  ) %>%
  group_by(WeekEndingDate) %>%
  summarise(
    Avg_Temperature = mean(Avg_Temperature),
    Min_Temperature = min(Min_Temperature),
    Max_Temperature = max(Max_Temperature),
    Total_Rainfall = sum(Total_Rainfall),
    Total_Snowfall = sum(Total_Snowfall),
    Avg_Wind_Speed = mean(Avg_Wind_Speed),
    Max_Wind_Speed = max(Max_Wind_Speed),
    Avg_Humidity = mean(Avg_Humidity),
    Precipitation_Hours = mean(Precipitation_Hours),
    Frost_Days = sum(Min_Temperature < 0),
    Hot_Days = sum(Max_Temperature > 25),
    Weather_Days = n(),
    .groups = "drop"
  )

XGBoost_Data <- XGBoost_Data %>%
  left_join(
    Scotland_Weather_Weekly,
    by = "WeekEndingDate"
  )