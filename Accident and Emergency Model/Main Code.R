library(shiny)
library(shinyWidgets)
library(DT)
library(data.table)
library(ggplot2)
library(shinydashboard)
library(readr)
library(dplyr)
library("readxl")
library("RColorBrewer")
library(rsconnect)
library(base)
library(datasets)
library(graphics)
library(grDevices)
library(methods)
library(readr)
library(readxl)
library(RColorBrewer)
library(stats)
library(utils)
library(sf)
library(writexl)
library(base64enc)
library(phsopendata)
library(plotly)
library(crosstalk)
library(lubridate)
library(kableExtra)
library(tidyverse)

#### Load data from PHS Open Data
Monthly_AE_Demographics <- get_resource(res_id = "6abbf8e4-e4e0-4a56-a7b9-f7c7b4171ff3")
AE_Sites <- get_resource(res_id = "1a4e3f48-3d9b-4769-80e9-3ef6d27852fe")
Healthboard_Lookup <- get_resource(res_id = "652ff726-e676-4a20-abda-435b98dd7bdc")


##### Cleaning up lookup files

Healthboard_Lookup <- Healthboard_Lookup %>% 
  filter(is.na(HBDateArchived)) %>% 
  select(-Country, -HBDateEnacted, -HBDateArchived)

#### Only interested in OPEN A&E Sites

AE_Sites <- AE_Sites %>% 
  filter(Status == "Open") %>% 
  select(HB, TreatmentLocationName, TreatmentLocationCode, CurrentDepartmentType) %>% 
  left_join(Healthboard_Lookup, by = "HB")


#### Understanding Demographic Data based on ratios

Monthly_AE_Demographics <- Monthly_AE_Demographics %>% 
  select(-SexQF, -AgeQF, -DeprivationQF)

Monthly_AE_Demographics_Age <- Monthly_AE_Demographics %>% 
  group_by(Month, HBT, DepartmentType, Age) %>% 
  summarise(
    NumberOfAttendances = sum(NumberOfAttendances, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  group_by(Month, HBT, DepartmentType) %>% 
  mutate(
    Total_Monthly_Attendances = sum(NumberOfAttendances, na.rm = TRUE),
    Percentage = NumberOfAttendances / Total_Monthly_Attendances * 100
  ) %>% 
  ungroup() %>% 
  mutate(Type = "Age")

Historical_Data <- Monthly_AE_Demographics_Age %>% 
  mutate(
    Month_Date = as.Date(
      paste0(Month, "01"),
      format = "%Y%m%d"
    )
  )

# Identify latest month
Latest_Date <- max(Historical_Data$Month_Date, na.rm = TRUE)

# Initialise dataset for iterative forecasting
Rolling_Data <- Historical_Data

# Store forecasts
Forecast_List <- list()

# Forecast next 6 months
for (i in 1:6) {
  
  Forecast_Date <- Latest_Date %m+% months(i)
  
  # Previous 6 months
  Previous_6_Months <- Rolling_Data %>% 
    filter(
      Month_Date < Forecast_Date,
      Month_Date >= Forecast_Date %m-% months(6)
    )
  
  # Calculate rolling median
  Monthly_Forecast <- Previous_6_Months %>% 
    group_by(HBT, DepartmentType, Age) %>% 
    summarise(
      Median_Percentage = median(Percentage, na.rm = TRUE),
      .groups = "drop"
    ) %>% 
    group_by(HBT, DepartmentType) %>% 
    mutate(
      Percentage = Median_Percentage / sum(Median_Percentage, na.rm = TRUE) * 100,
      Month = as.integer(format(Forecast_Date, "%Y%m")),
      Month_Date = Forecast_Date,
      Type = "Age"
    ) %>% 
    ungroup()
  
  # Store forecast
  Forecast_List[[i]] <- Monthly_Forecast
  
  # Add forecast to rolling historical data
  Rolling_Data <- bind_rows(
    Rolling_Data,
    Monthly_Forecast %>% 
      select(Month, Month_Date, HBT, DepartmentType, Age, Percentage, Type)
  )
}

# Combine forecasts
Monthly_AE_Demographics_Age_Forecast <- bind_rows(Forecast_List)


Age_AE_Final <- bind_rows(Monthly_AE_Demographics_Age, Monthly_AE_Demographics_Age_Forecast)

rm(
  Historical_Data,
  Latest_Date,
  Rolling_Data,
  Forecast_List,
  Forecast_Date,
  Previous_6_Months,
  Monthly_Forecast,
  Monthly_AE_Demographics_Age_Forecast,
  Future_Months,
  Age_Medians
)



Monthly_AE_Demographics_Sex <- Monthly_AE_Demographics %>% 
  group_by(Month, HBT, DepartmentType, Sex) %>% 
  summarise(
    NumberOfAttendances = sum(NumberOfAttendances, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  group_by(Month, HBT, DepartmentType) %>% 
  mutate(
    Total_Monthly_Attendances = sum(NumberOfAttendances, na.rm = TRUE),
    Percentage = NumberOfAttendances / Total_Monthly_Attendances * 100
  ) %>% 
  ungroup() %>% 
  mutate(Type = "Deprivation")


Historical_Data <- Monthly_AE_Demographics_Sex %>% 
  mutate(
    Month_Date = as.Date(
      paste0(Month, "01"),
      format = "%Y%m%d"
    )
  )

# Identify latest month
Latest_Date <- max(Historical_Data$Month_Date, na.rm = TRUE)

# Initialise dataset for iterative forecasting
Rolling_Data <- Historical_Data

# Store forecasts
Forecast_List <- list()

# Forecast next 6 months
for (i in 1:6) {
  
  Forecast_Date <- Latest_Date %m+% months(i)
  
  # Previous 6 months
  Previous_6_Months <- Rolling_Data %>% 
    filter(
      Month_Date < Forecast_Date,
      Month_Date >= Forecast_Date %m-% months(6)
    )
  
  # Calculate rolling median
  Monthly_Forecast <- Previous_6_Months %>% 
    group_by(HBT, DepartmentType, Sex) %>% 
    summarise(
      Median_Percentage = median(Percentage, na.rm = TRUE),
      .groups = "drop"
    ) %>% 
    group_by(HBT, DepartmentType) %>% 
    mutate(
      Percentage = Median_Percentage / sum(Median_Percentage, na.rm = TRUE) * 100,
      Month = as.integer(format(Forecast_Date, "%Y%m")),
      Month_Date = Forecast_Date,
      Type = "Sex"
    ) %>% 
    ungroup()
  
  # Store forecast
  Forecast_List[[i]] <- Monthly_Forecast
  
  # Add forecast to rolling historical data
  Rolling_Data <- bind_rows(
    Rolling_Data,
    Monthly_Forecast %>% 
      select(Month, Month_Date, HBT, DepartmentType, Sex, Percentage, Type)
  )
}

# Combine forecasts
Monthly_AE_Demographics_Sex_Forecast <- bind_rows(Forecast_List)


Sex_AE_Final <- bind_rows(Monthly_AE_Demographics_Sex, Monthly_AE_Demographics_Sex_Forecast)


rm(
  Historical_Data,
  Latest_Date,
  Rolling_Data,
  Forecast_List,
  Forecast_Date,
  Previous_6_Months,
  Monthly_Forecast,
  Monthly_AE_Demographics_Age_Forecast,
  Future_Months,
  Age_Medians
)

Monthly_AE_Demographics_Deprivation <- Monthly_AE_Demographics %>% 
  group_by(Month, HBT, DepartmentType, Deprivation) %>% 
  summarise(
    NumberOfAttendances = sum(NumberOfAttendances, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  group_by(Month, HBT, DepartmentType) %>% 
  mutate(
    Total_Monthly_Attendances = sum(NumberOfAttendances, na.rm = TRUE),
    Percentage = NumberOfAttendances / Total_Monthly_Attendances * 100
  ) %>% 
  ungroup() %>% 
  mutate(Type = "Deprivation")



Historical_Data <- Monthly_AE_Demographics_Deprivation %>% 
  mutate(
    Month_Date = as.Date(
      paste0(Month, "01"),
      format = "%Y%m%d"
    )
  )

# Identify latest month
Latest_Date <- max(Historical_Data$Month_Date, na.rm = TRUE)

# Initialise dataset for iterative forecasting
Rolling_Data <- Historical_Data

# Store forecasts
Forecast_List <- list()

# Forecast next 6 months
for (i in 1:6) {
  
  Forecast_Date <- Latest_Date %m+% months(i)
  
  # Previous 6 months
  Previous_6_Months <- Rolling_Data %>% 
    filter(
      Month_Date < Forecast_Date,
      Month_Date >= Forecast_Date %m-% months(6)
    )
  
  # Calculate rolling median
  Monthly_Forecast <- Previous_6_Months %>% 
    group_by(HBT, DepartmentType, Deprivation) %>% 
    summarise(
      Median_Percentage = median(Percentage, na.rm = TRUE),
      .groups = "drop"
    ) %>% 
    group_by(HBT, DepartmentType) %>% 
    mutate(
      Percentage = Median_Percentage / sum(Median_Percentage, na.rm = TRUE) * 100,
      Month = as.integer(format(Forecast_Date, "%Y%m")),
      Month_Date = Forecast_Date,
      Type = "Deprivation"
    ) %>% 
    ungroup()
  
  # Store forecast
  Forecast_List[[i]] <- Monthly_Forecast
  
  # Add forecast to rolling historical data
  Rolling_Data <- bind_rows(
    Rolling_Data,
    Monthly_Forecast %>% 
      select(Month, Month_Date, HBT, DepartmentType, Deprivation, Percentage, Type)
  )
}



# Combine forecasts
Monthly_AE_Demographics_Deprivation_Forecast <- bind_rows(Forecast_List)


Deprivation_AE_Final <- bind_rows(Monthly_AE_Demographics_Deprivation, Monthly_AE_Demographics_Deprivation_Forecast)




rm(
  Historical_Data,
  Latest_Date,
  Rolling_Data,
  Forecast_List,
  Forecast_Date,
  Previous_6_Months,
  Monthly_Forecast,
  Monthly_AE_Demographics_Sex_Forecast,
  Monthly_AE_Demographics_Deprivation_Forecast,
  Future_Months,
  Age_Medians,
  Monthly_AE_Demographics_Age,
  Monthly_AE_Demographics_Deprivation,
  Monthly_AE_Demographics_Sex
)




































































Monthly_AE_Referral <- get_resource(res_id = "235407ca-1676-472e-9e4d-6e7230934a95")
Monthly_AE_Discharge <- get_resource(res_id = "c4622324-f59c-4011-a67b-83b59c59ca94")
Monthly_AE_When <- get_resource(res_id = "022c3b27-6a58-48dc-8038-8f1f93bb0e78")
WeeklyAE <- get_resource(res_id = "a5f7ca94-c810-41b5-a7c9-25c18d43e5a4") 