############################ DEMOGRAPHIC RECURSIVE ROLLING FORECACST ######################################

# This method is good for single AE Health Boards such as NHS FIFE, where VKH is the single AE using Type 1. The real test is looking at 
# Health Boards where multiple AE's exists to see if the model holds up.
###########################################################################################################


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
  mutate(Type = "Sex")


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

Age_AE_Final <- Age_AE_Final %>% 
  select(Month, HBT, DepartmentType, Category = Age, Percentage, Type) %>% 
  mutate(Category = as.character(Category))

Sex_AE_Final <- Sex_AE_Final %>% 
  select(Month, HBT, DepartmentType, Category = Sex, Percentage, Type) %>% 
  mutate(Category = as.character(Category))

Deprivation_AE_Final <- Deprivation_AE_Final %>% 
  select(Month, HBT, DepartmentType, Category = Deprivation, Percentage, Type) %>% 
  mutate(Category = as.character(Category))

Demographics_Final <- bind_rows(
  Deprivation_AE_Final,
  Age_AE_Final,
  Sex_AE_Final
)

rm(  Deprivation_AE_Final,
     Age_AE_Final,
     Sex_AE_Final,
     Monthly_AE_Demographics)


WeeklyAE <- get_resource(res_id = "a5f7ca94-c810-41b5-a7c9-25c18d43e5a4") 

WeeklyAE <- WeeklyAE %>% 
  select(WeekEndingDate, Country, HBT, TreatmentLocation, AttendanceCategory, NumberOfAttendancesEpisode, DepartmentType) %>% 
  filter(AttendanceCategory == "All") %>% 
  select(-AttendanceCategory) %>% 
  mutate(MonthEnd = substr(as.character(WeekEndingDate), 1, 6))


Demographics_Wide <- Demographics_Final %>% 
  mutate(
    Month = as.character(Month),
    Category = as.character(Category),
    Category = if_else(is.na(Category), "Unknown", Category),
    Category = stringr::str_replace_all(Category, "\\s+", "_")
  ) %>% 
  tidyr::pivot_wider(
    names_from = c(Type, Category),
    values_from = Percentage,
    names_glue = "{Type}_{Category}"
  )

Demographics_Wide <- Demographics_Wide %>% 
  mutate(
    across(
      starts_with(c("Age_", "Sex_", "Deprivation_")),
      ~ .x / 100
    )
  )

WeeklyAE_Final <- WeeklyAE %>% 
  left_join(
    Demographics_Wide,
    by = c(
      "MonthEnd" = "Month",
      "HBT",
      "DepartmentType"
    )
  )

WeeklyAE_Final <- WeeklyAE_Final %>% 
  filter(MonthEnd >= "201801")


WeeklyAE_Final <- WeeklyAE_Final %>% 
  mutate(
    across(
      starts_with(c("Age_", "Sex_", "Deprivation_")),
      ~ NumberOfAttendancesEpisode * .x,
      .names = "{.col}_Attendances"
    )
  )

WeeklyAE_Final <- WeeklyAE_Final %>%
  select(
    WeekEndingDate,
    Country,
    HBT,
    TreatmentLocation,
    NumberOfAttendancesEpisode,
    DepartmentType,
    MonthEnd,
    contains("Attendances")
  )


Demographic <- WeeklyAE_Final

rm(list = setdiff(ls(), "Demographic"))

#A validation exercise was undertaken to compare weekly A&E attendance totals against monthly A&E attendance totals for Fife (HBT S08000029), 
#Type 1 departments, to assess consistency between the two datasets. Monthly totals were compared with the corresponding weekly totals across the available 
#period, with percentage differences calculated for each month. After identifying and accounting for the known missing-data issue, the monthly differences 
#ranged from -11.60% to +22.70%. The weighted overall difference was just -0.406%, demonstrating strong agreement between the weekly and monthly datasets 
#in aggregate.