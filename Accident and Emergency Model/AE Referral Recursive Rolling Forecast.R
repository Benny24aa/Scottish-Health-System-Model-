Monthly_AE_Referral <- get_resource(res_id = "235407ca-1676-472e-9e4d-6e7230934a95")

Monthly_AE_Referral <- Monthly_AE_Referral %>% 
  select(-AgeQF, -ReferralQF)

Monthly_AE_Referral_Age_Source<- Monthly_AE_Referral %>% 
  group_by(Month, TreatmentLocation, HBT, DepartmentType, Referral) %>% 
  summarise(
    NumberOfAttendances = sum(NumberOfAttendances, na.rm = TRUE),
    .groups = "drop"
  ) %>% 
  group_by(Month, TreatmentLocation, HBT, DepartmentType) %>% 
  mutate(
    Total_Monthly_Attendances = sum(NumberOfAttendances, na.rm = TRUE),
    Percentage = NumberOfAttendances / Total_Monthly_Attendances * 100
  ) %>% 
  ungroup() %>% 
  mutate(Type = "Referral")

Historical_Data <- Monthly_AE_Referral_Age_Source %>% 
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
    group_by(HBT, TreatmentLocation, DepartmentType, Referral) %>%
    summarise(
      Median_Percentage = median(Percentage, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    group_by(HBT, TreatmentLocation, DepartmentType) %>%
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
      select(Month, Month_Date, TreatmentLocation, HBT, DepartmentType, Referral, Percentage, Type)
  )
}

# Combine forecasts
Monthly_AE_Referral_Forecast <- bind_rows(Forecast_List)


Referral_AE_Final <- bind_rows(Monthly_AE_Referral_Age_Source, Monthly_AE_Referral_Forecast)