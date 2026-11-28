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
WeeklyAE <- get_resource(res_id = "a5f7ca94-c810-41b5-a7c9-25c18d43e5a4") 
Monthly_AE_Demographics <- get_resource(res_id = "6abbf8e4-e4e0-4a56-a7b9-f7c7b4171ff3")
Monthly_AE_Referral <- get_resource(res_id = "235407ca-1676-472e-9e4d-6e7230934a95")
Monthly_AE_Discharge <- get_resource(res_id = "c4622324-f59c-4011-a67b-83b59c59ca94")
Monthly_AE_When <- get_resource(res_id = "022c3b27-6a58-48dc-8038-8f1f93bb0e78")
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

Demographic_Percentages_HB <- bind_rows(Monthly_AE_Demographics_Age, Monthly_AE_Demographics_Sex, Monthly_AE_Demographics_Deprivation)

rm(Monthly_AE_Demographics_Age, Monthly_AE_Demographics_Sex, Monthly_AE_Demographics_Deprivation)