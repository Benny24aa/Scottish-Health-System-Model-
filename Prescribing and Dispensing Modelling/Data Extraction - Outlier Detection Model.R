# ============================================================
# NHS SCOTLAND PRESCRIPTIONS IN THE COMMUNITY
# Data by Prescriber Location
# Latest 12 months - NHS Lothian
# ============================================================

library(httr2)
library(jsonlite)
library(dplyr)
library(purrr)
library(readr)
library(stringr)
library(lubridate)


API_URL <- paste0(
  "https://www.opendata.nhs.scot/api/3/action/package_show",
  "?id=prescriptions-in-the-community"
)

API_Response <- request(API_URL) %>%
  req_perform() %>%
  resp_body_json(simplifyVector = FALSE)

Resources <- API_Response$result$resources



Prescriber_Resources <- map_dfr(Resources, function(x) {
  
  tibble(
    Resource_Name = x$name,
    Resource_ID = x$id,
    Download_URL = x$url
  )
  
}) %>%
  filter(
    str_detect(
      Resource_Name,
      regex("^Data by Prescriber Location", ignore_case = TRUE)
    ),
    str_detect(Download_URL, "\\.csv")
  ) %>%
  mutate(
    
    # Extract YYYYMM from filename, e.g. pitc202607.csv
    File_Date = str_extract(
      Download_URL,
      "pitc[0-9]{6}"
    ),
    
    File_Date = str_remove(File_Date, "pitc"),
    
    File_Date = ymd(
      paste0(File_Date, "01")
    )
    
  ) %>%
  filter(!is.na(File_Date)) %>%
  arrange(desc(File_Date)) %>%
  slice_head(n = 12)

# Check which files have been selected
print(
  Prescriber_Resources %>%
    select(Resource_Name, File_Date)
)



Prescriber_Data_All <- map2_dfr(
  
  Prescriber_Resources$Download_URL,
  Prescriber_Resources$File_Date,
  
  function(url, month_date) {
    
    message("Downloading: ", month_date)
    
    Data <- read_csv(
      url,
      show_col_types = FALSE,
      progress = TRUE
    )
    
    Data %>%
      mutate(
        Extract_Month = month_date
      )
    
  }
  
)


NHS_Lothian_Prescriber <- Prescriber_Data_All %>%
  filter(
    HBT == "S08000024"
  ) %>%
  arrange(
    Extract_Month,
    GPPractice
  )



library(arrow)

# Export as compressed Parquet
write_parquet(
  Prescriber_Data_All,
  "NHS_Prescriber_Last_12_Months.parquet",
  compression = "zstd"
)
