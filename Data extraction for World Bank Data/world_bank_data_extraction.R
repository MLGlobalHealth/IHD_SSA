library("scales") # to access nice colour palettes
library(ppcor)
library(corrr)
library(sensitivity)
library(ggplot2)
library(viridis)
library(epiR)
library(dplyr)
library(scales)
library(corrr)
library(sensitivity)
library(ggplot2)
library(viridis)
library(dplyr)
library(tidyr)
library(patchwork)
library(countrycode)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(forcats)
library(httr)
library(jsonlite)
library(tidyr)
library(purrr)
library(stringr)
library(ncdf4)     # to read NetCDF
library(terra)     # for raster handling
library(dplyr)     # for data manipulation


#### All data is from the World Bank's Climate Change Knowledge Panel: https://climateknowledgeportal.worldbank.org/download-data


# ============================================================
# DATASET: CRU 0.5-degree | tas (Temperature) | Annual | Mean
# ------------------------------------------------------------
# Area of Focus : Sub-Saharan Africa
# Collection    : CRU 0.5-degree
# Type          : Time Series
# Variable      : tas - Average Mean Surface Air Temperature (°C) ----------------
# Product       : Annual
# Time Interval : 1901-2024
# Percentile    : Mean
# Scenario      : Historical
# Model         : CRU
# Calculation   : ts4.09
# ============================================================
collection <- "cru-x0.5"
variable   <- "tas"      # tas = average mean surface air temperature
product    <- "annual"
scenario   <- "historical"

api_url <- paste0(
  "https://cckpapi.worldbank.org/cckp/v1/",
  collection, "_timeseries_", variable, "_timeseries_", product, "_1901-2024_mean_",
  scenario, "_cru_ts4.09_mean/region_ssf?_format=json"
)
ssa_iso3 <- c(
  "BFA", "CAF", "STP", "COD", "ETH", "NGA", "SOM", "GAB", "MRT", "SWZ", "LSO",
  "AGO", "BEN", "BWA", "BDI", "CPV", "CMR", "TCD", "CIV", "DJI", "GNQ", "GHA", "GIN", "GNB",
  "KEN", "LBR", "MDG", "MWI", "MLI", "MOZ", "MUS", "NAM", "RWA", "SEN", "SLE", "ZAF", "SSD", "COG",
  "GMB", "NER", "UGA", "ZMB", "ZWE", "ERI", "TGO", "COM", "TZA", "SYC", "COD", "ZAR", "SDN")

response <- GET(api_url)
stop_for_status(response)
raw_data <- fromJSON(content(response, as = "text", encoding = "UTF-8"))$data
raw_data <- raw_data[map_lgl(raw_data, ~ length(.x) > 0)]

df_temp <- map_df(names(raw_data), function(code) {
  tibble(
    region_code = code,
    period = names(raw_data[[code]]),
    tas_celsius = as.numeric(unlist(raw_data[[code]]))
  )
}) %>%
  separate(period, into = c("year", "month"), sep = "-", convert = TRUE) %>%
  arrange(region_code, year)

df_temp_ssa_2024 <- df_temp %>%
  mutate(country_iso3 = sub("\\..*", "", region_code)) %>%
  filter(country_iso3 %in% ssa_iso3, year == 2024, !grepl("\\.", region_code))

head(df_temp_ssa_2024)
saveRDS(df_temp_ssa_2024, "df_temp_ssa_2024.rds")



# ============================================================
# DATASET: CRU 0.5-degree | tasmax (Max Surface Air Temperature) | Annual | Mean
# ------------------------------------------------------------
# Area of Focus : Sub-Saharan Africa
# Collection    : CRU 0.5-degree
# Type          : Time Series
# Variable      : tasmax - Average Maximum Surface Air Temperature (°C) ---------
# Product       : Annual
# Time Interval : 1901-2024
# Percentile    : Mean
# Scenario      : Historical
# Model         : CRU
# Calculation   : ts4.09
# ============================================================
collection <- "cru-x0.5"
variable   <- "tasmax"
product    <- "annual"
scenario   <- "historical"

api_url <- paste0(
  "https://cckpapi.worldbank.org/cckp/v1/",
  collection, "_timeseries_", variable, "_timeseries_", product,
  "_1901-2024_mean_", scenario, "_cru_ts4.09_mean/region_ssf?_format=json"
)

response <- GET(api_url)
stop_for_status(response)

raw_data <- fromJSON(content(response, as = "text", encoding = "UTF-8"))$data
raw_data <- raw_data[map_lgl(raw_data, ~ length(.x) > 0)]

df_tasmax <- map_df(names(raw_data), function(code) {
  tibble(
    region_code = code,
    period = names(raw_data[[code]]),
    tasmax_celsius = as.numeric(unlist(raw_data[[code]]))
  )
}) %>%
  separate(period, into = c("year", "month"), sep = "-", convert = TRUE) %>%
  arrange(region_code, year)

df_tasmax_ssa_2024 <- df_tasmax %>%
  mutate(country_iso3 = sub("\\..*", "", region_code)) %>%
  filter(country_iso3 %in% ssa_iso3, year == 2024, !grepl("\\.", region_code))

head(df_tasmax_ssa_2024)
saveRDS(df_tasmax_ssa_2024, "df_tasmax_ssa_2024.rds")



# ============================================================
# DATASET: CRU 0.5-degree | pr (Precipitation) | Annual | Mean
# ------------------------------------------------------------
# Area of Focus : Sub-Saharan Africa
# Collection    : CRU 0.5-degree
# Type          : Time Series
# Variable      : pr - Precipitation (mm) ----------------
# Product       : Annual
# Time Interval : 1901-2024
# Percentile    : Mean
# Scenario      : Historical
# Model         : CRU
# Calculation   : ts4.09
# ============================================================

collection <- "cru-x0.5"
variable   <- "pr"
product    <- "annual"
scenario   <- "historical"

api_url <- paste0(
  "https://cckpapi.worldbank.org/cckp/v1/",
  collection, "_timeseries_", variable, "_timeseries_", product,
  "_1901-2024_mean_", scenario, "_cru_ts4.09_mean/region_ssf?_format=json"
)

response <- GET(api_url)
stop_for_status(response)

raw_data <- fromJSON(content(response, as = "text", encoding = "UTF-8"))$data
raw_data <- raw_data[map_lgl(raw_data, ~ length(.x) > 0)]
df_pr <- map_df(names(raw_data), function(code) {
  tibble(
    region_code = code,
    period = names(raw_data[[code]]),
    pr_mm = as.numeric(unlist(raw_data[[code]]))
  )
}) %>%
  separate(period, into = c("year", "month"), sep = "-", convert = TRUE) %>%
  arrange(region_code, year)

df_pr_ssa_2024 <- df_pr %>%
  mutate(country_iso3 = sub("\\..*", "", region_code)) %>%
  filter(country_iso3 %in% ssa_iso3, year == 2024, !grepl("\\.", region_code))

head(df_pr_ssa_2024)
saveRDS(df_pr_ssa_2024, "df_pr_ssa_2024.rds")


# ============================================================
# DATASET: ERA5 0.25-degree | hd30 (Number of Hot Days, Tmax>30°C) | Annual | Mean
# ------------------------------------------------------------
# Area of Focus : Sub-Saharan Africa
# Collection    : ERA5 0.25-degree
# Type          : Time Series
# Variable      : hd30 - Number of Hot Days (Tmax > 30°C) --------------
# Product       : Annual
# Time Interval : 1950-2023
# Percentile    : Mean
# Scenario      : Historical
# Model         : ERA5
# Calculation   : x0.25
# ============================================================
collection <- "era5-x0.25"
variable   <- "hd30"
product    <- "annual"
scenario   <- "historical"

api_url <- paste0(
  "https://cckpapi.worldbank.org/cckp/v1/",
  collection, "_timeseries_", variable, "_timeseries_", product,
  "_1950-2023_mean_", scenario, "_era5_x0.25_mean/region_ssf?_format=json"
)

response <- GET(api_url)
stop_for_status(response)

raw_data <- fromJSON(content(response, as = "text", encoding = "UTF-8"))$data
raw_data <- raw_data[map_lgl(raw_data, ~ length(.x) > 0)]

df_hd30 <- map_df(names(raw_data), function(code) {
  tibble(
    region_code = code,
    period = names(raw_data[[code]]),
    hd30_days = as.numeric(unlist(raw_data[[code]]))
  )
}) %>%
  separate(period, into = c("year", "month"), sep = "-", convert = TRUE) %>%
  arrange(region_code, year)

df_hd30_ssa_2023 <- df_hd30 %>%
  mutate(country_iso3 = sub("\\..*", "", region_code)) %>%
  filter(country_iso3 %in% ssa_iso3, year == 2023, !grepl("\\.", region_code))

head(df_hd30_ssa_2023)
saveRDS(df_hd30_ssa_2023, "df_hd30_ssa_2023.rds")



# ============================================================
# DATASET: ERA5 0.25-degree | hi35 (Days with Heat Index >35°C) | Annual | Mean
# ------------------------------------------------------------
# Area of Focus : Sub-Saharan Africa
# Collection    : ERA5 0.25-degree
# Type          : Time Series
# Variable      : hi35 - Number of Days with Heat Index >35°C -------------
# Product       : Annual
# Time Interval : 1950-2023
# Percentile    : Mean
# Scenario      : Historical
# Model         : ERA5
# Calculation   : x0.25
# ============================================================

collection <- "era5-x0.25"
variable   <- "hi35"
product    <- "annual"
scenario   <- "historical"

api_url <- paste0(
  "https://cckpapi.worldbank.org/cckp/v1/",
  collection, "_timeseries_", variable, "_timeseries_", product,
  "_1950-2023_mean_", scenario, "_era5_x0.25_mean/region_ssf?_format=json"
)

response <- GET(api_url)
stop_for_status(response)

raw_data <- fromJSON(content(response, as = "text", encoding = "UTF-8"))$data
raw_data <- raw_data[map_lgl(raw_data, ~ length(.x) > 0)]

df_hi35 <- map_df(names(raw_data), function(code) {
  tibble(
    region_code = code,
    period = names(raw_data[[code]]),
    hi35_days = as.numeric(unlist(raw_data[[code]]))
  )
}) %>%
  separate(period, into = c("year", "month"), sep = "-", convert = TRUE) %>%
  arrange(region_code, year)

df_hi35_ssa_2023 <- df_hi35 %>%
  mutate(country_iso3 = sub("\\..*", "", region_code)) %>%
  filter(country_iso3 %in% ssa_iso3, year == 2023, !grepl("\\.", region_code))

head(df_hi35_ssa_2023)
saveRDS(df_hi35_ssa_2023, "df_hi35_ssa_2023.rds")








# ============================================================
# DATASET: Air pollution particulate matter
# PM2.5 air pollution, mean annual exposure (micrograms per cubic meter)
# ============================================================

setwd("~/Desktop/cardiovascular_capacity/analysis/data/World_Bank_extracted_data/")

library(dplyr)
library(stringr)
library(readr)

# SSA country codes
iso3_subsaharan <- c(
  "BFA", "CAF", "STP", "COD", "ETH", "NGA", "SOM", "GAB", "MRT", "SWZ", "LSO",
  "AGO", "BEN", "BWA", "BDI", "CPV", "CMR", "TCD", "CIV", "DJI", "GNQ", "GHA", "GIN", "GNB",
  "KEN", "LBR", "MDG", "MWI", "MLI", "MOZ", "MUS", "NAM", "RWA", "SEN", "SLE", "ZAF", "SSD", "COG",
  "GMB", "NER", "UGA", "ZMB", "ZWE", "ERI", "TGO", "COM", "TZA", "SYC", "COD", "ZAR", "SDN"
)

# Read CSV
air_pollution_data <- read_csv("world_bank_air_pollution_data.csv", skip = 2, col_names = FALSE)

# Filter SSA countries and extract 2020 (position 63)
air_pollution_ssa_2020 <- air_pollution_data %>%
  filter(X2 %in% iso3_subsaharan) %>%
  mutate(
    data_split = str_split(X3, ","),
    PM2.5_pollution = sapply(data_split, function(x) as.numeric(x[64])),  # 64 = 2020
    country_iso3 = X2  # new column
  ) %>%
  select(country = X1, iso3 = X2, country_iso3, PM2.5_pollution)

# Inspect
head(air_pollution_ssa_2020)
saveRDS(air_pollution_ssa_2020, "air_pollution_ssa_2020.rds")



# ------------------------------------------------------------
# Area of Focus : Sub-Saharan Africa
# Collection    : ERA5 0.25-degree
# Type          : Time Series
# Variable      : r50mm - Number of Days with Precipitation >50mm
# Product       : Annual
# Time Interval : 1950-2023
# Percentile    : Mean
# Scenario      : Historical
# Model         : ERA5
# Calculation   : x0.25
# ============================================================

collection <- "era5-x0.25"
variable   <- "r50mm"
product    <- "annual"
scenario   <- "historical"

api_url <- paste0(
  "https://cckpapi.worldbank.org/cckp/v1/",
  collection, "_timeseries_", variable, "_timeseries_", product,
  "_1950-2023_mean_", scenario, "_era5_x0.25_mean/region_ssf?_format=json"
)

response <- GET(api_url)
stop_for_status(response)

raw_data <- fromJSON(content(response, as = "text", encoding = "UTF-8"))$data
raw_data <- raw_data[map_lgl(raw_data, ~ length(.x) > 0)]

df_r50mm <- map_df(names(raw_data), function(code) {
  tibble(
    region_code = code,
    period = names(raw_data[[code]]),
    r50mm_days = as.numeric(unlist(raw_data[[code]]))
  )
}) %>%
  separate(period, into = c("year", "month"), sep = "-", convert = TRUE) %>%
  arrange(region_code, year)

df_r50mm_ssa_2023 <- df_r50mm %>%
  mutate(country_iso3 = sub("\\..*", "", region_code)) %>%
  filter(country_iso3 %in% ssa_iso3, year == 2023, !grepl("\\.", region_code))

head(df_r50mm_ssa_2023)
saveRDS(df_r50mm_ssa_2023, "df_r50mm_ssa_2023.rds")






# ============================================================
# DATASET: HIV
# Prevalence of HIV, total (% of population ages 15-49)
# ============================================================

setwd("~/Desktop/cardiovascular_capacity/analysis/data/World_Bank_extracted_data/")

library(dplyr)
library(stringr)
library(readr)

# SSA country codes
iso3_subsaharan <- c(
  "BFA", "CAF", "STP", "COD", "ETH", "NGA", "SOM", "GAB", "MRT", "SWZ", "LSO",
  "AGO", "BEN", "BWA", "BDI", "CPV", "CMR", "TCD", "CIV", "DJI", "GNQ", "GHA", "GIN", "GNB",
  "KEN", "LBR", "MDG", "MWI", "MLI", "MOZ", "MUS", "NAM", "RWA", "SEN", "SLE", "ZAF", "SSD", "COG",
  "GMB", "NER", "UGA", "ZMB", "ZWE", "ERI", "TGO", "COM", "TZA", "SYC", "COD", "ZAR", "SDN"
)

# Read CSV
HIV_data <- read_csv("HIV_2022_world_bank_from_WHO.csv", skip = 4, col_names = TRUE)

# Filter SSA countries and extract 2020 (position 63)
HIV_data_ssa_2022 <- HIV_data %>%
  filter(`Country Code` %in% iso3_subsaharan) %>%
  select(
    iso3 = `Country Code`,
    indicator = `Indicator Name`,
    hiv_prevalence_2022 = `2022`
  )

head(HIV_data_ssa_2022)
saveRDS(HIV_data_ssa_2022, "HIV_data_ssa_2022.rds")





