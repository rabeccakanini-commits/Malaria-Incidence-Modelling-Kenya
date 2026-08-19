# ==========================================================
# 04b_extract_humidity_2016_2025.R
# Project: Malaria spatio-temporal modelling in Kenya
# Purpose: Extract monthly dewpoint temperature and calculate
#          relative humidity for study counties, 2016–2025
# ==========================================================

rm(list = ls())

setwd("~/Malaria_Project")

library(dplyr)
library(stringr)
library(lubridate)
library(terra)
library(sf)
library(readr)
library(janitor)

raw_humidity_dir <- "01_raw_data/humidity"
clean_environment_dir <- "02_clean_data/environmental"

humidity_file <- file.path(
  raw_humidity_dir,
  "era5_2m_dewpoint_temperature_2016_2025_kenya.nc"
)

humidity_raster <- rast(humidity_file)

humidity_raster
nlyr(humidity_raster)

humidity_dates_all <- names(humidity_raster) %>%
  str_extract("[0-9]+$") %>%
  as.numeric() %>%
  as.POSIXct(
    origin = "1970-01-01",
    tz = "UTC"
  ) %>%
  as.Date()

humidity_dates_all
range(humidity_dates_all)
keep_layers <- which(
  humidity_dates_all >= as.Date("2016-01-01") &
    humidity_dates_all <= as.Date("2025-12-01")
)

humidity_raster <- humidity_raster[[keep_layers]]
humidity_dates <- humidity_dates_all[keep_layers]

nlyr(humidity_raster)
range(humidity_dates)

# STEP 3: Read county boundaries and select study counties

study_counties <- c(
  "Baringo",
  "West Pokot",
  "Turkana",
  "Marsabit",
  "Kwale",
  "Kirinyaga",
  "Kilifi",
  "Elgeyo-Marakwet",
  "Migori",
  "Kisumu",
  "Kisii",
  "Isiolo"
)

county_shapefile_path <- "01_raw_data/shapefiles/kenya_counties/ken_admin1.shp"

kenya_counties <- st_read(
  county_shapefile_path,
  quiet = TRUE
) %>%
  clean_names()

humidity_counties <- kenya_counties %>%
  mutate(
    county = str_squish(adm1_name),
    county = str_to_title(county),
    county = str_replace_all(
      county,
      "Elgeyo Marakwet",
      "Elgeyo-Marakwet"
    )
  ) %>%
  filter(county %in% study_counties) %>%
  select(county, geometry)

humidity_counties

# STEP 4: Check selected counties

humidity_county_check <- humidity_counties %>%
  st_drop_geometry() %>%
  summarise(
    counties = n_distinct(county)
  )

missing_counties <- setdiff(
  study_counties,
  humidity_counties$county
)

humidity_county_check
missing_counties

# STEP 5: Extract mean monthly dewpoint temperature
# for each study county

extract_dewpoint_raster <- function(
    dewpoint_raster,
    dewpoint_dates
) {
  
  dewpoint_list <- lapply(
    seq_len(nlyr(dewpoint_raster)),
    function(i) {
      
      dewpoint_extract <- terra::extract(
        dewpoint_raster[[i]],
        vect(humidity_counties),
        fun = mean,
        na.rm = TRUE
      )
      
      dewpoint_data <- humidity_counties %>%
        st_drop_geometry() %>%
        bind_cols(dewpoint_extract) %>%
        select(-ID) %>%
        rename(dewpoint_k = 2) %>%
        mutate(
          date = dewpoint_dates[i],
          year = year(date),
          month = month(date),
          dewpoint_c = dewpoint_k - 273.15
        ) %>%
        select(
          county,
          date,
          year,
          month,
          dewpoint_c
        )
      
      return(dewpoint_data)
    }
  )
  
  bind_rows(dewpoint_list)
}
dewpoint_2016_2025 <- extract_dewpoint_raster(
  dewpoint_raster = humidity_raster,
  dewpoint_dates = humidity_dates
) %>%
  arrange(county, date)

dewpoint_2016_2025

# STEP 6: Check extracted dewpoint data

dewpoint_check <- dewpoint_2016_2025 %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    months = n_distinct(date),
    missing_dewpoint = sum(is.na(dewpoint_c)),
    minimum_dewpoint = min(
      dewpoint_c,
      na.rm = TRUE
    ),
    maximum_dewpoint = max(
      dewpoint_c,
      na.rm = TRUE
    )
  )

dewpoint_duplicate_check <- dewpoint_2016_2025 %>%
  count(county, date) %>%
  filter(n > 1)

dewpoint_check
dewpoint_duplicate_check

# STEP 7: Read cleaned air-temperature data

temperature_data <- read_csv(
  file.path(
    clean_environment_dir,
    "temperature_2016_2025_county_month.csv"
  ),
  show_col_types = FALSE
) %>%
  mutate(
    date = as.Date(date)
  )

temperature_data

# STEP 8: Merge air temperature and dewpoint temperature

humidity_data <- temperature_data %>%
  left_join(
    dewpoint_2016_2025,
    by = c(
      "county",
      "date",
      "year",
      "month"
    )
  )

humidity_data

humidity_data %>%
  summarise(
    rows = n(),
    missing_temperature = sum(is.na(temperature_c)),
    missing_dewpoint = sum(is.na(dewpoint_c))
  )

# STEP 9: Calculate relative humidity

humidity_data <- humidity_data %>%
  mutate(
    relative_humidity = 100 *
      exp(
        (17.625 * dewpoint_c) /
          (243.04 + dewpoint_c)
      ) /
      exp(
        (17.625 * temperature_c) /
          (243.04 + temperature_c)
      ),
    
    relative_humidity = pmin(
      pmax(relative_humidity, 0),
      100
    )
  ) %>%
  select(
    county,
    date,
    year,
    month,
    temperature_c,
    dewpoint_c,
    relative_humidity
  ) %>%
  arrange(county, date)

humidity_data

humidity_check <- humidity_data %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    months = n_distinct(date),
    missing_temperature = sum(is.na(temperature_c)),
    missing_dewpoint = sum(is.na(dewpoint_c)),
    missing_humidity = sum(is.na(relative_humidity)),
    minimum_humidity = min(relative_humidity, na.rm = TRUE),
    maximum_humidity = max(relative_humidity, na.rm = TRUE),
    mean_humidity = mean(relative_humidity, na.rm = TRUE)
  )

humidity_check

humidity_duplicate_check <- humidity_data %>%
  count(county, date) %>%
  filter(n > 1)

humidity_duplicate_check

write_csv(
  humidity_data,
  file.path(
    clean_environment_dir,
    "humidity_2016_2025_county_month.csv"
  )
)
