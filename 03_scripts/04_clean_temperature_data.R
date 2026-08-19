# ==========================================================
# 04_extract_temperature_2016_2025.R
# Project: Malaria spatio-temporal modelling in Kenya
# Purpose: Extract monthly temperature for study counties, 2016–2025
# ==========================================================


# STEP 1: Set project, load packages, and list temperature files

rm(list = ls())

setwd("~/Malaria_Project")

library(dplyr)
library(stringr)
library(lubridate)
library(terra)
library(sf)
library(readr)
library(janitor)

raw_temperature_dir <- "01_raw_data/temperature"
clean_environment_dir <- "02_clean_data/environmental"

temperature_files <- tibble(
  file_name = list.files(
    path = raw_temperature_dir,
    full.names = FALSE
  )
) %>%
  mutate(
    file_path = file.path(raw_temperature_dir, file_name)
  )

temperature_files

# STEP 2: Read county boundary shapefile and select study counties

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

kenya_counties <- st_read(county_shapefile_path, quiet = TRUE) %>%
  clean_names()

temperature_counties <- kenya_counties %>%
  mutate(
    county = str_squish(adm1_name),
    county = str_to_title(county),
    county = str_replace_all(county, "Elgeyo Marakwet", "Elgeyo-Marakwet")
  ) %>%
  filter(county %in% study_counties) %>%
  select(county, geometry)

temperature_counties

# STEP 3: Check selected counties

temperature_county_check <- temperature_counties %>%
  st_drop_geometry() %>%
  summarise(
    counties = n_distinct(county)
  )

temperature_county_check

# STEP 4: Inspect temperature NetCDF files

temperature_raster_1 <- rast(temperature_files$file_path[1])
temperature_raster_2 <- rast(temperature_files$file_path[2])

temperature_raster_1
temperature_raster_2

# STEP 5: Check temperature layer dates

temperature_dates_1 <- time(temperature_raster_1)
temperature_dates_2 <- time(temperature_raster_2)

temperature_dates_1
temperature_dates_2

# STEP 6: Create monthly dates for temperature layers

dates_2016_2020 <- seq(
  from = as.Date("2016-01-01"),
  to   = as.Date("2020-12-01"),
  by   = "month"
)

dates_2021_2025 <- seq(
  from = as.Date("2021-01-01"),
  to   = as.Date("2025-12-01"),
  by   = "month"
)

length(dates_2016_2020)
length(dates_2021_2025)

dates_2016_2020
dates_2021_2025

# STEP 7: Extract mean monthly temperature for all study counties

extract_temperature_raster <- function(temperature_raster, temperature_dates) {
  
  temperature_list <- lapply(
    seq_len(nlyr(temperature_raster)),
    function(i) {
      
      temperature_extract <- terra::extract(
        temperature_raster[[i]],
        vect(temperature_counties),
        fun = mean,
        na.rm = TRUE
      )
      
      temperature_data <- temperature_counties %>%
        st_drop_geometry() %>%
        bind_cols(temperature_extract) %>%
        select(-ID) %>%
        rename(temperature_k = 2) %>%
        mutate(
          date = temperature_dates[i],
          year = year(date),
          month = month(date),
          temperature_c = temperature_k - 273.15
        ) %>%
        select(
          county,
          date,
          year,
          month,
          temperature_c
        )
      
      return(temperature_data)
    }
  )
  
  bind_rows(temperature_list)
}

temperature_2016_2020 <- extract_temperature_raster(
  temperature_raster = temperature_raster_1,
  temperature_dates = dates_2016_2020
)

temperature_2021_2025 <- extract_temperature_raster(
  temperature_raster = temperature_raster_2,
  temperature_dates = dates_2021_2025
)

temperature_2016_2025 <- bind_rows(
  temperature_2016_2020,
  temperature_2021_2025
) %>%
  arrange(county, date)

temperature_2016_2025

# STEP 8: Check extracted temperature data

temperature_check <- temperature_2016_2025 %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    months = n_distinct(date),
    missing_temperature = sum(is.na(temperature_c)),
    minimum_temperature = min(temperature_c, na.rm = TRUE),
    maximum_temperature = max(temperature_c, na.rm = TRUE)
  )

temperature_by_year <- temperature_2016_2025 %>%
  count(year)

temperature_by_county <- temperature_2016_2025 %>%
  count(county)

temperature_duplicate_check <- temperature_2016_2025 %>%
  count(county, date) %>%
  filter(n > 1)

temperature_check
temperature_by_year
temperature_by_county
temperature_duplicate_check

# STEP 9: Save cleaned temperature data

write_csv(
  temperature_2016_2025,
  file.path(clean_environment_dir, "temperature_2016_2025_county_month.csv")
)
,