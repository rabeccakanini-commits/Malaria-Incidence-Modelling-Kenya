# ==========================================================
# 03_extract_rainfall_2016_2025.R
# Project: Malaria spatio-temporal modelling in Kenya
# Purpose: Extract monthly rainfall for study counties, 2016–2025
# ==========================================================


# STEP 1: Set project, load packages, and list rainfall files

rm(list = ls())

setwd("~/Malaria_Project")

library(dplyr)
library(stringr)
library(lubridate)
library(terra)
library(sf)
library(readr)
library(janitor)

raw_rainfall_dir <- "01_raw_data/rainfall"
clean_environment_dir <- "02_clean_data/environmental"

rainfall_files <- tibble(
  file_name = list.files(
    path = raw_rainfall_dir,
    pattern = "\\.tif$",
    full.names = FALSE
  )
) %>%
  mutate(
    file_path = file.path(raw_rainfall_dir, file_name)
  ) %>%
  arrange(file_name)

rainfall_files

# STEP 2: Read Kenya county boundary shapefile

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

county_shapefile_folder <- "01_raw_data/shapefiles/kenya_counties"

county_shapefile_path <- list.files(
  path = county_shapefile_folder,
  pattern = "\\.shp$",
  recursive = TRUE,
  full.names = TRUE
)[1]

kenya_counties <- st_read(county_shapefile_path, quiet = TRUE) %>%
  clean_names()

kenya_counties

# STEP 3: Read county boundary shapefile

county_shapefile_path <- "01_raw_data/shapefiles/kenya_counties/ken_admin1.shp"

kenya_counties <- st_read(county_shapefile_path, quiet = TRUE) %>%
  clean_names()

kenya_counties
# STEP 4: Check county shapefile structure

county_shape_check <- tibble(
  features = nrow(kenya_counties),
  columns = ncol(kenya_counties)
)

county_shape_check

names(kenya_counties)

# STEP 5: Select the 12 study counties from the shapefile

rainfall_counties <- kenya_counties %>%
  mutate(
    county = str_squish(adm1_name),
    county = str_to_title(county),
    county = str_replace_all(county, "Elgeyo Marakwet", "Elgeyo-Marakwet")
  ) %>%
  filter(county %in% study_counties) %>%
  select(county, geometry)

rainfall_counties

# STEP 6: Check rainfall raster and county boundary coordinate systems

rainfall_sample <- rast(rainfall_files$file_path[1])

rainfall_crs <- crs(rainfall_sample)
county_crs <- st_crs(rainfall_counties)$wkt

rainfall_sample
st_crs(rainfall_counties)

# STEP 7: Extract mean monthly rainfall for all study counties

extract_one_rainfall_file <- function(rainfall_file) {
  
  rainfall_year <- str_extract(basename(rainfall_file), "\\d{4}")
  rainfall_month <- str_extract(basename(rainfall_file), "(?<=\\.)\\d{2}(?=\\.tif)")
  
  rainfall_raster <- rast(rainfall_file)
  
  rainfall_extract <- terra::extract(
    rainfall_raster,
    vect(rainfall_counties),
    fun = mean,
    na.rm = TRUE
  )
  
  rainfall_data <- rainfall_counties %>%
    st_drop_geometry() %>%
    bind_cols(rainfall_extract) %>%
    select(-ID) %>%
    rename(rainfall_mm = 2) %>%
    mutate(
      year = as.numeric(rainfall_year),
      month = as.numeric(rainfall_month),
      date = as.Date(paste(year, month, "01", sep = "-"))
    ) %>%
    select(
      county,
      date,
      year,
      month,
      rainfall_mm
    )
  
  return(rainfall_data)
}

rainfall_2016_2025 <- rainfall_files$file_path %>%
  lapply(extract_one_rainfall_file) %>%
  bind_rows() %>%
  arrange(county, date)

rainfall_2016_2025

# STEP 8: Check extracted rainfall data

rainfall_check <- rainfall_2016_2025 %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    months = n_distinct(date),
    missing_rainfall = sum(is.na(rainfall_mm)),
    minimum_rainfall = min(rainfall_mm, na.rm = TRUE),
    maximum_rainfall = max(rainfall_mm, na.rm = TRUE)
  )

rainfall_by_year <- rainfall_2016_2025 %>%
  count(year)

rainfall_by_county <- rainfall_2016_2025 %>%
  count(county)

rainfall_duplicate_check <- rainfall_2016_2025 %>%
  count(county, date) %>%
  filter(n > 1)

rainfall_check
rainfall_by_year
rainfall_by_county
rainfall_duplicate_check

# STEP 9: Save cleaned rainfall data

write_csv(
  rainfall_2016_2025,
  file.path(clean_environment_dir, "rainfall_2016_2025_county_month.csv")
)
