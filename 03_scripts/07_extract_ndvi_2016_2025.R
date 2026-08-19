# ==========================================================
# 07_extract_ndvi_2016_2025.R
# Project: Malaria spatio-temporal modelling in Kenya
# Purpose: Extract monthly NDVI by county, 2016–2025
# ==========================================================

rm(list = ls())
setwd("~/Malaria_Project")

library(terra)
library(sf)
library(dplyr)
library(stringr)
library(lubridate)
library(readr)
library(tibble)

# Folders
ndvi_dir <- "01_raw_data/ndvi"
shapefile_path <- "01_raw_data/shapefiles/kenya_counties/ken_admin1.shp"
output_dir <- "02_clean_data/environmental"

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# Study counties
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

# STEP 1: List NDVI raster files

ndvi_files <- list.files(
  path = ndvi_dir,
  pattern = "\\.tif$",
  recursive = TRUE,
  full.names = TRUE
)

ndvi_files_check <- tibble(
  file_path = ndvi_files,
  file_name = basename(ndvi_files),
  folder = basename(dirname(ndvi_files))
)

ndvi_files_check

# STEP 2: Check number of NDVI files per year folder

ndvi_files_by_folder <- ndvi_files_check %>%
  count(folder) %>%
  arrange(folder)

ndvi_files_by_folder

# STEP 3: Extract date information from NDVI filenames

ndvi_files_info <- ndvi_files_check %>%
  mutate(
    doy_text = str_extract(file_name, "doy[0-9]{13}"),
    year = as.numeric(str_sub(doy_text, 4, 7)),
    day_of_year = as.numeric(str_sub(doy_text, 8, 10)),
    image_date = as.Date(day_of_year - 1, origin = paste0(year, "-01-01")),
    month = month(image_date),
    date = as.Date(paste(year, month, "01", sep = "-"))
  ) %>%
  arrange(image_date)

ndvi_files_info

# STEP 4: Check extracted NDVI dates

ndvi_date_check <- ndvi_files_info %>%
  summarise(
    files = n(),
    first_image_date = min(image_date, na.rm = TRUE),
    last_image_date = max(image_date, na.rm = TRUE),
    first_year = min(year, na.rm = TRUE),
    last_year = max(year, na.rm = TRUE),
    missing_year = sum(is.na(year)),
    missing_image_date = sum(is.na(image_date))
  )

ndvi_files_by_year <- ndvi_files_info %>%
  count(year) %>%
  arrange(year)

print(ndvi_date_check, width = Inf)
print(ndvi_files_by_year, n = Inf)

# STEP 5: Read and check Kenya county shapefile

kenya_counties <- st_read(shapefile_path, quiet = TRUE)

names(kenya_counties)
# STEP 6: Clean county names and filter to 12 study counties

kenya_counties_clean <- kenya_counties %>%
  mutate(
    county = adm1_name,
    county = str_squish(county),
    county = str_replace(county, "Elgeyo Marakwet", "Elgeyo-Marakwet")
  )

study_counties_shape <- kenya_counties_clean %>%
  filter(county %in% study_counties)

study_counties_check <- study_counties_shape %>%
  st_drop_geometry() %>%
  select(county, adm1_name, area_sqkm) %>%
  arrange(county)

study_counties_check

# STEP 7: Confirm all 12 study counties are present

missing_study_counties <- setdiff(
  study_counties,
  study_counties_shape$county
)

nrow(study_counties_shape)
missing_study_counties

# STEP 8: Inspect one NDVI raster and CRS before extraction

sample_ndvi <- rast(ndvi_files_info$file_path[1])

print(sample_ndvi)
print(crs(sample_ndvi))
print(st_crs(study_counties_shape))

# STEP 8: Inspect one NDVI raster and CRS before extraction

sample_ndvi <- rast(ndvi_files_info$file_path[1])

print(sample_ndvi)
print(crs(sample_ndvi))
print(st_crs(study_counties_shape))


# STEP 9: Convert study counties from sf to terra vector

study_counties_vect <- vect(study_counties_shape)


# STEP 10: Function to extract NDVI from one raster file

extract_one_ndvi <- function(file_path, image_date, year, month, date) {
  
  ndvi_raster <- rast(file_path)
  
  extracted <- terra::extract(
    ndvi_raster,
    study_counties_vect,
    fun = mean,
    na.rm = TRUE
  )
  
  result <- study_counties_shape %>%
    st_drop_geometry() %>%
    select(county) %>%
    mutate(ID = row_number()) %>%
    left_join(extracted, by = "ID") %>%
    rename(ndvi = 3) %>%
    mutate(
      image_date = image_date,
      year = year,
      month = month,
      date = date
    ) %>%
    select(
      county,
      image_date,
      year,
      month,
      date,
      ndvi
    )
  
  return(result)
}

# STEP 11: Extract NDVI for all raster files

ndvi_all_16day <- list()

for (i in seq_len(nrow(ndvi_files_info))) {
  
  message("Extracting NDVI file ", i, " of ", nrow(ndvi_files_info))
  
  ndvi_all_16day[[i]] <- extract_one_ndvi(
    file_path = ndvi_files_info$file_path[i],
    image_date = ndvi_files_info$image_date[i],
    year = ndvi_files_info$year[i],
    month = ndvi_files_info$month[i],
    date = ndvi_files_info$date[i]
  )
}

ndvi_all_16day <- bind_rows(ndvi_all_16day)

ndvi_all_16day

# STEP 12: Check 16-day NDVI extraction

ndvi_16day_check <- ndvi_all_16day %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_image_date = min(image_date, na.rm = TRUE),
    last_image_date = max(image_date, na.rm = TRUE),
    first_year = min(year, na.rm = TRUE),
    last_year = max(year, na.rm = TRUE),
    missing_ndvi = sum(is.na(ndvi)),
    min_ndvi = min(ndvi, na.rm = TRUE),
    max_ndvi = max(ndvi, na.rm = TRUE)
  )

print(ndvi_16day_check)


# STEP 13A: Inspect repeated NDVI images within each county-month before aggregation

ndvi_16day_monthly_structure_check <- ndvi_all_16day %>%
  count(county, year, month, date, name = "number_of_16day_images") %>%
  arrange(county, date)

ndvi_16day_images_distribution <- ndvi_16day_monthly_structure_check %>%
  count(number_of_16day_images) %>%
  arrange(number_of_16day_images)

ndvi_16day_images_distribution

# STEP 13B: Aggregate 16-day NDVI to county-month level

ndvi_county_month <- ndvi_all_16day %>%
  group_by(county, date, year, month) %>%
  summarise(
    ndvi = mean(ndvi, na.rm = TRUE),
    number_of_ndvi_images = n(),
    .groups = "drop"
  ) %>%
  arrange(county, date)

ndvi_county_month

# STEP 14: Check monthly NDVI dataset

ndvi_monthly_check <- ndvi_county_month %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_date = min(date, na.rm = TRUE),
    last_date = max(date, na.rm = TRUE),
    first_year = min(year, na.rm = TRUE),
    last_year = max(year, na.rm = TRUE),
    missing_ndvi = sum(is.na(ndvi)),
    min_ndvi = min(ndvi, na.rm = TRUE),
    max_ndvi = max(ndvi, na.rm = TRUE)
  )

ndvi_monthly_by_year <- ndvi_county_month %>%
  count(year) %>%
  arrange(year)

print(ndvi_monthly_check)
print(ndvi_monthly_by_year, n = Inf)

# STEP 15: Check number of NDVI images used per county-month

ndvi_images_per_month_check <- ndvi_county_month %>%
  count(number_of_ndvi_images) %>%
  arrange(number_of_ndvi_images)

ndvi_images_per_month_check

# STEP 16: Check duplicate county-month records

ndvi_duplicates_check <- ndvi_county_month %>%
  count(county, date) %>%
  filter(n > 1)

ndvi_duplicates_check

# STEP 17: Save monthly NDVI dataset

write_csv(
  ndvi_county_month,
  file.path(output_dir, "ndvi_2016_2025_county_month.csv")
)
