# ==========================================================
# 05_extract_landcover_2016_2025.R
# Project: Malaria spatio-temporal modelling in Kenya
# Purpose: Extract land cover information for study counties
# ==========================================================


# STEP 1: Set project, load packages, and list land cover files

rm(list = ls())

setwd("~/Malaria_Project")

library(dplyr)
library(stringr)
library(lubridate)
library(terra)
library(sf)
library(readr)
library(janitor)

raw_landcover_dir <- "01_raw_data/land_cover"
clean_environment_dir <- "02_clean_data/environmental"

landcover_files <- tibble(
  file_name = list.files(
    path = raw_landcover_dir,
    full.names = FALSE
  )
) %>%
  mutate(
    file_path = file.path(raw_landcover_dir, file_name)
  ) %>%
  arrange(file_name)

landcover_files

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

landcover_counties <- kenya_counties %>%
  mutate(
    county = str_squish(adm1_name),
    county = str_to_title(county),
    county = str_replace_all(county, "Elgeyo Marakwet", "Elgeyo-Marakwet")
  ) %>%
  filter(county %in% study_counties) %>%
  select(county, geometry)

landcover_counties

# STEP 4: Inspect one land cover raster

landcover_sample <- rast(landcover_files$file_path[1])

landcover_sample

landcover_values <- values(landcover_sample)

landcover_value_check <- tibble(
  landcover_class = landcover_values[, 1]
) %>%
  filter(!is.na(landcover_class)) %>%
  count(landcover_class) %>%
  arrange(landcover_class)

landcover_value_check

# STEP 5: Add MODIS MCD12Q1 LC_Type1 land cover class legend

landcover_legend <- tibble(
  landcover_class = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17),
  landcover_name = c(
    "Evergreen Needleleaf Forests",
    "Evergreen Broadleaf Forests",
    "Deciduous Needleleaf Forests",
    "Deciduous Broadleaf Forests",
    "Mixed Forests",
    "Closed Shrublands",
    "Open Shrublands",
    "Woody Savannas",
    "Savannas",
    "Grasslands",
    "Permanent Wetlands",
    "Croplands",
    "Urban and Built-up Lands",
    "Cropland/Natural Vegetation Mosaics",
    "Permanent Snow and Ice",
    "Barren",
    "Water Bodies"
  )
)

# STEP 6: Extract land cover class proportions for all available years

extract_one_landcover_file <- function(landcover_file) {
  
  landcover_year <- str_extract(
    basename(landcover_file),
    "(?<=doy)\\d{4}"
  )
  
  landcover_raster <- rast(landcover_file)
  
  landcover_extract <- terra::extract(
    landcover_raster,
    vect(landcover_counties)
  )
  
  landcover_long <- landcover_extract %>%
    rename(
      county_id = ID,
      landcover_class = 2
    ) %>%
    mutate(
      county = landcover_counties$county[county_id],
      year = as.numeric(landcover_year)
    ) %>%
    filter(!is.na(landcover_class))
  
  landcover_proportions <- landcover_long %>%
    count(
      county,
      year,
      landcover_class,
      name = "cell_count"
    ) %>%
    group_by(county, year) %>%
    mutate(
      total_cells = sum(cell_count),
      proportion = cell_count / total_cells
    ) %>%
    ungroup() %>%
    left_join(
      landcover_legend,
      by = "landcover_class"
    ) %>%
    select(
      county,
      year,
      landcover_class,
      landcover_name,
      cell_count,
      total_cells,
      proportion
    ) %>%
    arrange(
      county,
      year,
      landcover_class
    )
  
  return(landcover_proportions)
}

landcover_2016_2024 <- landcover_files$file_path %>%
  lapply(extract_one_landcover_file) %>%
  bind_rows() %>%
  arrange(county, year, landcover_class)

landcover_2016_2024

# STEP 7: Check extracted land cover data

landcover_check <- landcover_2016_2024 %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    years = n_distinct(year),
    landcover_classes = n_distinct(landcover_class),
    missing_class = sum(is.na(landcover_class)),
    missing_name = sum(is.na(landcover_name)),
    missing_proportion = sum(is.na(proportion)),
    minimum_proportion = min(proportion, na.rm = TRUE),
    maximum_proportion = max(proportion, na.rm = TRUE)
  )

landcover_by_year <- landcover_2016_2024 %>%
  count(year)

landcover_by_county <- landcover_2016_2024 %>%
  count(county)

landcover_proportion_check <- landcover_2016_2024 %>%
  group_by(county, year) %>%
  summarise(
    total_proportion = sum(proportion, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(county, year)

landcover_check
landcover_by_year
landcover_by_county
landcover_proportion_check

# STEP 8: Create 2025 land cover using the latest available year, 2024

landcover_2025 <- landcover_2016_2024 %>%
  filter(year == 2024) %>%
  mutate(year = 2025)

landcover_2016_2025 <- bind_rows(
  landcover_2016_2024,
  landcover_2025
) %>%
  arrange(county, year, landcover_class)

landcover_2016_2025

# STEP 9: Check final land cover data for 2016-2025

landcover_final_check <- landcover_2016_2025 %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    years = n_distinct(year),
    landcover_classes = n_distinct(landcover_class),
    missing_class = sum(is.na(landcover_class)),
    missing_name = sum(is.na(landcover_name)),
    missing_proportion = sum(is.na(proportion)),
    minimum_proportion = min(proportion, na.rm = TRUE),
    maximum_proportion = max(proportion, na.rm = TRUE)
  )

landcover_final_by_year <- landcover_2016_2025 %>%
  count(year)

landcover_final_proportion_check <- landcover_2016_2025 %>%
  group_by(county, year) %>%
  summarise(
    total_proportion = sum(proportion, na.rm = TRUE),
    .groups = "drop"
  )

landcover_final_check
landcover_final_by_year
landcover_final_proportion_check

# STEP 10: Save final land cover data

write_csv(
  landcover_2016_2025,
  file.path(clean_environment_dir, "landcover_2016_2025_county_year_class.csv")
)
