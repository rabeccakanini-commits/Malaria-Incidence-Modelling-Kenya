# ==========================================================
# 09_check_county_boundaries.R
# Purpose: Check and save the 12 study county boundaries
# ==========================================================

rm(list = ls())
setwd("~/Malaria_Project")

library(sf)
library(dplyr)

#####################################
# STEP 1: Define shapefile path and study counties
# ==========================================================

county_shapefile <- "01_raw_data/shapefiles/kenya_counties/ken_admin1.shp"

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

# ==========================================================
# STEP 2: Read county boundaries
# ==========================================================

kenya_counties <- st_read(county_shapefile, quiet = TRUE)

# Check column names and CRS
boundary_columns <- names(kenya_counties)
boundary_crs <- st_crs(kenya_counties)

boundary_columns
boundary_crs

# ==========================================================
# STEP 3: Inspect county names
# ==========================================================

county_names_check <- kenya_counties %>%
  st_drop_geometry() %>%
  select(adm1_name) %>%
  arrange(adm1_name)

county_names_check

# ==========================================================
# STEP 4: Filter to the 12 study counties
# ==========================================================

study_county_boundaries <- kenya_counties %>%
  filter(adm1_name %in% study_counties)

study_county_check <- study_county_boundaries %>%
  st_drop_geometry() %>%
  summarise(
    number_of_study_counties = n_distinct(adm1_name)
  )

missing_study_counties <- setdiff(
  study_counties,
  study_county_boundaries$adm1_name
)

study_county_check
missing_study_counties

# ==========================================================
# STEP 5: Save selected study county boundaries
# ==========================================================

dir.create(
  "02_clean_data/boundaries",
  recursive = TRUE,
  showWarnings = FALSE
)

st_write(
  study_county_boundaries,
  "02_clean_data/boundaries/study_county_boundaries_12_counties.gpkg",
  delete_dsn = TRUE,
  quiet = TRUE
)

study_boundary_saved <- file.exists(
  "02_clean_data/boundaries/study_county_boundaries_12_counties.gpkg"
)

study_boundary_saved
