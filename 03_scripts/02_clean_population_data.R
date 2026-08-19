# ==========================================================
# 02_clean_population_2016_2025.R
# Project: Malaria spatio-temporal modelling in Kenya
# Purpose: Inspect and clean population data for 2016–2025
# ==========================================================


# STEP 1: Set project, load packages, and list population files

rm(list = ls())

setwd("~/Malaria_Project")

library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)
library(janitor)

raw_population_dir <- "01_raw_data/population"
clean_population_dir <- "02_clean_data/population"

population_files <- tibble(
  file_name = list.files(
    path = raw_population_dir,
    full.names = FALSE
  )
) %>%
  mutate(
    file_path = file.path(raw_population_dir, file_name)
  )

population_files

# STEP 2: Inspect population data structure

population_raw <- read_csv(
  population_files$file_path[1],
  show_col_types = FALSE
) %>%
  clean_names()

population_raw

population_structure <- tibble(
  rows = nrow(population_raw),
  columns = ncol(population_raw)
)

population_structure

population_column_names <- tibble(
  column_number = seq_along(names(population_raw)),
  column_name = names(population_raw)
)

population_column_names

# STEP 3: Define study years and study counties

study_years <- 2016:2025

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
# STEP 4: Inspect county names in population data

population_counties <- population_raw %>%
  distinct(county) %>%
  arrange(county)

population_counties

# STEP 5: Clean and reshape population data

population_clean <- population_raw %>%
  mutate(
    county = str_squish(county),
    county = str_to_title(county),
    county = str_replace_all(county, "Elgeyo Marakwet", "Elgeyo-Marakwet")
  ) %>%
  filter(county %in% study_counties) %>%
  pivot_longer(
    cols = starts_with("pop"),
    names_to = "year",
    values_to = "population"
  ) %>%
  mutate(
    year = parse_number(year),
    population = parse_number(as.character(population))
  ) %>%
  filter(year %in% study_years) %>%
  arrange(county, year)

population_clean

population_clean %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    years = n_distinct(year),
    missing_population = sum(is.na(population)),
    minimum_population = min(population, na.rm = TRUE),
    maximum_population = max(population, na.rm = TRUE)
  )

# STEP 6: Final quality checks for population data

population_check <- population_clean %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    years = n_distinct(year),
    missing_county = sum(is.na(county)),
    missing_year = sum(is.na(year)),
    missing_population = sum(is.na(population)),
    minimum_population = min(population, na.rm = TRUE),
    maximum_population = max(population, na.rm = TRUE)
  )

population_check

# STEP 7: Check rows by county

population_by_county <- population_clean %>%
  count(county)

population_by_county

# STEP 8: Check rows by year

population_by_year <- population_clean %>%
  count(year)

population_by_year

# STEP 9: Check duplicate county-year records

population_duplicate_check <- population_clean %>%
  count(county, year) %>%
  filter(n > 1)

population_duplicate_check

# STEP 10: Save cleaned population data

write_csv(
  population_clean,
  file.path(clean_population_dir, "population_2016_2025_county_year.csv")
)