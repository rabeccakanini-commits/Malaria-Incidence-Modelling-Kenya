# ==========================================================
# 08_check_clean_datasets_before_merging.R
# Purpose: Check all cleaned datasets before merging
# ==========================================================

rm(list = ls())
setwd("~/Malaria_Project")

library(readr)
library(dplyr)
library(lubridate)
library(tidyr)

# ==========================================================
# STEP 1: Define cleaned file paths
# ==========================================================

malaria_file <- "02_clean_data/malaria/malaria_cases_2016_2025_county_month.csv"

population_file <- "02_clean_data/population/population_2016_2025_county_year.csv"

rainfall_file <- "02_clean_data/environmental/rainfall_2016_2025_county_month.csv"

temperature_file <- "02_clean_data/environmental/temperature_2016_2025_county_month.csv"

humidity_file <- "02_clean_data/environmental/humidity_2016_2025_county_month.csv"

ndvi_file <- "02_clean_data/environmental/ndvi_2016_2025_county_month.csv"

landcover_file <- "02_clean_data/environmental/landcover_2016_2025_county_year_class.csv"

vector_file <- "02_clean_data/vector/vector_county_month_model_ready_2016_2025.csv"

boundary_file <- "02_clean_data/boundaries/study_county_boundaries_12_counties.gpkg"

health_seeking_file <-
  "02_clean_data/dhs/county_health_seeking_2022_formal_care.csv"

prevalence_file <-
  "02_clean_data/malaria_prevalence/county_malaria_prevalence_2016_2025.csv"
# ==========================================================
# STEP 2: Check that all cleaned files exist
# ==========================================================

clean_files_check <- tibble(
  dataset = c(
    "malaria",
    "population",
    "rainfall",
    "temperature",
    "humidity",
    "ndvi",
    "landcover",
    "vector",
    "health_seeking",
    "malaria_prevalence",
    "boundaries"
  ),
  file = c(
    malaria_file,
    population_file,
    rainfall_file,
    temperature_file,
    humidity_file,
    ndvi_file,
    landcover_file,
    vector_file,
    health_seeking_file,
    prevalence_file,
    boundary_file
  ),
  exists = file.exists(file)
)

clean_files_check


# ==========================================================
# STEP 3: Read all cleaned datasets
# ==========================================================

malaria_clean <- read_csv(
  malaria_file,
  show_col_types = FALSE
)

population_clean <- read_csv(
  population_file,
  show_col_types = FALSE
)

rainfall_clean <- read_csv(
  rainfall_file,
  show_col_types = FALSE
)

temperature_clean <- read_csv(
  temperature_file,
  show_col_types = FALSE
)

humidity_clean <- read_csv(
  humidity_file,
  show_col_types = FALSE
)

ndvi_clean <- read_csv(
  ndvi_file,
  show_col_types = FALSE
)

landcover_clean <- read_csv(
  landcover_file,
  show_col_types = FALSE
)

vector_clean <- read_csv(
  vector_file,
  show_col_types = FALSE
)

health_seeking_clean <- read_csv(
  health_seeking_file,
  show_col_types = FALSE
)

prevalence_clean <- read_csv(
  prevalence_file,
  show_col_types = FALSE
)


# ==========================================================
# STEP 4: Check rows and columns of each cleaned dataset
# ==========================================================

clean_dataset_shapes <- tibble(
  dataset = c(
    "malaria",
    "population",
    "rainfall",
    "temperature",
    "humidity",
    "ndvi",
    "landcover",
    "vector",
    "health_seeking",
    "malaria_prevalence"
  ),
  
  rows = c(
    nrow(malaria_clean),
    nrow(population_clean),
    nrow(rainfall_clean),
    nrow(temperature_clean),
    nrow(humidity_clean),
    nrow(ndvi_clean),
    nrow(landcover_clean),
    nrow(vector_clean),
    nrow(health_seeking_clean),
    nrow(prevalence_clean)
  ),
  
  columns = c(
    ncol(malaria_clean),
    ncol(population_clean),
    ncol(rainfall_clean),
    ncol(temperature_clean),
    ncol(humidity_clean),
    ncol(ndvi_clean),
    ncol(landcover_clean),
    ncol(vector_clean),
    ncol(health_seeking_clean),
    ncol(prevalence_clean)
  )
)

clean_dataset_shapes


# ==========================================================
# STEP 5: Inspect column names of cleaned datasets
# ==========================================================

clean_dataset_columns <- list(
  malaria = names(malaria_clean),
  population = names(population_clean),
  rainfall = names(rainfall_clean),
  temperature = names(temperature_clean),
  humidity = names(humidity_clean),
  ndvi = names(ndvi_clean),
  landcover = names(landcover_clean),
  vector = names(vector_clean),
  health_seeking = names(health_seeking_clean),
  malaria_prevalence = names(prevalence_clean)
)

clean_dataset_columns


# ==========================================================
# STEP 6: Check key columns needed for merging
# ==========================================================

key_column_check <- tibble(
  dataset = c(
    "malaria",
    "rainfall",
    "temperature",
    "humidity",
    "ndvi",
    "vector",
    "population",
    "landcover",
    "health_seeking",
    "malaria_prevalence"
  ),
  
  expected_level = c(
    "county-month",
    "county-month",
    "county-month",
    "county-month",
    "county-month",
    "county-month",
    "county-year",
    "county-year-class",
    "county",
    "county-year"
  ),
  
  has_county = c(
    "county" %in% names(malaria_clean),
    "county" %in% names(rainfall_clean),
    "county" %in% names(temperature_clean),
    "county" %in% names(humidity_clean),
    "county" %in% names(ndvi_clean),
    "county" %in% names(vector_clean),
    "county" %in% names(population_clean),
    "county" %in% names(landcover_clean),
    "county" %in% names(health_seeking_clean),
    "county" %in% names(prevalence_clean)
  ),
  
  has_date = c(
    "date" %in% names(malaria_clean),
    "date" %in% names(rainfall_clean),
    "date" %in% names(temperature_clean),
    "date" %in% names(humidity_clean),
    "date" %in% names(ndvi_clean),
    "date" %in% names(vector_clean),
    "date" %in% names(population_clean),
    "date" %in% names(landcover_clean),
    "date" %in% names(health_seeking_clean),
    "date" %in% names(prevalence_clean)
  ),
  
  has_year = c(
    "year" %in% names(malaria_clean),
    "year" %in% names(rainfall_clean),
    "year" %in% names(temperature_clean),
    "year" %in% names(humidity_clean),
    "year" %in% names(ndvi_clean),
    "year" %in% names(vector_clean),
    "year" %in% names(population_clean),
    "year" %in% names(landcover_clean),
    "year" %in% names(health_seeking_clean),
    "year" %in% names(prevalence_clean)
  ),
  
  has_month = c(
    "month" %in% names(malaria_clean),
    "month" %in% names(rainfall_clean),
    "month" %in% names(temperature_clean),
    "month" %in% names(humidity_clean),
    "month" %in% names(ndvi_clean),
    "month" %in% names(vector_clean),
    "month" %in% names(population_clean),
    "month" %in% names(landcover_clean),
    "month" %in% names(health_seeking_clean),
    "month" %in% names(prevalence_clean)
  )
)

key_column_check


# ==========================================================
# STEP 7: Check county names across cleaned datasets
# ==========================================================

county_names_check <- tibble(
  dataset = c(
    "malaria",
    "population",
    "rainfall",
    "temperature",
    "humidity",
    "ndvi",
    "landcover",
    "vector",
    "health_seeking",
    "malaria_prevalence"
  ),
  
  number_of_counties = c(
    n_distinct(malaria_clean$county),
    n_distinct(population_clean$county),
    n_distinct(rainfall_clean$county),
    n_distinct(temperature_clean$county),
    n_distinct(humidity_clean$county),
    n_distinct(ndvi_clean$county),
    n_distinct(landcover_clean$county),
    n_distinct(vector_clean$county),
    n_distinct(health_seeking_clean$county),
    n_distinct(prevalence_clean$county)
  ),
  
  counties = c(
    paste(
      sort(unique(malaria_clean$county)),
      collapse = ", "
    ),
    
    paste(
      sort(unique(population_clean$county)),
      collapse = ", "
    ),
    
    paste(
      sort(unique(rainfall_clean$county)),
      collapse = ", "
    ),
    
    paste(
      sort(unique(temperature_clean$county)),
      collapse = ", "
    ),
    
    paste(
      sort(unique(humidity_clean$county)),
      collapse = ", "
    ),
    
    paste(
      sort(unique(ndvi_clean$county)),
      collapse = ", "
    ),
    
    paste(
      sort(unique(landcover_clean$county)),
      collapse = ", "
    ),
    
    paste(
      sort(unique(vector_clean$county)),
      collapse = ", "
    ),
    
    paste(
      sort(unique(health_seeking_clean$county)),
      collapse = ", "
    ),
    
    paste(
      sort(unique(prevalence_clean$county)),
      collapse = ", "
    )
  )
)

county_names_check


# ==========================================================
# STEP 8: Check missing counties in each cleaned dataset
# ==========================================================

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

missing_counties_check <- tibble(
  dataset = c(
    "malaria",
    "population",
    "rainfall",
    "temperature",
    "humidity",
    "ndvi",
    "landcover",
    "vector",
    "health_seeking",
    "malaria_prevalence"
  ),
  
  missing_counties = c(
    paste(
      setdiff(
        study_counties,
        unique(malaria_clean$county)
      ),
      collapse = ", "
    ),
    
    paste(
      setdiff(
        study_counties,
        unique(population_clean$county)
      ),
      collapse = ", "
    ),
    
    paste(
      setdiff(
        study_counties,
        unique(rainfall_clean$county)
      ),
      collapse = ", "
    ),
    
    paste(
      setdiff(
        study_counties,
        unique(temperature_clean$county)
      ),
      collapse = ", "
    ),
    
    paste(
      setdiff(
        study_counties,
        unique(humidity_clean$county)
      ),
      collapse = ", "
    ),
    
    paste(
      setdiff(
        study_counties,
        unique(ndvi_clean$county)
      ),
      collapse = ", "
    ),
    
    paste(
      setdiff(
        study_counties,
        unique(landcover_clean$county)
      ),
      collapse = ", "
    ),
    
    paste(
      setdiff(
        study_counties,
        unique(vector_clean$county)
      ),
      collapse = ", "
    ),
    
    paste(
      setdiff(
        study_counties,
        unique(health_seeking_clean$county)
      ),
      collapse = ", "
    ),
    
    paste(
      setdiff(
        study_counties,
        unique(prevalence_clean$county)
      ),
      collapse = ", "
    )
  )
)

missing_counties_check


# ==========================================================
# STEP 9: Check date and year coverage
# ==========================================================

malaria_clean <- malaria_clean %>%
  mutate(
    date = as.Date(date)
  )

rainfall_clean <- rainfall_clean %>%
  mutate(
    date = as.Date(date)
  )

temperature_clean <- temperature_clean %>%
  mutate(
    date = as.Date(date)
  )

humidity_clean <- humidity_clean %>%
  mutate(
    date = as.Date(date)
  )

ndvi_clean <- ndvi_clean %>%
  mutate(
    date = as.Date(date)
  )

vector_clean <- vector_clean %>%
  mutate(
    date = as.Date(date)
  )


date_year_coverage_check <- tibble(
  dataset = c(
    "malaria",
    "rainfall",
    "temperature",
    "humidity",
    "ndvi",
    "vector",
    "population",
    "landcover",
    "malaria_prevalence"
  ),
  
  first_date = c(
    min(malaria_clean$date, na.rm = TRUE),
    min(rainfall_clean$date, na.rm = TRUE),
    min(temperature_clean$date, na.rm = TRUE),
    min(humidity_clean$date, na.rm = TRUE),
    min(ndvi_clean$date, na.rm = TRUE),
    min(vector_clean$date, na.rm = TRUE),
    as.Date(NA),
    as.Date(NA),
    as.Date(NA)
  ),
  
  last_date = c(
    max(malaria_clean$date, na.rm = TRUE),
    max(rainfall_clean$date, na.rm = TRUE),
    max(temperature_clean$date, na.rm = TRUE),
    max(humidity_clean$date, na.rm = TRUE),
    max(ndvi_clean$date, na.rm = TRUE),
    max(vector_clean$date, na.rm = TRUE),
    as.Date(NA),
    as.Date(NA),
    as.Date(NA)
  ),
  
  first_year = c(
    min(malaria_clean$year, na.rm = TRUE),
    min(rainfall_clean$year, na.rm = TRUE),
    min(temperature_clean$year, na.rm = TRUE),
    min(humidity_clean$year, na.rm = TRUE),
    min(ndvi_clean$year, na.rm = TRUE),
    min(vector_clean$year, na.rm = TRUE),
    min(population_clean$year, na.rm = TRUE),
    min(landcover_clean$year, na.rm = TRUE),
    min(prevalence_clean$year, na.rm = TRUE)
  ),
  
  last_year = c(
    max(malaria_clean$year, na.rm = TRUE),
    max(rainfall_clean$year, na.rm = TRUE),
    max(temperature_clean$year, na.rm = TRUE),
    max(humidity_clean$year, na.rm = TRUE),
    max(ndvi_clean$year, na.rm = TRUE),
    max(vector_clean$year, na.rm = TRUE),
    max(population_clean$year, na.rm = TRUE),
    max(landcover_clean$year, na.rm = TRUE),
    max(prevalence_clean$year, na.rm = TRUE)
  )
)

date_year_coverage_check


# ==========================================================
# STEP 10: Check rows per year
# ==========================================================

malaria_rows_by_year <- malaria_clean %>%
  count(
    year,
    name = "malaria_rows"
  )

rainfall_rows_by_year <- rainfall_clean %>%
  count(
    year,
    name = "rainfall_rows"
  )

temperature_rows_by_year <- temperature_clean %>%
  count(
    year,
    name = "temperature_rows"
  )

humidity_rows_by_year <- humidity_clean %>%
  count(
    year,
    name = "humidity_rows"
  )

ndvi_rows_by_year <- ndvi_clean %>%
  count(
    year,
    name = "ndvi_rows"
  )

vector_rows_by_year <- vector_clean %>%
  count(
    year,
    name = "vector_rows"
  )

population_rows_by_year <- population_clean %>%
  count(
    year,
    name = "population_rows"
  )

landcover_rows_by_year <- landcover_clean %>%
  count(
    year,
    name = "landcover_rows"
  )

prevalence_rows_by_year <- prevalence_clean %>%
  count(
    year,
    name = "prevalence_rows"
  )


rows_by_year_check <- malaria_rows_by_year %>%
  full_join(
    rainfall_rows_by_year,
    by = "year"
  ) %>%
  full_join(
    temperature_rows_by_year,
    by = "year"
  ) %>%
  full_join(
    humidity_rows_by_year,
    by = "year"
  ) %>%
  full_join(
    ndvi_rows_by_year,
    by = "year"
  ) %>%
  full_join(
    vector_rows_by_year,
    by = "year"
  ) %>%
  full_join(
    population_rows_by_year,
    by = "year"
  ) %>%
  full_join(
    landcover_rows_by_year,
    by = "year"
  ) %>%
  full_join(
    prevalence_rows_by_year,
    by = "year"
  ) %>%
  arrange(
    year
  )


as.data.frame(
  rows_by_year_check
)


# ==========================================================
# STEP 11: Check duplicate records
# ==========================================================

malaria_duplicates <- malaria_clean %>%
  count(
    county,
    date
  ) %>%
  filter(
    n > 1
  )

rainfall_duplicates <- rainfall_clean %>%
  count(
    county,
    date
  ) %>%
  filter(
    n > 1
  )

temperature_duplicates <- temperature_clean %>%
  count(
    county,
    date
  ) %>%
  filter(
    n > 1
  )

humidity_duplicates <- humidity_clean %>%
  count(
    county,
    date
  ) %>%
  filter(
    n > 1
  )

ndvi_duplicates <- ndvi_clean %>%
  count(
    county,
    date
  ) %>%
  filter(
    n > 1
  )

vector_duplicates <- vector_clean %>%
  count(
    county,
    date
  ) %>%
  filter(
    n > 1
  )

population_duplicates <- population_clean %>%
  count(
    county,
    year
  ) %>%
  filter(
    n > 1
  )

landcover_duplicates <- landcover_clean %>%
  count(
    county,
    year,
    landcover_class
  ) %>%
  filter(
    n > 1
  )

health_seeking_duplicates <- health_seeking_clean %>%
  count(
    county
  ) %>%
  filter(
    n > 1
  )

prevalence_duplicates <- prevalence_clean %>%
  count(
    county,
    year
  ) %>%
  filter(
    n > 1
  )


duplicate_check_summary <- tibble(
  dataset = c(
    "malaria",
    "rainfall",
    "temperature",
    "humidity",
    "ndvi",
    "vector",
    "population",
    "landcover",
    "health_seeking",
    "malaria_prevalence"
  ),
  
  duplicate_rows = c(
    nrow(malaria_duplicates),
    nrow(rainfall_duplicates),
    nrow(temperature_duplicates),
    nrow(humidity_duplicates),
    nrow(ndvi_duplicates),
    nrow(vector_duplicates),
    nrow(population_duplicates),
    nrow(landcover_duplicates),
    nrow(health_seeking_duplicates),
    nrow(prevalence_duplicates)
  )
)

duplicate_check_summary


# ==========================================================
# STEP 12: Check missing values in cleaned datasets
# ==========================================================

missing_values_check <- tibble(
  dataset = c(
    "malaria",
    "population",
    "rainfall",
    "temperature",
    "humidity",
    "ndvi",
    "landcover",
    "vector",
    "health_seeking",
    "malaria_prevalence"
  ),
  
  total_missing_values = c(
    sum(is.na(malaria_clean)),
    sum(is.na(population_clean)),
    sum(is.na(rainfall_clean)),
    sum(is.na(temperature_clean)),
    sum(is.na(humidity_clean)),
    sum(is.na(ndvi_clean)),
    sum(is.na(landcover_clean)),
    sum(is.na(vector_clean)),
    sum(is.na(health_seeking_clean)),
    sum(is.na(prevalence_clean))
  )
)

missing_values_check


# ==========================================================
# STEP 13: Detailed missing values by variable
# ==========================================================

malaria_missing_by_variable <- malaria_clean %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.))
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  mutate(
    dataset = "malaria"
  )


population_missing_by_variable <- population_clean %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.))
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  mutate(
    dataset = "population"
  )


rainfall_missing_by_variable <- rainfall_clean %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.))
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  mutate(
    dataset = "rainfall"
  )


temperature_missing_by_variable <- temperature_clean %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.))
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  mutate(
    dataset = "temperature"
  )


humidity_missing_by_variable <- humidity_clean %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.))
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  mutate(
    dataset = "humidity"
  )


ndvi_missing_by_variable <- ndvi_clean %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.))
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  mutate(
    dataset = "ndvi"
  )


landcover_missing_by_variable <- landcover_clean %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.))
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  mutate(
    dataset = "landcover"
  )


vector_missing_by_variable <- vector_clean %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.))
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  mutate(
    dataset = "vector"
  )


health_seeking_missing_by_variable <- health_seeking_clean %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.))
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  mutate(
    dataset = "health_seeking"
  )


prevalence_missing_by_variable <- prevalence_clean %>%
  summarise(
    across(
      everything(),
      ~ sum(is.na(.))
    )
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "missing_values"
  ) %>%
  mutate(
    dataset = "malaria_prevalence"
  )


missing_by_variable_check <- bind_rows(
  malaria_missing_by_variable,
  population_missing_by_variable,
  rainfall_missing_by_variable,
  temperature_missing_by_variable,
  humidity_missing_by_variable,
  ndvi_missing_by_variable,
  landcover_missing_by_variable,
  vector_missing_by_variable,
  health_seeking_missing_by_variable,
  prevalence_missing_by_variable
) %>%
  select(
    dataset,
    variable,
    missing_values
  ) %>%
  arrange(
    dataset,
    desc(missing_values)
  )


missing_by_variable_check


# ==========================================================
# STEP 14: Preview cleaned datasets before merging
# ==========================================================

glimpse(malaria_clean)

glimpse(population_clean)

glimpse(rainfall_clean)

glimpse(temperature_clean)

glimpse(humidity_clean)

glimpse(ndvi_clean)

glimpse(landcover_clean)

glimpse(vector_clean)

glimpse(health_seeking_clean)

glimpse(prevalence_clean)


# ==========================================================
# STEP 15: Summarise key numeric variables
# ==========================================================

malaria_numeric_summary <- malaria_clean %>%
  summarise(
    min_cases = min(
      malaria_cases,
      na.rm = TRUE
    ),
    max_cases = max(
      malaria_cases,
      na.rm = TRUE
    ),
    total_cases = sum(
      malaria_cases,
      na.rm = TRUE
    )
  )

population_numeric_summary <- population_clean %>%
  summarise(
    min_population = min(
      population,
      na.rm = TRUE
    ),
    max_population = max(
      population,
      na.rm = TRUE
    )
  )

rainfall_numeric_summary <- rainfall_clean %>%
  summarise(
    min_rainfall = min(
      rainfall_mm,
      na.rm = TRUE
    ),
    max_rainfall = max(
      rainfall_mm,
      na.rm = TRUE
    ),
    mean_rainfall = mean(
      rainfall_mm,
      na.rm = TRUE
    )
  )

temperature_numeric_summary <- temperature_clean %>%
  summarise(
    min_temperature = min(
      temperature_c,
      na.rm = TRUE
    ),
    max_temperature = max(
      temperature_c,
      na.rm = TRUE
    ),
    mean_temperature = mean(
      temperature_c,
      na.rm = TRUE
    )
  )

humidity_numeric_summary <- humidity_clean %>%
  summarise(
    min_humidity = min(
      relative_humidity,
      na.rm = TRUE
    ),
    max_humidity = max(
      relative_humidity,
      na.rm = TRUE
    ),
    mean_humidity = mean(
      relative_humidity,
      na.rm = TRUE
    )
  )

ndvi_numeric_summary <- ndvi_clean %>%
  summarise(
    min_ndvi = min(
      ndvi,
      na.rm = TRUE
    ),
    max_ndvi = max(
      ndvi,
      na.rm = TRUE
    ),
    mean_ndvi = mean(
      ndvi,
      na.rm = TRUE
    )
  )

vector_numeric_summary <- vector_clean %>%
  summarise(
    min_female_anopheles = min(
      female_anopheles,
      na.rm = TRUE
    ),
    max_female_anopheles = max(
      female_anopheles,
      na.rm = TRUE
    ),
    total_female_anopheles = sum(
      female_anopheles,
      na.rm = TRUE
    ),
    total_anopheles = sum(
      total_anopheles,
      na.rm = TRUE
    )
  )

malaria_numeric_summary
population_numeric_summary
rainfall_numeric_summary
temperature_numeric_summary
humidity_numeric_summary
ndvi_numeric_summary
vector_numeric_summary


# ==========================================================
# STEP 16: Group land-cover classes into modelling categories
# ==========================================================

landcover_grouped <- landcover_clean %>%
  mutate(
    landcover_group = case_when(
      landcover_class %in% c(
        1,
        2,
        3,
        4,
        5
      ) ~ "forest",
      
      landcover_class %in% c(
        6,
        7,
        8,
        9
      ) ~ "shrub_savanna",
      
      landcover_class == 10 ~ "grassland",
      
      landcover_class == 11 ~ "wetland",
      
      landcover_class %in% c(
        12,
        14
      ) ~ "cropland",
      
      landcover_class == 13 ~ "urban",
      
      landcover_class == 16 ~ "barren",
      
      landcover_class == 17 ~ "water",
      
      TRUE ~ "other"
    )
  ) %>%
  group_by(
    county,
    year,
    landcover_group
  ) %>%
  summarise(
    landcover_proportion = sum(
      proportion,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

landcover_grouped


# ==========================================================
# STEP 17: Check grouped land-cover proportions
# ==========================================================

landcover_grouped_check <- landcover_grouped %>%
  group_by(
    county,
    year
  ) %>%
  summarise(
    number_of_groups = n(),
    total_proportion = sum(
      landcover_proportion,
      na.rm = TRUE
    ),
    .groups = "drop"
  )

landcover_grouped_summary <- landcover_grouped_check %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_year = min(
      year,
      na.rm = TRUE
    ),
    last_year = max(
      year,
      na.rm = TRUE
    ),
    min_total_proportion = min(
      total_proportion,
      na.rm = TRUE
    ),
    max_total_proportion = max(
      total_proportion,
      na.rm = TRUE
    ),
    mean_total_proportion = mean(
      total_proportion,
      na.rm = TRUE
    )
  )

landcover_grouped_summary


# ==========================================================
# STEP 18: Convert grouped land cover to wide format
# ==========================================================

landcover_model <- landcover_grouped %>%
  mutate(
    landcover_group = paste0(
      landcover_group,
      "_prop"
    )
  ) %>%
  pivot_wider(
    names_from = landcover_group,
    values_from = landcover_proportion,
    values_fill = 0
  ) %>%
  arrange(
    county,
    year
  )

landcover_model_check <- landcover_model %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_year = min(
      year,
      na.rm = TRUE
    ),
    last_year = max(
      year,
      na.rm = TRUE
    ),
    missing_values = sum(
      is.na(.)
    )
  )

landcover_model_check

glimpse(
  landcover_model
)


# ==========================================================
# STEP 19: Check grouped land-cover model variables
# ==========================================================

landcover_model_names <- names(
  landcover_model
)

landcover_model_names

landcover_model_preview <- landcover_model %>%
  select(
    county,
    year,
    cropland_prop,
    grassland_prop,
    shrub_savanna_prop,
    forest_prop,
    wetland_prop,
    urban_prop,
    barren_prop,
    water_prop
  ) %>%
  arrange(
    county,
    year
  )

landcover_model_preview %>%
  head(20)


# ==========================================================
# STEP 19B: Confirm grouped land-cover proportions sum to 1
# ==========================================================

landcover_model_proportion_check <- landcover_model %>%
  mutate(
    total_landcover_prop =
      barren_prop +
      cropland_prop +
      forest_prop +
      grassland_prop +
      shrub_savanna_prop +
      urban_prop +
      water_prop +
      wetland_prop
  ) %>%
  summarise(
    rows = n(),
    
    min_total_landcover_prop = min(
      total_landcover_prop,
      na.rm = TRUE
    ),
    
    max_total_landcover_prop = max(
      total_landcover_prop,
      na.rm = TRUE
    ),
    
    mean_total_landcover_prop = mean(
      total_landcover_prop,
      na.rm = TRUE
    )
  )

landcover_model_proportion_check


# ==========================================================
# STEP 20: Prepare monthly malaria-environment base dataset
# ==========================================================

monthly_case_environment_data <- malaria_clean %>%
  
  # --------------------------------------------------------
# Population
# --------------------------------------------------------

left_join(
  population_clean,
  by = c(
    "county",
    "year"
  )
) %>%
  
  # --------------------------------------------------------
# Rainfall
# --------------------------------------------------------

left_join(
  rainfall_clean %>%
    select(
      county,
      date,
      year,
      month,
      rainfall_mm
    ),
  by = c(
    "county",
    "date",
    "year",
    "month"
  )
) %>%
  
  # --------------------------------------------------------
# Temperature
# --------------------------------------------------------

left_join(
  temperature_clean %>%
    select(
      county,
      date,
      year,
      month,
      temperature_c
    ),
  by = c(
    "county",
    "date",
    "year",
    "month"
  )
) %>%
  
  # --------------------------------------------------------
# Relative humidity
# --------------------------------------------------------

left_join(
  humidity_clean %>%
    select(
      county,
      date,
      year,
      month,
      relative_humidity
    ),
  by = c(
    "county",
    "date",
    "year",
    "month"
  )
) %>%
  
  # --------------------------------------------------------
# NDVI
# --------------------------------------------------------

left_join(
  ndvi_clean %>%
    select(
      county,
      date,
      year,
      month,
      ndvi,
      number_of_ndvi_images
    ),
  by = c(
    "county",
    "date",
    "year",
    "month"
  )
) %>%
  
  # --------------------------------------------------------
# Land cover
# --------------------------------------------------------

left_join(
  landcover_model,
  by = c(
    "county",
    "year"
  )
) %>%
  
  # --------------------------------------------------------
# DHS 2022 health-seeking behaviour
#
# Joined by county only.
# The same county-level value is therefore repeated
# across all months from 2016–2025.
# --------------------------------------------------------

left_join(
  health_seeking_clean %>%
    select(
      county,
      health_seeking_2022
    ),
  by = "county"
) %>%
  
  # --------------------------------------------------------
# MAP malaria prevalence
#
# Joined by county + year.
# The annual prevalence value is repeated across
# all 12 months within that county-year.
# --------------------------------------------------------

left_join(
  prevalence_clean %>%
    select(
      county,
      year,
      malaria_prevalence_percent,
      malaria_prevalence
    ),
  by = c(
    "county",
    "year"
  )
) %>%
  
  # --------------------------------------------------------
# Derived variables
# --------------------------------------------------------

mutate(
  # Original malaria incidence based on total population
  incidence_per_1000 =
    (malaria_cases / population) * 1000,
  
  # Original population offset
  log_population =
    log(population),
  
  # Health-seeking-adjusted population
  population_seeking_care =
    population * health_seeking_2022,
  
  # Log of the health-seeking-adjusted population
  log_population_seeking_care =
    log(population_seeking_care)
) %>%
  
  arrange(
    county,
    date
  )


# ==========================================================
# STEP 20B: Check monthly malaria-environment base dataset
# ==========================================================

monthly_case_environment_check <- monthly_case_environment_data %>%
  summarise(
    
    rows = n(),
    
    counties = n_distinct(
      county
    ),
    
    first_date = min(
      date,
      na.rm = TRUE
    ),
    
    last_date = max(
      date,
      na.rm = TRUE
    ),
    
    missing_population = sum(
      is.na(population)
    ),
    
    missing_rainfall = sum(
      is.na(rainfall_mm)
    ),
    
    missing_temperature = sum(
      is.na(temperature_c)
    ),
    
    missing_humidity = sum(
      is.na(relative_humidity)
    ),
    
    missing_ndvi = sum(
      is.na(ndvi)
    ),
    
    missing_landcover = sum(
      is.na(cropland_prop)
    ),
    
    missing_health_seeking = sum(
      is.na(health_seeking_2022)
    ),
    
    missing_population_seeking_care = sum(
      is.na(population_seeking_care)
    ),
    
    missing_log_population_seeking_care = sum(
      is.na(log_population_seeking_care)
    ),
    
    missing_prevalence = sum(
      is.na(malaria_prevalence)
    ),
    
    missing_incidence = sum(
      is.na(incidence_per_1000)
    ),
    
    missing_log_population = sum(
      is.na(log_population)
    )
  )

monthly_case_environment_check

glimpse(
  monthly_case_environment_data
)


# ==========================================================
# STEP 21: Strategy 1 - Inner join by county-month
# Matching months where both vector and case data are available
# ==========================================================

merge_inner_monthly <- monthly_case_environment_data %>%
  inner_join(
    vector_clean,
    by = c(
      "county",
      "date",
      "year",
      "month"
    )
  ) %>%
  mutate(
    has_vector_data = 1
  ) %>%
  arrange(
    county,
    date
  )


merge_inner_monthly_check <- merge_inner_monthly %>%
  summarise(
    rows = n(),
    
    counties = n_distinct(
      county
    ),
    
    first_date = min(
      date,
      na.rm = TRUE
    ),
    
    last_date = max(
      date,
      na.rm = TRUE
    ),
    
    missing_vector_records = sum(
      is.na(vector_records_or_collections)
    ),
    
    missing_female_anopheles = sum(
      is.na(female_anopheles)
    ),
    
    missing_total_anopheles = sum(
      is.na(total_anopheles)
    ),
    
    missing_humidity = sum(
      is.na(relative_humidity)
    ),
    
    missing_health_seeking = sum(
      is.na(health_seeking_2022)
    ),
    
    missing_population_seeking_care = sum(
      is.na(population_seeking_care)
    ),
    
    missing_log_population_seeking_care = sum(
      is.na(log_population_seeking_care)
    ),
    
    total_female_anopheles = sum(
      female_anopheles,
      na.rm = TRUE
    ),
    
    total_anopheles = sum(
      total_anopheles,
      na.rm = TRUE
    )
  )


merge_inner_monthly_check


glimpse(
  merge_inner_monthly
)


merge_inner_monthly %>%
  select(
    county,
    date,
    year,
    month,
    malaria_cases,
    population,
    health_seeking_2022,
    population_seeking_care,
    log_population_seeking_care,
    incidence_per_1000,
    rainfall_mm,
    temperature_c,
    relative_humidity,
    ndvi,
    female_anopheles,
    total_anopheles
  ) %>%
  head(20)



# ==========================================================
# STEP 22: Strategy 2 - Full join by county-quarter
# ==========================================================

case_environment_quarterly <- monthly_case_environment_data %>%
  mutate(
    quarter = lubridate::quarter(
      date
    ),
    
    year_quarter = paste0(
      year,
      "_Q",
      quarter
    )
  ) %>%
  group_by(
    county,
    year,
    quarter,
    year_quarter
  ) %>%
  summarise(
    malaria_cases = sum(
      malaria_cases,
      na.rm = TRUE
    ),
    
    # ------------------------------------------------------
    # Original total population
    # ------------------------------------------------------
    
    population = mean(
      population,
      na.rm = TRUE
    ),
    
    incidence_per_1000 =
      (malaria_cases / population) * 1000,
    
    log_population = log(
      population
    ),
    
    # ------------------------------------------------------
    # Health-seeking-adjusted population
    #
    # This represents the estimated population seeking
    # formal care and will later be used as the offset
    # in the malaria incidence model.
    # ------------------------------------------------------
    
    population_seeking_care = mean(
      population_seeking_care,
      na.rm = TRUE
    ),
    
    log_population_seeking_care = log(
      population_seeking_care
    ),
    
    # ------------------------------------------------------
    # Environmental variables
    # ------------------------------------------------------
    
    rainfall_mm = sum(
      rainfall_mm,
      na.rm = TRUE
    ),
    
    temperature_c = mean(
      temperature_c,
      na.rm = TRUE
    ),
    
    relative_humidity = mean(
      relative_humidity,
      na.rm = TRUE
    ),
    
    ndvi = mean(
      ndvi,
      na.rm = TRUE
    ),
    
    barren_prop = mean(
      barren_prop,
      na.rm = TRUE
    ),
    
    cropland_prop = mean(
      cropland_prop,
      na.rm = TRUE
    ),
    
    forest_prop = mean(
      forest_prop,
      na.rm = TRUE
    ),
    
    grassland_prop = mean(
      grassland_prop,
      na.rm = TRUE
    ),
    
    shrub_savanna_prop = mean(
      shrub_savanna_prop,
      na.rm = TRUE
    ),
    
    urban_prop = mean(
      urban_prop,
      na.rm = TRUE
    ),
    
    water_prop = mean(
      water_prop,
      na.rm = TRUE
    ),
    
    wetland_prop = mean(
      wetland_prop,
      na.rm = TRUE
    ),
    
    # ------------------------------------------------------
    # DHS health-seeking behaviour
    #
    # Retained in the dataset for documentation/checking.
    # The modelling use will be through the adjusted
    # population rather than as a direct biological
    # predictor.
    # ------------------------------------------------------
    
    health_seeking_2022 = first(
      health_seeking_2022
    ),
    
    # ------------------------------------------------------
    # MAP malaria prevalence
    #
    # Population-weighted annual PfPR derived from MAP
    # raster data and WorldPop population weights.
    # The same annual county value is retained within
    # each quarter of that year.
    # ------------------------------------------------------
    
    malaria_prevalence_percent = first(
      malaria_prevalence_percent
    ),
    
    malaria_prevalence = first(
      malaria_prevalence
    ),
    
    .groups = "drop"
  ) %>%
  arrange(
    county,
    year,
    quarter
  )

# ----------------------------------------------------------
# Prepare quarterly vector data
# ----------------------------------------------------------

vector_quarterly <- vector_clean %>%
  mutate(
    quarter = lubridate::quarter(
      date
    ),
    
    year_quarter = paste0(
      year,
      "_Q",
      quarter
    )
  ) %>%
  group_by(
    county,
    year,
    quarter,
    year_quarter
  ) %>%
  summarise(
    vector_records_or_collections = sum(
      vector_records_or_collections,
      na.rm = TRUE
    ),
    
    female_anopheles = sum(
      female_anopheles,
      na.rm = TRUE
    ),
    
    total_anopheles = sum(
      total_anopheles,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) %>%
  arrange(
    county,
    year,
    quarter
  )


# ----------------------------------------------------------
# Full join quarterly data
# ----------------------------------------------------------

merge_full_quarterly <- case_environment_quarterly %>%
  full_join(
    vector_quarterly,
    by = c(
      "county",
      "year",
      "quarter",
      "year_quarter"
    )
  ) %>%
  mutate(
    has_case_data = if_else(
      is.na(malaria_cases),
      0,
      1
    ),
    
    has_vector_data = if_else(
      is.na(vector_records_or_collections),
      0,
      1
    )
  ) %>%
  arrange(
    county,
    year,
    quarter
  )


# ----------------------------------------------------------
# Check quarterly merged dataset
# ----------------------------------------------------------

merge_full_quarterly_check <- merge_full_quarterly %>%
  summarise(
    rows = n(),
    
    counties = n_distinct(
      county
    ),
    
    first_year = min(
      year,
      na.rm = TRUE
    ),
    
    last_year = max(
      year,
      na.rm = TRUE
    ),
    
    quarters = n_distinct(
      year_quarter
    ),
    
    quarters_with_case_data = sum(
      has_case_data == 1
    ),
    
    quarters_without_case_data = sum(
      has_case_data == 0
    ),
    
    quarters_with_vector_data = sum(
      has_vector_data == 1
    ),
    
    quarters_without_vector_data = sum(
      has_vector_data == 0
    ),
    
    missing_humidity = sum(
      is.na(relative_humidity)
    ),
    
    missing_health_seeking = sum(
      is.na(health_seeking_2022)
    ),
    
    missing_population_seeking_care = sum(
      is.na(population_seeking_care)
    ),
    
    missing_log_population_seeking_care = sum(
      is.na(log_population_seeking_care)
    ),
    
    missing_prevalence = sum(
      is.na(malaria_prevalence)
    ),
    
    missing_female_anopheles = sum(
      is.na(female_anopheles)
    ),
    
    missing_total_anopheles = sum(
      is.na(total_anopheles)
    )
  )


as.data.frame(
  merge_full_quarterly_check
)


glimpse(
  merge_full_quarterly
)



# ==========================================================
# STEP 23: Strategy 3 - Full join by county-year
# ==========================================================

case_environment_yearly <- monthly_case_environment_data %>%
  group_by(
    county,
    year
  ) %>%
  summarise(
    malaria_cases = sum(
      malaria_cases,
      na.rm = TRUE
    ),
    
    # ------------------------------------------------------
    # Original total population
    # ------------------------------------------------------
    
    population = mean(
      population,
      na.rm = TRUE
    ),
    
    incidence_per_1000 =
      (malaria_cases / population) * 1000,
    
    log_population = log(
      population
    ),
    
    # ------------------------------------------------------
    # Health-seeking-adjusted population
    # ------------------------------------------------------
    
    population_seeking_care = mean(
      population_seeking_care,
      na.rm = TRUE
    ),
    
    log_population_seeking_care = log(
      population_seeking_care
    ),
    
    # ------------------------------------------------------
    # Environmental variables
    # ------------------------------------------------------
    
    rainfall_mm = sum(
      rainfall_mm,
      na.rm = TRUE
    ),
    
    temperature_c = mean(
      temperature_c,
      na.rm = TRUE
    ),
    
    relative_humidity = mean(
      relative_humidity,
      na.rm = TRUE
    ),
    
    ndvi = mean(
      ndvi,
      na.rm = TRUE
    ),
    
    barren_prop = mean(
      barren_prop,
      na.rm = TRUE
    ),
    
    cropland_prop = mean(
      cropland_prop,
      na.rm = TRUE
    ),
    
    forest_prop = mean(
      forest_prop,
      na.rm = TRUE
    ),
    
    grassland_prop = mean(
      grassland_prop,
      na.rm = TRUE
    ),
    
    shrub_savanna_prop = mean(
      shrub_savanna_prop,
      na.rm = TRUE
    ),
    
    urban_prop = mean(
      urban_prop,
      na.rm = TRUE
    ),
    
    water_prop = mean(
      water_prop,
      na.rm = TRUE
    ),
    
    wetland_prop = mean(
      wetland_prop,
      na.rm = TRUE
    ),
    
    # ------------------------------------------------------
    # DHS health-seeking behaviour
    #
    # Retained for documentation/checking.
    # ------------------------------------------------------
    
    health_seeking_2022 = first(
      health_seeking_2022
    ),
    
    # ------------------------------------------------------
    # MAP malaria prevalence
    #
    # Population-weighted annual PfPR derived from MAP
    # raster data and WorldPop population weights.
    # The same county-year value is retained in the
    # yearly dataset.
    # ------------------------------------------------------
    
    malaria_prevalence_percent = first(
      malaria_prevalence_percent
    ),
    
    malaria_prevalence = first(
      malaria_prevalence
    ),
    
    .groups = "drop"
  ) %>%
  arrange(
    county,
    year
  )


# ----------------------------------------------------------
# Prepare yearly vector data
# ----------------------------------------------------------

vector_yearly <- vector_clean %>%
  group_by(
    county,
    year
  ) %>%
  summarise(
    vector_records_or_collections = sum(
      vector_records_or_collections,
      na.rm = TRUE
    ),
    
    female_anopheles = sum(
      female_anopheles,
      na.rm = TRUE
    ),
    
    total_anopheles = sum(
      total_anopheles,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) %>%
  arrange(
    county,
    year
  )


# ----------------------------------------------------------
# Full join yearly data
# ----------------------------------------------------------

merge_full_yearly <- case_environment_yearly %>%
  full_join(
    vector_yearly,
    by = c(
      "county",
      "year"
    )
  ) %>%
  mutate(
    has_case_data = if_else(
      is.na(malaria_cases),
      0,
      1
    ),
    
    has_vector_data = if_else(
      is.na(vector_records_or_collections),
      0,
      1
    )
  ) %>%
  arrange(
    county,
    year
  )


# ----------------------------------------------------------
# Check yearly merged dataset
# ----------------------------------------------------------

merge_full_yearly_check <- merge_full_yearly %>%
  summarise(
    rows = n(),
    
    counties = n_distinct(
      county
    ),
    
    first_year = min(
      year,
      na.rm = TRUE
    ),
    
    last_year = max(
      year,
      na.rm = TRUE
    ),
    
    years_with_case_data = sum(
      has_case_data == 1
    ),
    
    years_without_case_data = sum(
      has_case_data == 0
    ),
    
    years_with_vector_data = sum(
      has_vector_data == 1
    ),
    
    years_without_vector_data = sum(
      has_vector_data == 0
    ),
    
    missing_humidity = sum(
      is.na(relative_humidity)
    ),
    
    missing_health_seeking = sum(
      is.na(health_seeking_2022)
    ),
    
    missing_population_seeking_care = sum(
      is.na(population_seeking_care)
    ),
    
    missing_log_population_seeking_care = sum(
      is.na(log_population_seeking_care)
    ),
    
    missing_prevalence = sum(
      is.na(malaria_prevalence)
    ),
    
    missing_female_anopheles = sum(
      is.na(female_anopheles)
    ),
    
    missing_total_anopheles = sum(
      is.na(total_anopheles)
    )
  )


as.data.frame(
  merge_full_yearly_check
)


glimpse(
  merge_full_yearly
)



# ==========================================================
# STEP 24: Strategy 4 - Outer join by county-month
# ==========================================================

merge_outer_monthly <- monthly_case_environment_data %>%
  full_join(
    vector_clean,
    by = c(
      "county",
      "date",
      "year",
      "month"
    )
  ) %>%
  mutate(
    has_case_data = if_else(
      is.na(malaria_cases),
      0,
      1
    ),
    
    has_vector_data = if_else(
      is.na(vector_records_or_collections),
      0,
      1
    )
  ) %>%
  arrange(
    county,
    date
  )


# ----------------------------------------------------------
# Check outer monthly merged dataset
# ----------------------------------------------------------

merge_outer_monthly_check <- merge_outer_monthly %>%
  summarise(
    rows = n(),
    
    counties = n_distinct(
      county
    ),
    
    first_date = min(
      date,
      na.rm = TRUE
    ),
    
    last_date = max(
      date,
      na.rm = TRUE
    ),
    
    months_with_case_data = sum(
      has_case_data == 1
    ),
    
    months_without_case_data = sum(
      has_case_data == 0
    ),
    
    months_with_vector_data = sum(
      has_vector_data == 1
    ),
    
    months_without_vector_data = sum(
      has_vector_data == 0
    ),
    
    missing_humidity = sum(
      is.na(relative_humidity)
    ),
    
    missing_health_seeking = sum(
      is.na(health_seeking_2022)
    ),
    
    missing_population_seeking_care = sum(
      is.na(population_seeking_care)
    ),
    
    missing_log_population_seeking_care = sum(
      is.na(log_population_seeking_care)
    ),
    
    missing_prevalence = sum(
      is.na(malaria_prevalence)
    ),
    
    missing_female_anopheles = sum(
      is.na(female_anopheles)
    ),
    
    missing_total_anopheles = sum(
      is.na(total_anopheles)
    )
  )


merge_outer_monthly_check


glimpse(
  merge_outer_monthly
)



# ==========================================================
# STEP 25: Save final merged datasets
# ==========================================================

dir.create(
  "02_clean_data/merged",
  showWarnings = FALSE,
  recursive = TRUE
)


# ----------------------------------------------------------
# Save base monthly malaria-environment dataset
# ----------------------------------------------------------

write_csv(
  monthly_case_environment_data,
  "02_clean_data/merged/monthly_case_environment_base_2016_2025.csv"
)


# ----------------------------------------------------------
# Save Strategy 1: Inner join monthly
# ----------------------------------------------------------

write_csv(
  merge_inner_monthly,
  "02_clean_data/merged/strategy1_inner_join_monthly_2016_2025.csv"
)


# ----------------------------------------------------------
# Save Strategy 2: Full join quarterly
# ----------------------------------------------------------

write_csv(
  merge_full_quarterly,
  "02_clean_data/merged/strategy2_full_join_quarterly_2016_2025.csv"
)


# ----------------------------------------------------------
# Save Strategy 3: Full join yearly
# ----------------------------------------------------------

write_csv(
  merge_full_yearly,
  "02_clean_data/merged/strategy3_full_join_yearly_2016_2025.csv"
)


# ----------------------------------------------------------
# Save Strategy 4: Outer join monthly
# ----------------------------------------------------------

write_csv(
  merge_outer_monthly,
  "02_clean_data/merged/strategy4_outer_join_monthly_2016_2025.csv"
)


# ----------------------------------------------------------
# Confirm that all merged files were saved
# ----------------------------------------------------------

saved_merged_files <- tibble(
  dataset = c(
    "monthly_base",
    "inner_monthly",
    "full_quarterly",
    "full_yearly",
    "outer_monthly"
  ),
  
  file = c(
    "02_clean_data/merged/monthly_case_environment_base_2016_2025.csv",
    "02_clean_data/merged/strategy1_inner_join_monthly_2016_2025.csv",
    "02_clean_data/merged/strategy2_full_join_quarterly_2016_2025.csv",
    "02_clean_data/merged/strategy3_full_join_yearly_2016_2025.csv",
    "02_clean_data/merged/strategy4_outer_join_monthly_2016_2025.csv"
  ),
  
  exists = file.exists(file)
)


saved_merged_files