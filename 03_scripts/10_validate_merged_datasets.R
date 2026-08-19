# ==========================================================
# 10_validate_merged_datasets.R
# Purpose: Validate final merged datasets before modelling
# ==========================================================

rm(list = ls())

setwd("~/Malaria_Project")

library(readr)
library(dplyr)
library(tidyr)
library(lubridate)


# ==========================================================
# STEP 1: Define merged dataset paths
# ==========================================================

base_file <-
  "02_clean_data/merged/monthly_case_environment_base_2016_2025.csv"

strategy1_file <-
  "02_clean_data/merged/strategy1_inner_join_monthly_2016_2025.csv"

strategy2_file <-
  "02_clean_data/merged/strategy2_full_join_quarterly_2016_2025.csv"

strategy3_file <-
  "02_clean_data/merged/strategy3_full_join_yearly_2016_2025.csv"

strategy4_file <-
  "02_clean_data/merged/strategy4_outer_join_monthly_2016_2025.csv"


merged_files_check <- tibble(
  dataset = c(
    "monthly_base",
    "strategy1_inner_monthly",
    "strategy2_full_quarterly",
    "strategy3_full_yearly",
    "strategy4_outer_monthly"
  ),
  
  file = c(
    base_file,
    strategy1_file,
    strategy2_file,
    strategy3_file,
    strategy4_file
  ),
  
  exists = file.exists(file)
)

merged_files_check

# ==========================================================
# STEP 2: Read all merged datasets
# ==========================================================

monthly_base <- read_csv(
  base_file,
  show_col_types = FALSE
)

strategy1_inner_monthly <- read_csv(
  strategy1_file,
  show_col_types = FALSE
)

strategy2_full_quarterly <- read_csv(
  strategy2_file,
  show_col_types = FALSE
)

strategy3_full_yearly <- read_csv(
  strategy3_file,
  show_col_types = FALSE
)

strategy4_outer_monthly <- read_csv(
  strategy4_file,
  show_col_types = FALSE
)


# ==========================================================
# STEP 2B: Compare rows and columns
# ==========================================================

merged_dataset_shapes <- tibble(
  dataset = c(
    "monthly_base",
    "strategy1_inner_monthly",
    "strategy2_full_quarterly",
    "strategy3_full_yearly",
    "strategy4_outer_monthly"
  ),
  
  rows = c(
    nrow(monthly_base),
    nrow(strategy1_inner_monthly),
    nrow(strategy2_full_quarterly),
    nrow(strategy3_full_yearly),
    nrow(strategy4_outer_monthly)
  ),
  
  columns = c(
    ncol(monthly_base),
    ncol(strategy1_inner_monthly),
    ncol(strategy2_full_quarterly),
    ncol(strategy3_full_yearly),
    ncol(strategy4_outer_monthly)
  )
)

merged_dataset_shapes

# ==========================================================
# STEP 3: Check county and time coverage
# ==========================================================

coverage_check <- tibble(
  dataset = c(
    "monthly_base",
    "strategy1_inner_monthly",
    "strategy2_full_quarterly",
    "strategy3_full_yearly",
    "strategy4_outer_monthly"
  ),
  
  counties = c(
    n_distinct(monthly_base$county),
    n_distinct(strategy1_inner_monthly$county),
    n_distinct(strategy2_full_quarterly$county),
    n_distinct(strategy3_full_yearly$county),
    n_distinct(strategy4_outer_monthly$county)
  ),
  
  first_year = c(
    min(monthly_base$year, na.rm = TRUE),
    min(strategy1_inner_monthly$year, na.rm = TRUE),
    min(strategy2_full_quarterly$year, na.rm = TRUE),
    min(strategy3_full_yearly$year, na.rm = TRUE),
    min(strategy4_outer_monthly$year, na.rm = TRUE)
  ),
  
  last_year = c(
    max(monthly_base$year, na.rm = TRUE),
    max(strategy1_inner_monthly$year, na.rm = TRUE),
    max(strategy2_full_quarterly$year, na.rm = TRUE),
    max(strategy3_full_yearly$year, na.rm = TRUE),
    max(strategy4_outer_monthly$year, na.rm = TRUE)
  )
)

coverage_check

# ==========================================================
# STEP 3B: Check county names
# ==========================================================

county_name_check <- list(
  monthly_base = sort(unique(monthly_base$county)),
  strategy1_inner_monthly = sort(unique(strategy1_inner_monthly$county)),
  strategy2_full_quarterly = sort(unique(strategy2_full_quarterly$county)),
  strategy3_full_yearly = sort(unique(strategy3_full_yearly$county)),
  strategy4_outer_monthly = sort(unique(strategy4_outer_monthly$county))
)

county_name_check


# ==========================================================
# STEP 4: Check presence of updated modelling variables
# ==========================================================

new_variable_check <- tibble(
  dataset = c(
    "monthly_base",
    "strategy1_inner_monthly",
    "strategy2_full_quarterly",
    "strategy3_full_yearly",
    "strategy4_outer_monthly"
  ),
  
  has_health_seeking = c(
    "health_seeking_2022" %in% names(monthly_base),
    "health_seeking_2022" %in% names(strategy1_inner_monthly),
    "health_seeking_2022" %in% names(strategy2_full_quarterly),
    "health_seeking_2022" %in% names(strategy3_full_yearly),
    "health_seeking_2022" %in% names(strategy4_outer_monthly)
  ),
  
  has_population_seeking_care = c(
    "population_seeking_care" %in% names(monthly_base),
    "population_seeking_care" %in% names(strategy1_inner_monthly),
    "population_seeking_care" %in% names(strategy2_full_quarterly),
    "population_seeking_care" %in% names(strategy3_full_yearly),
    "population_seeking_care" %in% names(strategy4_outer_monthly)
  ),
  
  has_log_population_seeking_care = c(
    "log_population_seeking_care" %in% names(monthly_base),
    "log_population_seeking_care" %in% names(strategy1_inner_monthly),
    "log_population_seeking_care" %in% names(strategy2_full_quarterly),
    "log_population_seeking_care" %in% names(strategy3_full_yearly),
    "log_population_seeking_care" %in% names(strategy4_outer_monthly)
  ),
  
  has_prevalence = c(
    "malaria_prevalence" %in% names(monthly_base),
    "malaria_prevalence" %in% names(strategy1_inner_monthly),
    "malaria_prevalence" %in% names(strategy2_full_quarterly),
    "malaria_prevalence" %in% names(strategy3_full_yearly),
    "malaria_prevalence" %in% names(strategy4_outer_monthly)
  )
)

new_variable_check

# ==========================================================
# STEP 4B: Preview updated covariates
# ==========================================================

monthly_base %>%
  select(
    county,
    year,
    health_seeking_2022,
    population_seeking_care,
    log_population_seeking_care,
    malaria_prevalence
  ) %>%
  distinct() %>%
  arrange(
    county,
    year
  ) %>%
  head(30)

# ==========================================================
# STEP 4C: Verify corrected health-seeking values by county
# ==========================================================

health_seeking_merged_check <- monthly_base %>%
  select(
    county,
    health_seeking_2022
  ) %>%
  distinct() %>%
  arrange(
    county
  )

health_seeking_merged_check

# ==========================================================
# STEP 5: Check total missing values in merged datasets
# ==========================================================

merged_missing_summary <- tibble(
  dataset = c(
    "monthly_base",
    "strategy1_inner_monthly",
    "strategy2_full_quarterly",
    "strategy3_full_yearly",
    "strategy4_outer_monthly"
  ),
  
  total_missing_values = c(
    sum(is.na(monthly_base)),
    sum(is.na(strategy1_inner_monthly)),
    sum(is.na(strategy2_full_quarterly)),
    sum(is.na(strategy3_full_yearly)),
    sum(is.na(strategy4_outer_monthly))
  )
)

merged_missing_summary

# ==========================================================
# STEP 5B: Check missing values in key modelling variables
# ==========================================================

key_missing_check <- tibble(
  dataset = c(
    "monthly_base",
    "strategy1_inner_monthly",
    "strategy2_full_quarterly",
    "strategy3_full_yearly",
    "strategy4_outer_monthly"
  ),
  
  missing_cases = c(
    sum(is.na(monthly_base$malaria_cases)),
    sum(is.na(strategy1_inner_monthly$malaria_cases)),
    sum(is.na(strategy2_full_quarterly$malaria_cases)),
    sum(is.na(strategy3_full_yearly$malaria_cases)),
    sum(is.na(strategy4_outer_monthly$malaria_cases))
  ),
  
  missing_population = c(
    sum(is.na(monthly_base$population)),
    sum(is.na(strategy1_inner_monthly$population)),
    sum(is.na(strategy2_full_quarterly$population)),
    sum(is.na(strategy3_full_yearly$population)),
    sum(is.na(strategy4_outer_monthly$population))
  ),
  
  missing_rainfall = c(
    sum(is.na(monthly_base$rainfall_mm)),
    sum(is.na(strategy1_inner_monthly$rainfall_mm)),
    sum(is.na(strategy2_full_quarterly$rainfall_mm)),
    sum(is.na(strategy3_full_yearly$rainfall_mm)),
    sum(is.na(strategy4_outer_monthly$rainfall_mm))
  ),
  
  missing_temperature = c(
    sum(is.na(monthly_base$temperature_c)),
    sum(is.na(strategy1_inner_monthly$temperature_c)),
    sum(is.na(strategy2_full_quarterly$temperature_c)),
    sum(is.na(strategy3_full_yearly$temperature_c)),
    sum(is.na(strategy4_outer_monthly$temperature_c))
  ),
  
  missing_humidity = c(
    sum(is.na(monthly_base$relative_humidity)),
    sum(is.na(strategy1_inner_monthly$relative_humidity)),
    sum(is.na(strategy2_full_quarterly$relative_humidity)),
    sum(is.na(strategy3_full_yearly$relative_humidity)),
    sum(is.na(strategy4_outer_monthly$relative_humidity))
  ),
  
  missing_ndvi = c(
    sum(is.na(monthly_base$ndvi)),
    sum(is.na(strategy1_inner_monthly$ndvi)),
    sum(is.na(strategy2_full_quarterly$ndvi)),
    sum(is.na(strategy3_full_yearly$ndvi)),
    sum(is.na(strategy4_outer_monthly$ndvi))
  ),
  
  missing_health_seeking = c(
    sum(is.na(monthly_base$health_seeking_2022)),
    sum(is.na(strategy1_inner_monthly$health_seeking_2022)),
    sum(is.na(strategy2_full_quarterly$health_seeking_2022)),
    sum(is.na(strategy3_full_yearly$health_seeking_2022)),
    sum(is.na(strategy4_outer_monthly$health_seeking_2022))
  ),
  
  missing_population_seeking_care = c(
    sum(is.na(monthly_base$population_seeking_care)),
    sum(is.na(strategy1_inner_monthly$population_seeking_care)),
    sum(is.na(strategy2_full_quarterly$population_seeking_care)),
    sum(is.na(strategy3_full_yearly$population_seeking_care)),
    sum(is.na(strategy4_outer_monthly$population_seeking_care))
  ),
  
  missing_log_population_seeking_care = c(
    sum(is.na(monthly_base$log_population_seeking_care)),
    sum(is.na(strategy1_inner_monthly$log_population_seeking_care)),
    sum(is.na(strategy2_full_quarterly$log_population_seeking_care)),
    sum(is.na(strategy3_full_yearly$log_population_seeking_care)),
    sum(is.na(strategy4_outer_monthly$log_population_seeking_care))
  ),
  
  missing_prevalence = c(
    sum(is.na(monthly_base$malaria_prevalence)),
    sum(is.na(strategy1_inner_monthly$malaria_prevalence)),
    sum(is.na(strategy2_full_quarterly$malaria_prevalence)),
    sum(is.na(strategy3_full_yearly$malaria_prevalence)),
    sum(is.na(strategy4_outer_monthly$malaria_prevalence))
  )
)

key_missing_check

# ==========================================================
# STEP 6: Check duplicate records in merged datasets
# ==========================================================

monthly_base_duplicates <- monthly_base %>%
  count(
    county,
    date
  ) %>%
  filter(
    n > 1
  )


strategy1_duplicates <- strategy1_inner_monthly %>%
  count(
    county,
    date
  ) %>%
  filter(
    n > 1
  )


strategy2_duplicates <- strategy2_full_quarterly %>%
  count(
    county,
    year,
    quarter
  ) %>%
  filter(
    n > 1
  )


strategy3_duplicates <- strategy3_full_yearly %>%
  count(
    county,
    year
  ) %>%
  filter(
    n > 1
  )


strategy4_duplicates <- strategy4_outer_monthly %>%
  count(
    county,
    date
  ) %>%
  filter(
    n > 1
  )


duplicate_summary <- tibble(
  dataset = c(
    "monthly_base",
    "strategy1_inner_monthly",
    "strategy2_full_quarterly",
    "strategy3_full_yearly",
    "strategy4_outer_monthly"
  ),
  
  duplicate_groups = c(
    nrow(monthly_base_duplicates),
    nrow(strategy1_duplicates),
    nrow(strategy2_duplicates),
    nrow(strategy3_duplicates),
    nrow(strategy4_duplicates)
  )
)

duplicate_summary

# ==========================================================
# STEP 6B: Inspect duplicates if any are found
# ==========================================================

monthly_base_duplicates
strategy1_duplicates
strategy2_duplicates
strategy3_duplicates
strategy4_duplicates


# ==========================================================
# STEP 7: Validate malaria cases, population, incidence,
#         and log population
# ==========================================================

outcome_population_check <- tibble(
  dataset = c(
    "monthly_base",
    "strategy1_inner_monthly",
    "strategy2_full_quarterly",
    "strategy3_full_yearly",
    "strategy4_outer_monthly"
  ),
  
  min_cases = c(
    min(monthly_base$malaria_cases, na.rm = TRUE),
    min(strategy1_inner_monthly$malaria_cases, na.rm = TRUE),
    min(strategy2_full_quarterly$malaria_cases, na.rm = TRUE),
    min(strategy3_full_yearly$malaria_cases, na.rm = TRUE),
    min(strategy4_outer_monthly$malaria_cases, na.rm = TRUE)
  ),
  
  max_cases = c(
    max(monthly_base$malaria_cases, na.rm = TRUE),
    max(strategy1_inner_monthly$malaria_cases, na.rm = TRUE),
    max(strategy2_full_quarterly$malaria_cases, na.rm = TRUE),
    max(strategy3_full_yearly$malaria_cases, na.rm = TRUE),
    max(strategy4_outer_monthly$malaria_cases, na.rm = TRUE)
  ),
  
  negative_cases = c(
    sum(monthly_base$malaria_cases < 0, na.rm = TRUE),
    sum(strategy1_inner_monthly$malaria_cases < 0, na.rm = TRUE),
    sum(strategy2_full_quarterly$malaria_cases < 0, na.rm = TRUE),
    sum(strategy3_full_yearly$malaria_cases < 0, na.rm = TRUE),
    sum(strategy4_outer_monthly$malaria_cases < 0, na.rm = TRUE)
  ),
  
  zero_cases = c(
    sum(monthly_base$malaria_cases == 0, na.rm = TRUE),
    sum(strategy1_inner_monthly$malaria_cases == 0, na.rm = TRUE),
    sum(strategy2_full_quarterly$malaria_cases == 0, na.rm = TRUE),
    sum(strategy3_full_yearly$malaria_cases == 0, na.rm = TRUE),
    sum(strategy4_outer_monthly$malaria_cases == 0, na.rm = TRUE)
  ),
  
  min_population = c(
    min(monthly_base$population, na.rm = TRUE),
    min(strategy1_inner_monthly$population, na.rm = TRUE),
    min(strategy2_full_quarterly$population, na.rm = TRUE),
    min(strategy3_full_yearly$population, na.rm = TRUE),
    min(strategy4_outer_monthly$population, na.rm = TRUE)
  ),
  
  max_population = c(
    max(monthly_base$population, na.rm = TRUE),
    max(strategy1_inner_monthly$population, na.rm = TRUE),
    max(strategy2_full_quarterly$population, na.rm = TRUE),
    max(strategy3_full_yearly$population, na.rm = TRUE),
    max(strategy4_outer_monthly$population, na.rm = TRUE)
  ),
  
  nonpositive_population = c(
    sum(monthly_base$population <= 0, na.rm = TRUE),
    sum(strategy1_inner_monthly$population <= 0, na.rm = TRUE),
    sum(strategy2_full_quarterly$population <= 0, na.rm = TRUE),
    sum(strategy3_full_yearly$population <= 0, na.rm = TRUE),
    sum(strategy4_outer_monthly$population <= 0, na.rm = TRUE)
  ),
  
  min_incidence = c(
    min(monthly_base$incidence_per_1000, na.rm = TRUE),
    min(strategy1_inner_monthly$incidence_per_1000, na.rm = TRUE),
    min(strategy2_full_quarterly$incidence_per_1000, na.rm = TRUE),
    min(strategy3_full_yearly$incidence_per_1000, na.rm = TRUE),
    min(strategy4_outer_monthly$incidence_per_1000, na.rm = TRUE)
  ),
  
  max_incidence = c(
    max(monthly_base$incidence_per_1000, na.rm = TRUE),
    max(strategy1_inner_monthly$incidence_per_1000, na.rm = TRUE),
    max(strategy2_full_quarterly$incidence_per_1000, na.rm = TRUE),
    max(strategy3_full_yearly$incidence_per_1000, na.rm = TRUE),
    max(strategy4_outer_monthly$incidence_per_1000, na.rm = TRUE)
  ),
  
  negative_incidence = c(
    sum(monthly_base$incidence_per_1000 < 0, na.rm = TRUE),
    sum(strategy1_inner_monthly$incidence_per_1000 < 0, na.rm = TRUE),
    sum(strategy2_full_quarterly$incidence_per_1000 < 0, na.rm = TRUE),
    sum(strategy3_full_yearly$incidence_per_1000 < 0, na.rm = TRUE),
    sum(strategy4_outer_monthly$incidence_per_1000 < 0, na.rm = TRUE)
  ),
  
  nonfinite_log_population = c(
    sum(!is.finite(monthly_base$log_population)),
    sum(!is.finite(strategy1_inner_monthly$log_population)),
    sum(!is.finite(strategy2_full_quarterly$log_population)),
    sum(!is.finite(strategy3_full_yearly$log_population)),
    sum(!is.finite(strategy4_outer_monthly$log_population))
  )
)

outcome_population_check


# ==========================================================
# STEP 7B: Confirm incidence calculation
# ==========================================================

incidence_consistency_check <- monthly_base %>%
  mutate(
    incidence_recalculated =
      (malaria_cases / population) * 1000,
    
    incidence_difference =
      incidence_per_1000 - incidence_recalculated
  ) %>%
  summarise(
    max_absolute_difference = max(
      abs(incidence_difference),
      na.rm = TRUE
    )
  )

incidence_consistency_check

# ==========================================================
# STEP 8: Validate environmental covariates
# ==========================================================

environment_check <- tibble(
  variable = c(
    "rainfall_mm",
    "temperature_c",
    "relative_humidity",
    "ndvi"
  ),
  
  min_value = c(
    min(monthly_base$rainfall_mm, na.rm = TRUE),
    min(monthly_base$temperature_c, na.rm = TRUE),
    min(monthly_base$relative_humidity, na.rm = TRUE),
    min(monthly_base$ndvi, na.rm = TRUE)
  ),
  
  max_value = c(
    max(monthly_base$rainfall_mm, na.rm = TRUE),
    max(monthly_base$temperature_c, na.rm = TRUE),
    max(monthly_base$relative_humidity, na.rm = TRUE),
    max(monthly_base$ndvi, na.rm = TRUE)
  ),
  
  mean_value = c(
    mean(monthly_base$rainfall_mm, na.rm = TRUE),
    mean(monthly_base$temperature_c, na.rm = TRUE),
    mean(monthly_base$relative_humidity, na.rm = TRUE),
    mean(monthly_base$ndvi, na.rm = TRUE)
  ),
  
  missing_values = c(
    sum(is.na(monthly_base$rainfall_mm)),
    sum(is.na(monthly_base$temperature_c)),
    sum(is.na(monthly_base$relative_humidity)),
    sum(is.na(monthly_base$ndvi))
  )
)

environment_check


# Check land-cover proportions
landcover_check <- monthly_base %>%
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
    min_total = min(
      total_landcover_prop,
      na.rm = TRUE
    ),
    
    max_total = max(
      total_landcover_prop,
      na.rm = TRUE
    ),
    
    mean_total = mean(
      total_landcover_prop,
      na.rm = TRUE
    ),
    
    missing_total = sum(
      is.na(total_landcover_prop)
    )
  )

landcover_check


# ==========================================================
# STEP 9: Check vector-data availability and sparsity
# ==========================================================

vector_data_check <- tibble(
  dataset = c(
    "strategy1_inner_monthly",
    "strategy2_full_quarterly",
    "strategy3_full_yearly",
    "strategy4_outer_monthly"
  ),
  
  rows = c(
    nrow(strategy1_inner_monthly),
    nrow(strategy2_full_quarterly),
    nrow(strategy3_full_yearly),
    nrow(strategy4_outer_monthly)
  ),
  
  rows_with_vector_data = c(
    sum(
      !is.na(strategy1_inner_monthly$vector_records_or_collections)
    ),
    
    sum(
      !is.na(strategy2_full_quarterly$vector_records_or_collections)
    ),
    
    sum(
      !is.na(strategy3_full_yearly$vector_records_or_collections)
    ),
    
    sum(
      !is.na(strategy4_outer_monthly$vector_records_or_collections)
    )
  ),
  
  rows_without_vector_data = c(
    sum(
      is.na(strategy1_inner_monthly$vector_records_or_collections)
    ),
    
    sum(
      is.na(strategy2_full_quarterly$vector_records_or_collections)
    ),
    
    sum(
      is.na(strategy3_full_yearly$vector_records_or_collections)
    ),
    
    sum(
      is.na(strategy4_outer_monthly$vector_records_or_collections)
    )
  )
) %>%
  mutate(
    percent_with_vector_data =
      (rows_with_vector_data / rows) * 100
  )

vector_data_check


# ==========================================================
# STEP 9B: Check vector counts
# ==========================================================

vector_count_check <- tibble(
  dataset = c(
    "strategy1_inner_monthly",
    "strategy2_full_quarterly",
    "strategy3_full_yearly",
    "strategy4_outer_monthly"
  ),
  
  min_female_anopheles = c(
    min(
      strategy1_inner_monthly$female_anopheles,
      na.rm = TRUE
    ),
    
    min(
      strategy2_full_quarterly$female_anopheles,
      na.rm = TRUE
    ),
    
    min(
      strategy3_full_yearly$female_anopheles,
      na.rm = TRUE
    ),
    
    min(
      strategy4_outer_monthly$female_anopheles,
      na.rm = TRUE
    )
  ),
  
  max_female_anopheles = c(
    max(
      strategy1_inner_monthly$female_anopheles,
      na.rm = TRUE
    ),
    
    max(
      strategy2_full_quarterly$female_anopheles,
      na.rm = TRUE
    ),
    
    max(
      strategy3_full_yearly$female_anopheles,
      na.rm = TRUE
    ),
    
    max(
      strategy4_outer_monthly$female_anopheles,
      na.rm = TRUE
    )
  ),
  
  min_total_anopheles = c(
    min(
      strategy1_inner_monthly$total_anopheles,
      na.rm = TRUE
    ),
    
    min(
      strategy2_full_quarterly$total_anopheles,
      na.rm = TRUE
    ),
    
    min(
      strategy3_full_yearly$total_anopheles,
      na.rm = TRUE
    ),
    
    min(
      strategy4_outer_monthly$total_anopheles,
      na.rm = TRUE
    )
  ),
  
  max_total_anopheles = c(
    max(
      strategy1_inner_monthly$total_anopheles,
      na.rm = TRUE
    ),
    
    max(
      strategy2_full_quarterly$total_anopheles,
      na.rm = TRUE
    ),
    
    max(
      strategy3_full_yearly$total_anopheles,
      na.rm = TRUE
    ),
    
    max(
      strategy4_outer_monthly$total_anopheles,
      na.rm = TRUE
    )
  )
)

vector_count_check


# ==========================================================
# STEP 10: Final validation summary
# ==========================================================

final_validation_summary <- tibble(
  
  check = c(
    "All five merged files exist",
    "All datasets contain study counties",
    "Time coverage reaches 2016-2025",
    "Health-seeking variable present",
    "Adjusted population variable present",
    "Adjusted population offset present",
    "Malaria prevalence variable present",
    "No missing malaria prevalence",
    "No missing health-seeking values",
    "No missing adjusted population values",
    "No duplicate records",
    "No negative malaria cases",
    "No non-positive population values",
    "Incidence calculation consistent"
  ),
  
  status = c(
    
    all(
      merged_files_check$exists
    ),
    
    all(
      coverage_check$counties > 0
    ),
    
    all(
      coverage_check$first_year <= 2016 &
        coverage_check$last_year >= 2025
    ),
    
    all(
      new_variable_check$has_health_seeking
    ),
    
    all(
      new_variable_check$has_population_seeking_care
    ),
    
    all(
      new_variable_check$has_log_population_seeking_care
    ),
    
    all(
      new_variable_check$has_prevalence
    ),
    
    all(
      key_missing_check$missing_prevalence == 0
    ),
    
    all(
      key_missing_check$missing_health_seeking == 0
    ),
    
    all(
      key_missing_check$missing_population_seeking_care == 0 &
        key_missing_check$missing_log_population_seeking_care == 0
    ),
    
    all(
      duplicate_summary$duplicate_groups == 0
    ),
    
    all(
      outcome_population_check$negative_cases == 0
    ),
    
    all(
      outcome_population_check$nonpositive_population == 0
    ),
    
    incidence_consistency_check$max_absolute_difference <
      1e-10
  )
)

final_validation_summary


# ==========================================================
# STEP 10B: Final dataset comparison
# ==========================================================

final_dataset_comparison <- merged_dataset_shapes %>%
  left_join(
    coverage_check,
    by = "dataset"
  )

final_dataset_comparison


# ==========================================================
# VALIDATION COMPLETE
# ==========================================================

cat(
  "\n============================================\n"
)

cat(
  "MERGED DATASET VALIDATION COMPLETE\n"
)

cat(
  "============================================\n"
)

print(
  final_validation_summary
)

cat(
  "\nVector-data availability:\n"
)

print(
  vector_data_check
)
