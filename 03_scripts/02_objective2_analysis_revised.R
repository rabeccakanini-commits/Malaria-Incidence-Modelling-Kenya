# ============================================================
# OBJECTIVE 2
# Effects of environmental and entomological factors
# on malaria incidence in selected counties in Kenya,
# 2016–2025
# ============================================================


# ============================================================
# PART A: PROJECT SETUP
# ============================================================

project_root <- path.expand("~/Malaria_Project")

# Use the user's personal R package library
.libPaths(
  unique(
    c(
      path.expand("~/R/library"),
      .libPaths()
    )
  )
)

# Packages required for the analysis
required_packages <- c(
  "tidyverse",
  "lubridate",
  "glmmTMB",
  "performance",
  "broom.mixed",
  "corrplot"
)

# Check whether the packages are installed
missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    quietly = TRUE,
    FUN.VALUE = logical(1)
  )
]

if (length(missing_packages) > 0) {
  stop(
    paste(
      "Install these packages first:",
      paste(missing_packages, collapse = ", ")
    )
  )
}

# Load packages once
library(tidyverse)
library(lubridate)
library(glmmTMB)
library(performance)
library(broom.mixed)
library(corrplot)

set.seed(2026)


# ============================================================
# DEFINE DATA AND RESULTS FOLDERS
# ============================================================

merged_folder <- file.path(
  project_root,
  "02_clean_data",
  "merged"
)

results_folder <- file.path(
  project_root,
  "04_results",
  "objective2_revised"
)


# ============================================================
# DEFINE INDIVIDUAL RESULTS FOLDERS
# ============================================================

data_checks_folder <- file.path(
  results_folder,
  "01_data_checks"
)

strategy_comparison_folder <- file.path(
  results_folder,
  "02_strategy_comparison"
)

lag_assessment_folder <- file.path(
  results_folder,
  "03_lag_assessment"
)

multicollinearity_folder <- file.path(
  results_folder,
  "04_multicollinearity"
)

environmental_models_folder <- file.path(
  results_folder,
  "05_environmental_models"
)

vector_models_folder <- file.path(
  results_folder,
  "06_vector_models"
)

validation_folder <- file.path(
  results_folder,
  "07_model_validation"
)

sensitivity_folder <- file.path(
  results_folder,
  "08_sensitivity_analysis"
)

diagnostics_folder <- file.path(
  results_folder,
  "09_model_diagnostics"
)

final_results_folder <- file.path(
  results_folder,
  "10_final_results"
)

plots_folder <- file.path(
  results_folder,
  "11_plots"
)


# ============================================================
# CREATE ALL RESULTS FOLDERS
# ============================================================

objective2_folders <- c(
  data_checks_folder,
  strategy_comparison_folder,
  lag_assessment_folder,
  multicollinearity_folder,
  environmental_models_folder,
  vector_models_folder,
  validation_folder,
  sensitivity_folder,
  diagnostics_folder,
  final_results_folder,
  plots_folder
)

invisible(
  lapply(
    objective2_folders,
    dir.create,
    recursive = TRUE,
    showWarnings = FALSE
  )
)

cat(
  "\nObjective 2 results folders created successfully.\n"
)
# ==========================================================
# PART B: LOAD THE DATASETS
# ===========================================================

monthly_environment <- readr::read_csv(
  file.path(
    merged_folder,
    "monthly_case_environment_base_2016_2025.csv"
  ),
  show_col_types = FALSE
)

strategy1 <- readr::read_csv(
  file.path(
    merged_folder,
    "strategy1_inner_join_monthly_2016_2025.csv"
  ),
  show_col_types = FALSE
)

strategy2 <- readr::read_csv(
  file.path(
    merged_folder,
    "strategy2_full_join_quarterly_2016_2025.csv"
  ),
  show_col_types = FALSE
)

strategy3 <- readr::read_csv(
  file.path(
    merged_folder,
    "strategy3_full_join_yearly_2016_2025.csv"
  ),
  show_col_types = FALSE
)

strategy4 <- readr::read_csv(
  file.path(
    merged_folder,
    "strategy4_outer_join_monthly_2016_2025.csv"
  ),
  show_col_types = FALSE
)


# ============================================================
# PART C: INITIAL DATASET CHECKS
# ============================================================

dataset_structure <- tibble::tibble(
  dataset = c(
    "Monthly environmental dataset",
    "Strategy 1: Monthly matched",
    "Strategy 2: Quarterly full panel",
    "Strategy 3: Annual full panel",
    "Strategy 4: Monthly full panel"
  ),
  
  rows = c(
    nrow(monthly_environment),
    nrow(strategy1),
    nrow(strategy2),
    nrow(strategy3),
    nrow(strategy4)
  ),
  
  columns = c(
    ncol(monthly_environment),
    ncol(strategy1),
    ncol(strategy2),
    ncol(strategy3),
    ncol(strategy4)
  ),
  
  counties = c(
    n_distinct(monthly_environment$county),
    n_distinct(strategy1$county),
    n_distinct(strategy2$county),
    n_distinct(strategy3$county),
    n_distinct(strategy4$county)
  )
)

print(
  dataset_structure,
  width = Inf
)

readr::write_csv(
  dataset_structure,
  file.path(
    data_checks_folder,
    "dataset_structure.csv"
  )
)


# ============================================================
# CHECK VARIABLE NAMES
# ============================================================

cat("\nMONTHLY ENVIRONMENTAL VARIABLES\n")
print(names(monthly_environment))

cat("\nSTRATEGY 1 VARIABLES\n")
print(names(strategy1))

cat("\nSTRATEGY 2 VARIABLES\n")
print(names(strategy2))

cat("\nSTRATEGY 3 VARIABLES\n")
print(names(strategy3))

cat("\nSTRATEGY 4 VARIABLES\n")
print(names(strategy4))


# ============================================================
# CHECK REQUIRED VARIABLES
# ============================================================

required_environment_variables <- c(
  "county",
  "malaria_cases",
  "population",
  "log_population",
  "health_seeking_2022",
  "population_seeking_care",
  "log_population_seeking_care",
  "malaria_prevalence",
  "rainfall_mm",
  "temperature_c",
  "relative_humidity",
  "ndvi",
  "barren_prop",
  "cropland_prop",
  "forest_prop",
  "grassland_prop",
  "shrub_savanna_prop",
  "urban_prop",
  "water_prop",
  "wetland_prop"
)

required_vector_variables <- c(
  "female_anopheles"
)


# ============================================================
# FUNCTION TO CHECK WHETHER VARIABLES ARE PRESENT
# ============================================================

check_variables <- function(
    data,
    dataset_name,
    required_variables
) {
  
  tibble::tibble(
    dataset = dataset_name,
    variable = required_variables,
    present = required_variables %in% names(data)
  )
}


# ============================================================
# CHECK MONTHLY ENVIRONMENTAL DATASET
# ============================================================

monthly_variable_check <- check_variables(
  monthly_environment,
  "Monthly environmental dataset",
  required_environment_variables
)


# ============================================================
# CHECK THE FOUR MERGING STRATEGIES
# ============================================================

strategy1_variable_check <- check_variables(
  strategy1,
  "Strategy 1",
  c(
    required_environment_variables,
    required_vector_variables
  )
)

strategy2_variable_check <- check_variables(
  strategy2,
  "Strategy 2",
  c(
    required_environment_variables,
    required_vector_variables
  )
)

strategy3_variable_check <- check_variables(
  strategy3,
  "Strategy 3",
  c(
    required_environment_variables,
    required_vector_variables
  )
)

strategy4_variable_check <- check_variables(
  strategy4,
  "Strategy 4",
  c(
    required_environment_variables,
    required_vector_variables
  )
)


# ============================================================
# COMBINE ALL VARIABLE CHECKS
# ============================================================

all_variable_checks <- dplyr::bind_rows(
  monthly_variable_check,
  strategy1_variable_check,
  strategy2_variable_check,
  strategy3_variable_check,
  strategy4_variable_check
)

print(
  all_variable_checks,
  n = Inf
)

readr::write_csv(
  all_variable_checks,
  file.path(
    data_checks_folder,
    "required_variable_check.csv"
  )
)


# ============================================================
# DISPLAY ANY MISSING REQUIRED VARIABLES
# ============================================================

missing_required_variables <- all_variable_checks %>%
  dplyr::filter(
    present == FALSE
  )

if (nrow(missing_required_variables) == 0) {
  
  cat(
    "\nAll required variables are present in the datasets.\n"
  )
  
} else {
  
  cat(
    "\nSome required variables are missing:\n"
  )
  
  print(
    missing_required_variables,
    n = Inf
  )
}

# ============================================================
# PART D: SIMPLE DATA CHECKS
# ============================================================

# Make sure monthly dates are recognised correctly
monthly_environment$date <- as.Date(monthly_environment$date)
strategy1$date <- as.Date(strategy1$date)
strategy4$date <- as.Date(strategy4$date)


# ============================================================
# CHECK STUDY PERIOD
# ============================================================

study_period_check <- tibble::tibble(
  dataset = c(
    "Monthly environment",
    "Strategy 1",
    "Strategy 2",
    "Strategy 3",
    "Strategy 4"
  ),
  
  first_year = c(
    min(monthly_environment$year),
    min(strategy1$year),
    min(strategy2$year),
    min(strategy3$year),
    min(strategy4$year)
  ),
  
  last_year = c(
    max(monthly_environment$year),
    max(strategy1$year),
    max(strategy2$year),
    max(strategy3$year),
    max(strategy4$year)
  )
)

print(study_period_check)


# ============================================================
# CHECK DUPLICATES
# ============================================================

duplicate_summary <- tibble::tibble(
  dataset = c(
    "Monthly environment",
    "Strategy 1",
    "Strategy 2",
    "Strategy 3",
    "Strategy 4"
  ),
  
  duplicates = c(
    monthly_environment %>%
      dplyr::count(county, date) %>%
      dplyr::filter(n > 1) %>%
      nrow(),
    
    strategy1 %>%
      dplyr::count(county, date) %>%
      dplyr::filter(n > 1) %>%
      nrow(),
    
    strategy2 %>%
      dplyr::count(county, year, quarter) %>%
      dplyr::filter(n > 1) %>%
      nrow(),
    
    strategy3 %>%
      dplyr::count(county, year) %>%
      dplyr::filter(n > 1) %>%
      nrow(),
    
    strategy4 %>%
      dplyr::count(county, date) %>%
      dplyr::filter(n > 1) %>%
      nrow()
  )
)

print(duplicate_summary)


# ============================================================
# DEFINE LAND-COVER VARIABLES
# ============================================================

landcover_variables <- c(
  "barren_prop",
  "cropland_prop",
  "forest_prop",
  "grassland_prop",
  "shrub_savanna_prop",
  "urban_prop",
  "water_prop",
  "wetland_prop"
)


# ============================================================
# CHECK MISSING VALUES
# ============================================================

missingness_summary <- tibble::tibble(
  dataset = c(
    "Monthly environment",
    "Strategy 1",
    "Strategy 2",
    "Strategy 3",
    "Strategy 4"
  ),
  
  missing_cases = c(
    sum(is.na(monthly_environment$malaria_cases)),
    sum(is.na(strategy1$malaria_cases)),
    sum(is.na(strategy2$malaria_cases)),
    sum(is.na(strategy3$malaria_cases)),
    sum(is.na(strategy4$malaria_cases))
  ),
  
  missing_population = c(
    sum(is.na(monthly_environment$population)),
    sum(is.na(strategy1$population)),
    sum(is.na(strategy2$population)),
    sum(is.na(strategy3$population)),
    sum(is.na(strategy4$population))
  ),
  
  missing_health_seeking = c(
    sum(is.na(monthly_environment$health_seeking_2022)),
    sum(is.na(strategy1$health_seeking_2022)),
    sum(is.na(strategy2$health_seeking_2022)),
    sum(is.na(strategy3$health_seeking_2022)),
    sum(is.na(strategy4$health_seeking_2022))
  ),
  
  missing_population_seeking_care = c(
    sum(is.na(monthly_environment$population_seeking_care)),
    sum(is.na(strategy1$population_seeking_care)),
    sum(is.na(strategy2$population_seeking_care)),
    sum(is.na(strategy3$population_seeking_care)),
    sum(is.na(strategy4$population_seeking_care))
  ),
  
  missing_log_population_seeking_care = c(
    sum(is.na(monthly_environment$log_population_seeking_care)),
    sum(is.na(strategy1$log_population_seeking_care)),
    sum(is.na(strategy2$log_population_seeking_care)),
    sum(is.na(strategy3$log_population_seeking_care)),
    sum(is.na(strategy4$log_population_seeking_care))
  ),
  
  missing_malaria_prevalence = c(
    sum(is.na(monthly_environment$malaria_prevalence)),
    sum(is.na(strategy1$malaria_prevalence)),
    sum(is.na(strategy2$malaria_prevalence)),
    sum(is.na(strategy3$malaria_prevalence)),
    sum(is.na(strategy4$malaria_prevalence))
  ),
  
  missing_rainfall = c(
    sum(is.na(monthly_environment$rainfall_mm)),
    sum(is.na(strategy1$rainfall_mm)),
    sum(is.na(strategy2$rainfall_mm)),
    sum(is.na(strategy3$rainfall_mm)),
    sum(is.na(strategy4$rainfall_mm))
  ),
  
  missing_temperature = c(
    sum(is.na(monthly_environment$temperature_c)),
    sum(is.na(strategy1$temperature_c)),
    sum(is.na(strategy2$temperature_c)),
    sum(is.na(strategy3$temperature_c)),
    sum(is.na(strategy4$temperature_c))
  ),
  
  missing_humidity = c(
    sum(is.na(monthly_environment$relative_humidity)),
    sum(is.na(strategy1$relative_humidity)),
    sum(is.na(strategy2$relative_humidity)),
    sum(is.na(strategy3$relative_humidity)),
    sum(is.na(strategy4$relative_humidity))
  ),
  
  missing_ndvi = c(
    sum(is.na(monthly_environment$ndvi)),
    sum(is.na(strategy1$ndvi)),
    sum(is.na(strategy2$ndvi)),
    sum(is.na(strategy3$ndvi)),
    sum(is.na(strategy4$ndvi))
  ),
  
  missing_landcover_rows = c(
    sum(
      !complete.cases(
        monthly_environment %>%
          dplyr::select(
            dplyr::all_of(landcover_variables)
          )
      )
    ),
    
    sum(
      !complete.cases(
        strategy1 %>%
          dplyr::select(
            dplyr::all_of(landcover_variables)
          )
      )
    ),
    
    sum(
      !complete.cases(
        strategy2 %>%
          dplyr::select(
            dplyr::all_of(landcover_variables)
          )
      )
    ),
    
    sum(
      !complete.cases(
        strategy3 %>%
          dplyr::select(
            dplyr::all_of(landcover_variables)
          )
      )
    ),
    
    sum(
      !complete.cases(
        strategy4 %>%
          dplyr::select(
            dplyr::all_of(landcover_variables)
          )
      )
    )
  ),
  
  missing_vector = c(
    NA_integer_,
    sum(is.na(strategy1$female_anopheles)),
    sum(is.na(strategy2$female_anopheles)),
    sum(is.na(strategy3$female_anopheles)),
    sum(is.na(strategy4$female_anopheles))
  )
)


# ============================================================
# DISPLAY MISSINGNESS SUMMARY
# ============================================================

print(
  missingness_summary,
  width = Inf
)


# ============================================================
# SAVE RESULTS
# ============================================================

readr::write_csv(
  study_period_check,
  file.path(
    data_checks_folder,
    "study_period_check.csv"
  )
)

readr::write_csv(
  duplicate_summary,
  file.path(
    data_checks_folder,
    "duplicate_summary.csv"
  )
)

readr::write_csv(
  missingness_summary,
  file.path(
    data_checks_folder,
    "missingness_summary.csv"
  )
)


# ============================================================
# PART E: COMPARE THE FOUR MERGING STRATEGIES
# ============================================================

strategy_comparison <- tibble(
  strategy = c(
    "Strategy 1: Monthly matched",
    "Strategy 2: Quarterly full panel",
    "Strategy 3: Annual full panel",
    "Strategy 4: Monthly full panel"
  ),
  
  time_scale = c(
    "Monthly",
    "Quarterly",
    "Annual",
    "Monthly"
  ),
  
  total_rows = c(
    nrow(strategy1),
    nrow(strategy2),
    nrow(strategy3),
    nrow(strategy4)
  ),
  
  counties = c(
    n_distinct(strategy1$county),
    n_distinct(strategy2$county),
    n_distinct(strategy3$county),
    n_distinct(strategy4$county)
  ),
  
  observed_vector_rows = c(
    sum(!is.na(strategy1$female_anopheles)),
    sum(!is.na(strategy2$female_anopheles)),
    sum(!is.na(strategy3$female_anopheles)),
    sum(!is.na(strategy4$female_anopheles))
  ),
  
  missing_vector_rows = c(
    sum(is.na(strategy1$female_anopheles)),
    sum(is.na(strategy2$female_anopheles)),
    sum(is.na(strategy3$female_anopheles)),
    sum(is.na(strategy4$female_anopheles))
  ),
  
  complete_panel = c(
    "No",
    "Yes",
    "Yes",
    "Yes"
  ),
  
  retains_seasonality = c(
    "Yes",
    "Yes",
    "No",
    "Yes"
  )
)

# Calculate percentage of observed vector data
strategy_comparison <- strategy_comparison %>%
  mutate(
    observed_vector_percent =
      round(
        100 * observed_vector_rows / total_rows,
        1
      ),
    
    missing_vector_percent =
      round(
        100 * missing_vector_rows / total_rows,
        1
      )
  )

# Display the comparison
print(
  strategy_comparison,
  width = Inf
)

# Save the comparison
write_csv(
  strategy_comparison,
  file.path(
    strategy_comparison_folder,
    "four_strategy_comparison.csv"
  )
)




# ============================================================
# PART F: CHECK VECTOR COVERAGE BY COUNTY AND YEAR
# ============================================================

# Strategy 1
strategy1_coverage <- strategy1 %>%
  group_by(county, year) %>%
  summarise(
    total_rows = n(),
    observed_vector_rows = sum(!is.na(female_anopheles)),
    .groups = "drop"
  ) %>%
  mutate(
    observed_percent = round(
      100 * observed_vector_rows / total_rows,
      1
    )
  )

# Strategy 2
strategy2_coverage <- strategy2 %>%
  group_by(county, year) %>%
  summarise(
    total_rows = n(),
    observed_vector_rows = sum(!is.na(female_anopheles)),
    .groups = "drop"
  ) %>%
  mutate(
    observed_percent = round(
      100 * observed_vector_rows / total_rows,
      1
    )
  )

# Strategy 3
strategy3_coverage <- strategy3 %>%
  group_by(county, year) %>%
  summarise(
    total_rows = n(),
    observed_vector_rows = sum(!is.na(female_anopheles)),
    .groups = "drop"
  ) %>%
  mutate(
    observed_percent = round(
      100 * observed_vector_rows / total_rows,
      1
    )
  )

# Strategy 4
strategy4_coverage <- strategy4 %>%
  group_by(county, year) %>%
  summarise(
    total_rows = n(),
    observed_vector_rows = sum(!is.na(female_anopheles)),
    .groups = "drop"
  ) %>%
  mutate(
    observed_percent = round(
      100 * observed_vector_rows / total_rows,
      1
    )
  )

# Overall county coverage in each strategy
county_coverage_summary <- bind_rows(
  strategy1_coverage %>%
    group_by(county) %>%
    summarise(
      strategy = "Strategy 1",
      years_with_vector_data = sum(observed_vector_rows > 0),
      total_observed_rows = sum(observed_vector_rows),
      .groups = "drop"
    ),
  
  strategy2_coverage %>%
    group_by(county) %>%
    summarise(
      strategy = "Strategy 2",
      years_with_vector_data = sum(observed_vector_rows > 0),
      total_observed_rows = sum(observed_vector_rows),
      .groups = "drop"
    ),
  
  strategy3_coverage %>%
    group_by(county) %>%
    summarise(
      strategy = "Strategy 3",
      years_with_vector_data = sum(observed_vector_rows > 0),
      total_observed_rows = sum(observed_vector_rows),
      .groups = "drop"
    ),
  
  strategy4_coverage %>%
    group_by(county) %>%
    summarise(
      strategy = "Strategy 4",
      years_with_vector_data = sum(observed_vector_rows > 0),
      total_observed_rows = sum(observed_vector_rows),
      .groups = "drop"
    )
)

print(
  county_coverage_summary,
  n = Inf
)

# Save results
write_csv(
  strategy1_coverage,
  file.path(
    strategy_comparison_folder,
    "strategy1_coverage_by_county_year.csv"
  )
)

write_csv(
  strategy2_coverage,
  file.path(
    strategy_comparison_folder,
    "strategy2_coverage_by_county_year.csv"
  )
)

write_csv(
  strategy3_coverage,
  file.path(
    strategy_comparison_folder,
    "strategy3_coverage_by_county_year.csv"
  )
)

write_csv(
  strategy4_coverage,
  file.path(
    strategy_comparison_folder,
    "strategy4_coverage_by_county_year.csv"
  )
)

write_csv(
  county_coverage_summary,
  file.path(
    strategy_comparison_folder,
    "county_coverage_summary.csv"
  )
)


# ============================================================
# PART G: CHECK VECTOR COVERAGE ACROSS TIME
# ============================================================

# Strategy 1: coverage by month
strategy1_time_coverage <- strategy1 %>%
  group_by(month) %>%
  summarise(
    total_rows = n(),
    observed_vector_rows = sum(!is.na(female_anopheles)),
    .groups = "drop"
  ) %>%
  mutate(
    observed_percent = round(
      100 * observed_vector_rows / total_rows,
      1
    )
  )

# Strategy 2: coverage by quarter
strategy2_time_coverage <- strategy2 %>%
  group_by(quarter) %>%
  summarise(
    total_rows = n(),
    observed_vector_rows = sum(!is.na(female_anopheles)),
    .groups = "drop"
  ) %>%
  mutate(
    observed_percent = round(
      100 * observed_vector_rows / total_rows,
      1
    )
  )

# Strategy 3: coverage by year
strategy3_time_coverage <- strategy3 %>%
  group_by(year) %>%
  summarise(
    total_rows = n(),
    observed_vector_rows = sum(!is.na(female_anopheles)),
    .groups = "drop"
  ) %>%
  mutate(
    observed_percent = round(
      100 * observed_vector_rows / total_rows,
      1
    )
  )

# Strategy 4: coverage by month
strategy4_time_coverage <- strategy4 %>%
  group_by(month) %>%
  summarise(
    total_rows = n(),
    observed_vector_rows = sum(!is.na(female_anopheles)),
    .groups = "drop"
  ) %>%
  mutate(
    observed_percent = round(
      100 * observed_vector_rows / total_rows,
      1
    )
  )

# Display results
print(strategy1_time_coverage)
print(strategy2_time_coverage)
print(strategy3_time_coverage)
print(strategy4_time_coverage)

# Save results
write_csv(
  strategy1_time_coverage,
  file.path(
    strategy_comparison_folder,
    "strategy1_vector_coverage_by_month.csv"
  )
)

write_csv(
  strategy2_time_coverage,
  file.path(
    strategy_comparison_folder,
    "strategy2_vector_coverage_by_quarter.csv"
  )
)

write_csv(
  strategy3_time_coverage,
  file.path(
    strategy_comparison_folder,
    "strategy3_vector_coverage_by_year.csv"
  )
)

write_csv(
  strategy4_time_coverage,
  file.path(
    strategy_comparison_folder,
    "strategy4_vector_coverage_by_month.csv"
  )
)



# ============================================================
# PART H: VECTOR COVERAGE BY YEAR AND QUARTER
# ============================================================

strategy2_year_quarter_coverage <- strategy2 %>%
  group_by(year, quarter) %>%
  summarise(
    counties_with_vector_data =
      n_distinct(county[!is.na(female_anopheles)]),
    
    observed_vector_rows =
      sum(!is.na(female_anopheles)),
    
    missing_vector_rows =
      sum(is.na(female_anopheles)),
    
    .groups = "drop"
  )

print(
  strategy2_year_quarter_coverage,
  n = Inf
)

write_csv(
  strategy2_year_quarter_coverage,
  file.path(
    strategy_comparison_folder,
    "strategy2_coverage_by_year_and_quarter.csv"
  )
)

# ============================================================
# PART I: FORMALLY SELECT THE PRIMARY STRATEGY
# ============================================================

strategy_decision <- tibble(
  selected_strategy = "Strategy 2: Quarterly full panel",
  
  justification = paste(
    "Strategy 2 was selected because it provides a complete",
    "county-quarter panel, retains within-year seasonality,",
    "includes all 12 study counties, and has observed female",
    "Anopheles data in all four quarters."
  ),
  
  limitation = paste(
    "Vector surveillance is incomplete, with 68.1% of",
    "county-quarter vector values missing. These missing",
    "values will be predicted using a validated model and",
    "their uncertainty assessed through bootstrapping."
  )
)

print(strategy_decision)

write_csv(
  strategy_decision,
  file.path(
    strategy_comparison_folder,
    "selected_primary_strategy.csv"
  )
)


# ============================================================
# PART J: PREPARE THE SELECTED QUARTERLY DATASET
# ============================================================

quarterly_data <- strategy2 %>%
  rowwise() %>%
  mutate(
    dominant_landcover = c(
      "Barren",
      "Cropland",
      "Forest",
      "Grassland",
      "Shrub/Savanna",
      "Urban",
      "Water",
      "Wetland"
    )[
      which.max(
        c_across(
          c(
            barren_prop,
            cropland_prop,
            forest_prop,
            grassland_prop,
            shrub_savanna_prop,
            urban_prop,
            water_prop,
            wetland_prop
          )
        )
      )
    ]
  ) %>%
  ungroup() %>%
  mutate(
    dominant_landcover = factor(dominant_landcover),
    quarter_number = as.numeric(quarter)
  ) %>%
  arrange(
    county,
    year,
    quarter_number
  ) %>%
  group_by(county) %>%
  mutate(
    time_index = row_number()
  ) %>%
  ungroup()


# ============================================================
# CHECK NEW MALARIA-MODELLING VARIABLES
# ============================================================

quarterly_required_new_variables <- c(
  "health_seeking_2022",
  "population_seeking_care",
  "log_population_seeking_care",
  "malaria_prevalence"
)

quarterly_new_variable_check <- tibble::tibble(
  variable = quarterly_required_new_variables,
  present = quarterly_required_new_variables %in% names(quarterly_data),
  missing_values = sapply(
    quarterly_required_new_variables,
    function(x) {
      if (x %in% names(quarterly_data)) {
        sum(is.na(quarterly_data[[x]]))
      } else {
        NA_integer_
      }
    }
  )
)

print(
  quarterly_new_variable_check,
  n = Inf
)

if (!all(quarterly_new_variable_check$present)) {
  stop(
    "One or more required health-seeking/prevalence variables are missing from quarterly_data."
  )
}


# ============================================================
# CHECK NUMBER OF QUARTERS PER COUNTY
# ============================================================

quarter_count_check <- quarterly_data %>%
  count(
    county,
    name = "number_of_quarters"
  )

print(
  quarter_count_check,
  n = Inf
)


# ============================================================
# CHECK DUPLICATE COUNTY-QUARTER RECORDS
# ============================================================

quarterly_duplicates <- quarterly_data %>%
  count(
    county,
    year,
    quarter_number,
    name = "records"
  ) %>%
  filter(
    records > 1
  )

print(
  quarterly_duplicates,
  n = Inf
)


# ============================================================
# CHECK THE TIME ORDER
# ============================================================

quarterly_time_check <- quarterly_data %>%
  dplyr::select(
    county,
    year,
    quarter_number,
    time_index
  )

print(
  quarterly_time_check,
  n = 20
)


# ============================================================
# CHECK DOMINANT LAND-COVER CATEGORIES
# ============================================================

dominant_landcover_count <- quarterly_data %>%
  count(
    dominant_landcover,
    name = "observations"
  ) %>%
  arrange(
    desc(observations)
  )

print(
  dominant_landcover_count,
  n = Inf
)


# ============================================================
# SAVE CHECKS
# ============================================================

readr::write_csv(
  quarter_count_check,
  file.path(
    data_checks_folder,
    "quarter_count_check.csv"
  )
)

readr::write_csv(
  quarterly_duplicates,
  file.path(
    data_checks_folder,
    "quarterly_duplicate_check.csv"
  )
)

readr::write_csv(
  quarterly_time_check,
  file.path(
    data_checks_folder,
    "quarterly_time_check.csv"
  )
)

readr::write_csv(
  dominant_landcover_count,
  file.path(
    data_checks_folder,
    "dominant_landcover_count.csv"
  )
)

readr::write_csv(
  quarterly_new_variable_check,
  file.path(
    data_checks_folder,
    "quarterly_new_variable_check.csv"
  )
)


# ============================================================
# PART K: CREATE CANDIDATE QUARTERLY ENVIRONMENTAL LAGS
# ============================================================

# Arrange the data correctly and create lags
quarterly_lagged_data <- quarterly_data %>%
  arrange(
    county,
    year,
    quarter_number
  ) %>%
  group_by(county) %>%
  mutate(
    # Current-quarter values
    rainfall_current = rainfall_mm,
    temperature_current = temperature_c,
    humidity_current = relative_humidity,
    
    # Previous-quarter values
    rainfall_lag1 = lag(rainfall_mm, 1),
    temperature_lag1 = lag(temperature_c, 1),
    humidity_lag1 = lag(relative_humidity, 1)
  ) %>%
  ungroup()


# ============================================================
# CHECK MISSING VALUES CREATED BY LAGGING
# ============================================================

quarterly_lag_check <- quarterly_lagged_data %>%
  summarise(
    total_rows = n(),
    
    missing_rainfall_current =
      sum(is.na(rainfall_current)),
    
    missing_rainfall_lag1 =
      sum(is.na(rainfall_lag1)),
    
    missing_temperature_current =
      sum(is.na(temperature_current)),
    
    missing_temperature_lag1 =
      sum(is.na(temperature_lag1)),
    
    missing_humidity_current =
      sum(is.na(humidity_current)),
    
    missing_humidity_lag1 =
      sum(is.na(humidity_lag1))
  )

print(
  quarterly_lag_check,
  width = Inf
)


# ============================================================
# VIEW THE FIRST QUARTERS FOR ONE COUNTY
# ============================================================

lag_example <- quarterly_lagged_data %>%
  dplyr::filter(
    county == dplyr::first(
      unique(county)
    )
  ) %>%
  dplyr::select(
    county,
    year,
    quarter_number,
    rainfall_current,
    rainfall_lag1,
    temperature_current,
    temperature_lag1,
    humidity_current,
    humidity_lag1
  ) %>%
  dplyr::slice_head(
    n = 8
  )

print(
  lag_example,
  width = Inf
)


# ===========================================================
# SAVE RESULTS
# ===========================================================

write_csv(
  quarterly_lag_check,
  file.path(
    lag_assessment_folder,
    "quarterly_lag_missingness_check.csv"
  )
)

write_csv(
  lag_example,
  file.path(
    lag_assessment_folder,
    "quarterly_lag_example.csv"
  )
)

write_csv(
  quarterly_lagged_data,
  file.path(
    lag_assessment_folder,
    "quarterly_data_with_candidate_lags.csv"
  )
)

# ============================================================
# PART L: COMPARE POISSON AND NEGATIVE BINOMIAL MIXED MODELS
# ============================================================

# Purpose:
# Compare Poisson and Negative Binomial distributions for
# quarterly malaria case counts.
#
# Malaria prevalence is NOT included as a predictor here.
# The primary incidence model follows the routine-incidence
# modelling framework using environmental predictors,
# temporal structure, county-level heterogeneity, and the
# health-seeking-adjusted population offset.
#
# PfPR is retained in the original dataset for later
# endemicity comparison and risk stratification.


# ============================================================
# PREPARE THE ENVIRONMENTAL MODELLING DATASET
# ============================================================

final_environmental_data <- quarterly_lagged_data %>%
  dplyr::mutate(
    county = factor(county),
    
    quarter = factor(
      quarter_number,
      levels = c(1, 2, 3, 4)
    ),
    
    dominant_landcover = stats::relevel(
      factor(dominant_landcover),
      ref = "Grassland"
    )
  )


# ============================================================
# PREPARE ONE COMPLETE DATASET FOR BOTH MODEL FAMILIES
# ============================================================

part_l_model_data <- final_environmental_data %>%
  dplyr::select(
    malaria_cases,
    rainfall_current,
    temperature_current,
    humidity_current,
    ndvi,
    dominant_landcover,
    quarter,
    county,
    time_index,
    log_population_seeking_care
  ) %>%
  tidyr::drop_na()


# ============================================================
# CHECK THE MODELLING DATA
# ============================================================

cat(
  "Number of observations:",
  nrow(part_l_model_data),
  "\n"
)

cat(
  "Number of counties:",
  dplyr::n_distinct(
    part_l_model_data$county
  ),
  "\n"
)


part_l_model_data %>%
  dplyr::count(
    county,
    name = "number_of_quarters"
  ) %>%
  print(
    n = Inf
  )


# ============================================================
# DEFINE THE COMMON MODEL FORMULA
# ============================================================

part_l_formula <- malaria_cases ~
  rainfall_current +
  temperature_current +
  humidity_current +
  ndvi +
  dominant_landcover +
  quarter +
  splines::ns(
    time_index,
    df = 3
  ) +
  (1 | county) +
  offset(
    log_population_seeking_care
  )


# ============================================================
# FIT POISSON MIXED MODEL
# ============================================================

poisson_mixed_model <- glmmTMB::glmmTMB(
  formula = part_l_formula,
  
  family = poisson(
    link = "log"
  ),
  
  data = part_l_model_data
)


# ============================================================
# FIT NEGATIVE BINOMIAL MIXED MODEL
# ============================================================

negative_binomial_mixed_model <- glmmTMB::glmmTMB(
  formula = part_l_formula,
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = part_l_model_data
)


# ============================================================
# COMPARE THE TWO MODEL FAMILIES
# ============================================================

part_l_model_comparison <- tibble::tibble(
  model = c(
    "Poisson mixed model",
    "Negative Binomial mixed model"
  ),
  
  observations = c(
    stats::nobs(
      poisson_mixed_model
    ),
    stats::nobs(
      negative_binomial_mixed_model
    )
  ),
  
  parameters = c(
    attr(
      stats::logLik(
        poisson_mixed_model
      ),
      "df"
    ),
    
    attr(
      stats::logLik(
        negative_binomial_mixed_model
      ),
      "df"
    )
  ),
  
  log_likelihood = c(
    as.numeric(
      stats::logLik(
        poisson_mixed_model
      )
    ),
    
    as.numeric(
      stats::logLik(
        negative_binomial_mixed_model
      )
    )
  ),
  
  AIC = c(
    stats::AIC(
      poisson_mixed_model
    ),
    
    stats::AIC(
      negative_binomial_mixed_model
    )
  )
) %>%
  
  dplyr::mutate(
    delta_AIC =
      AIC - min(AIC)
  ) %>%
  
  dplyr::arrange(
    AIC
  )


print(
  part_l_model_comparison,
  width = Inf
)


# ============================================================
# CHECK POISSON OVERDISPERSION
# ============================================================

poisson_overdispersion_check <-
  performance::check_overdispersion(
    poisson_mixed_model
  )


print(
  poisson_overdispersion_check
)


# ============================================================
# CHECK MODEL CONVERGENCE
# ============================================================

cat(
  "Poisson convergence code:",
  poisson_mixed_model$fit$convergence,
  "\n"
)


cat(
  "Negative Binomial convergence code:",
  negative_binomial_mixed_model$fit$convergence,
  "\n"
)


cat(
  "Poisson positive-definite Hessian:",
  poisson_mixed_model$sdr$pdHess,
  "\n"
)


cat(
  "Negative Binomial positive-definite Hessian:",
  negative_binomial_mixed_model$sdr$pdHess,
  "\n"
)


# ============================================================
# SAVE RESULTS
# ============================================================

readr::write_csv(
  part_l_model_comparison,
  file.path(
    environmental_models_folder,
    "poisson_vs_negative_binomial_mixed_models.csv"
  )
)


saveRDS(
  poisson_mixed_model,
  file.path(
    environmental_models_folder,
    "poisson_mixed_model.rds"
  )
)


saveRDS(
  negative_binomial_mixed_model,
  file.path(
    environmental_models_folder,
    "negative_binomial_mixed_model.rds"
  )
)

# ============================================================
# PART M: COMPARE CURRENT AND LAGGED ENVIRONMENTAL VARIABLES
# ============================================================

# Purpose:
# Compare current-quarter versus previous-quarter environmental
# predictors while keeping the rest of the model structure fixed.
#
# Malaria prevalence is NOT included as a predictor in this
# primary incidence analysis.
#
# The health-seeking-adjusted population remains the offset.


# ============================================================
# PREPARE ONE COMPLETE DATASET FOR ALL LAG COMPARISONS
# ============================================================

lag_comparison_data <- final_environmental_data %>%
  dplyr::select(
    malaria_cases,
    rainfall_current,
    rainfall_lag1,
    temperature_current,
    temperature_lag1,
    humidity_current,
    humidity_lag1,
    ndvi,
    dominant_landcover,
    quarter,
    county,
    time_index,
    log_population_seeking_care
  ) %>%
  tidyr::drop_na()


# ============================================================
# CHECK NUMBER OF OBSERVATIONS AND COUNTIES
# ============================================================

cat(
  "Number of observations:",
  nrow(lag_comparison_data),
  "\n"
)

cat(
  "Number of counties:",
  dplyr::n_distinct(
    lag_comparison_data$county
  ),
  "\n"
)


# ============================================================
# RAINFALL:
# CURRENT QUARTER VERSUS PREVIOUS QUARTER
# ============================================================

rainfall_current_model <- glmmTMB::glmmTMB(
  malaria_cases ~
    rainfall_current +
    temperature_current +
    humidity_current +
    ndvi +
    dominant_landcover +
    quarter +
    splines::ns(
      time_index,
      df = 3
    ) +
    (1 | county) +
    offset(
      log_population_seeking_care
    ),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = lag_comparison_data
)


rainfall_lag1_model <- glmmTMB::glmmTMB(
  malaria_cases ~
    rainfall_lag1 +
    temperature_current +
    humidity_current +
    ndvi +
    dominant_landcover +
    quarter +
    splines::ns(
      time_index,
      df = 3
    ) +
    (1 | county) +
    offset(
      log_population_seeking_care
    ),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = lag_comparison_data
)


# ============================================================
# TEMPERATURE:
# CURRENT QUARTER VERSUS PREVIOUS QUARTER
# ============================================================

temperature_current_model <- glmmTMB::glmmTMB(
  malaria_cases ~
    rainfall_current +
    temperature_current +
    humidity_current +
    ndvi +
    dominant_landcover +
    quarter +
    splines::ns(
      time_index,
      df = 3
    ) +
    (1 | county) +
    offset(
      log_population_seeking_care
    ),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = lag_comparison_data
)


temperature_lag1_model <- glmmTMB::glmmTMB(
  malaria_cases ~
    rainfall_current +
    temperature_lag1 +
    humidity_current +
    ndvi +
    dominant_landcover +
    quarter +
    splines::ns(
      time_index,
      df = 3
    ) +
    (1 | county) +
    offset(
      log_population_seeking_care
    ),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = lag_comparison_data
)


# ============================================================
# HUMIDITY:
# CURRENT QUARTER VERSUS PREVIOUS QUARTER
# ============================================================

humidity_current_model <- glmmTMB::glmmTMB(
  malaria_cases ~
    rainfall_current +
    temperature_current +
    humidity_current +
    ndvi +
    dominant_landcover +
    quarter +
    splines::ns(
      time_index,
      df = 3
    ) +
    (1 | county) +
    offset(
      log_population_seeking_care
    ),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = lag_comparison_data
)


humidity_lag1_model <- glmmTMB::glmmTMB(
  malaria_cases ~
    rainfall_current +
    temperature_current +
    humidity_lag1 +
    ndvi +
    dominant_landcover +
    quarter +
    splines::ns(
      time_index,
      df = 3
    ) +
    (1 | county) +
    offset(
      log_population_seeking_care
    ),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = lag_comparison_data
)


# ============================================================
# CREATE LAG COMPARISON TABLE
# ============================================================

lag_comparison <- tibble::tibble(
  environmental_variable = c(
    "Rainfall",
    "Rainfall",
    "Temperature",
    "Temperature",
    "Humidity",
    "Humidity"
  ),
  
  timing = c(
    "Current quarter",
    "Previous quarter",
    "Current quarter",
    "Previous quarter",
    "Current quarter",
    "Previous quarter"
  ),
  
  observations = c(
    stats::nobs(
      rainfall_current_model
    ),
    stats::nobs(
      rainfall_lag1_model
    ),
    stats::nobs(
      temperature_current_model
    ),
    stats::nobs(
      temperature_lag1_model
    ),
    stats::nobs(
      humidity_current_model
    ),
    stats::nobs(
      humidity_lag1_model
    )
  ),
  
  AIC = c(
    stats::AIC(
      rainfall_current_model
    ),
    stats::AIC(
      rainfall_lag1_model
    ),
    stats::AIC(
      temperature_current_model
    ),
    stats::AIC(
      temperature_lag1_model
    ),
    stats::AIC(
      humidity_current_model
    ),
    stats::AIC(
      humidity_lag1_model
    )
  )
) %>%
  
  dplyr::group_by(
    environmental_variable
  ) %>%
  
  dplyr::mutate(
    delta_AIC =
      AIC - min(AIC),
    
    selected_timing =
      dplyr::if_else(
        AIC == min(AIC),
        "Selected",
        "Not selected"
      )
  ) %>%
  
  dplyr::ungroup() %>%
  
  dplyr::arrange(
    environmental_variable,
    AIC
  )


print(
  lag_comparison,
  width = Inf
)


# ============================================================
# CHECK MODEL CONVERGENCE
# ============================================================

model_convergence <- tibble::tibble(
  model = c(
    "Rainfall current",
    "Rainfall previous quarter",
    "Temperature current",
    "Temperature previous quarter",
    "Humidity current",
    "Humidity previous quarter"
  ),
  
  convergence_code = c(
    rainfall_current_model$fit$convergence,
    rainfall_lag1_model$fit$convergence,
    temperature_current_model$fit$convergence,
    temperature_lag1_model$fit$convergence,
    humidity_current_model$fit$convergence,
    humidity_lag1_model$fit$convergence
  ),
  
  positive_definite_hessian = c(
    rainfall_current_model$sdr$pdHess,
    rainfall_lag1_model$sdr$pdHess,
    temperature_current_model$sdr$pdHess,
    temperature_lag1_model$sdr$pdHess,
    humidity_current_model$sdr$pdHess,
    humidity_lag1_model$sdr$pdHess
  )
)


print(
  model_convergence,
  width = Inf
)


# ============================================================
# SAVE RESULTS
# ============================================================

readr::write_csv(
  lag_comparison,
  file.path(
    lag_assessment_folder,
    "lag_comparison.csv"
  )
)


readr::write_csv(
  model_convergence,
  file.path(
    lag_assessment_folder,
    "model_convergence.csv"
  )
)


# ============================================================
# PART N: CORRELATION ANALYSIS
# ============================================================

# Purpose:
# Assess pairwise correlations among the environmental
# predictors retained for the primary malaria-incidence model.
#
# Malaria prevalence is not included here because it is no
# longer treated as a primary predictor in Objective 2.


# ============================================================
# PREPARE CORRELATION DATA
# ============================================================

correlation_data <- lag_comparison_data %>%
  dplyr::select(
    rainfall_lag1,
    temperature_lag1,
    humidity_lag1,
    ndvi
  )


# ============================================================
# CALCULATE CORRELATION MATRIX
# ============================================================

correlation_matrix <- stats::cor(
  correlation_data,
  use = "complete.obs",
  method = "pearson"
)


print(
  round(
    correlation_matrix,
    3
  )
)


# ============================================================
# CONVERT CORRELATION MATRIX TO A TABLE
# ============================================================

correlation_table <- as.data.frame(
  correlation_matrix
) %>%
  tibble::rownames_to_column(
    var = "variable"
  )


print(
  correlation_table
)


# ============================================================
# SAVE CORRELATION MATRIX
# ============================================================

readr::write_csv(
  correlation_table,
  file.path(
    multicollinearity_folder,
    "predictor_correlation_matrix.csv"
  )
)


# ============================================================
# CREATE CORRELATION PLOT
# ============================================================

png(
  filename = file.path(
    plots_folder,
    "predictor_correlation_plot.png"
  ),
  width = 1200,
  height = 1000,
  res = 150
)


corrplot::corrplot(
  correlation_matrix,
  method = "color",
  type = "upper",
  addCoef.col = "black",
  number.cex = 0.8,
  tl.col = "black",
  tl.srt = 45,
  diag = TRUE
)


dev.off()


# ============================================================
# PART O: MULTICOLLINEARITY ASSESSMENT
# ============================================================

# Purpose:
# Assess multicollinearity among predictors retained in the
# primary malaria-incidence model.
#
# Malaria prevalence is not included because it is no longer
# treated as a primary predictor in Objective 2.


# ============================================================
# FIT MODEL FOR MULTICOLLINEARITY ASSESSMENT
# ============================================================

multicollinearity_model <- glmmTMB::glmmTMB(
  malaria_cases ~
    rainfall_lag1 +
    temperature_lag1 +
    humidity_lag1 +
    ndvi +
    dominant_landcover +
    quarter +
    splines::ns(
      time_index,
      df = 3
    ) +
    (1 | county) +
    offset(
      log_population_seeking_care
    ),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = lag_comparison_data
)


# ============================================================
# CALCULATE COLLINEARITY DIAGNOSTICS
# ============================================================

multicollinearity_results <-
  performance::check_collinearity(
    multicollinearity_model
  )


print(
  multicollinearity_results
)


# ============================================================
# CONVERT RESULTS TO A TABLE
# ============================================================

multicollinearity_table <- as.data.frame(
  multicollinearity_results
)


print(
  multicollinearity_table,
  row.names = FALSE
)


# ============================================================
# SAVE RESULTS
# ============================================================

readr::write_csv(
  multicollinearity_table,
  file.path(
    multicollinearity_folder,
    "variance_inflation_factors.csv"
  )
)

# ============================================================
# PART P: ENVIRONMENTAL NEGATIVE BINOMIAL MIXED MODEL
# ============================================================

# Purpose:
# Estimate the association between the selected environmental
# predictors and malaria incidence using a Negative Binomial
# mixed-effects model.
#
# Malaria prevalence is not included as a predictor in the
# primary Objective 2 model.
#
# The population denominator remains adjusted for formal
# healthcare-seeking behaviour.


environmental_model <- glmmTMB::glmmTMB(
  malaria_cases ~
    rainfall_lag1 +
    temperature_lag1 +
    humidity_lag1 +
    ndvi +
    dominant_landcover +
    quarter +
    splines::ns(
      time_index,
      df = 3
    ) +
    (1 | county) +
    offset(
      log_population_seeking_care
    ),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = lag_comparison_data
)


# ============================================================
# DISPLAY MODEL SUMMARY
# ============================================================

summary(
  environmental_model
)


# ============================================================
# CHECK NUMBER OF OBSERVATIONS
# ============================================================

cat(
  "Number of observations used:",
  stats::nobs(
    environmental_model
  ),
  "\n"
)

cat(
  "Number of counties:",
  dplyr::n_distinct(
    lag_comparison_data$county
  ),
  "\n"
)


# ============================================================
# CHECK MODEL CONVERGENCE
# ============================================================

cat(
  "Convergence code:",
  environmental_model$fit$convergence,
  "\n"
)

cat(
  "Positive-definite Hessian:",
  environmental_model$sdr$pdHess,
  "\n"
)


# ============================================================
# EXTRACT FIXED-EFFECT COEFFICIENTS
# ============================================================

environmental_model_coefficients <- broom.mixed::tidy(
  environmental_model,
  effects = "fixed",
  conf.int = TRUE,
  exponentiate = FALSE
)


print(
  environmental_model_coefficients,
  n = Inf
)


# ============================================================
# SAVE MODEL OUTPUT
# ============================================================

readr::write_csv(
  environmental_model_coefficients,
  file.path(
    environmental_models_folder,
    "environmental_negative_binomial_model_coefficients.csv"
  )
)


saveRDS(
  environmental_model,
  file.path(
    environmental_models_folder,
    "environmental_negative_binomial_model.rds"
  )
)

# ============================================================
# PART Q: LINEAR AND NONLINEAR MODEL COMPARISON
# ============================================================

# Purpose:
# Compare a model in which all environmental predictors are
# fitted linearly with a model in which rainfall, temperature,
# humidity and NDVI are fitted using natural cubic splines.
#
# Malaria prevalence is not included in the primary model.
#
# The health-seeking-adjusted population remains the offset.


# ============================================================
# MODEL 1: ALL ENVIRONMENTAL PREDICTORS LINEAR
# ============================================================

linear_environmental_model <- glmmTMB::glmmTMB(
  malaria_cases ~
    rainfall_lag1 +
    temperature_lag1 +
    humidity_lag1 +
    ndvi +
    dominant_landcover +
    quarter +
    splines::ns(
      time_index,
      df = 3
    ) +
    (1 | county) +
    offset(
      log_population_seeking_care
    ),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = lag_comparison_data
)


# ============================================================
# MODEL 2: ALL ENVIRONMENTAL PREDICTORS NONLINEAR
# ============================================================

nonlinear_environmental_model <- glmmTMB::glmmTMB(
  malaria_cases ~
    splines::ns(
      rainfall_lag1,
      df = 3
    ) +
    splines::ns(
      temperature_lag1,
      df = 3
    ) +
    splines::ns(
      humidity_lag1,
      df = 3
    ) +
    splines::ns(
      ndvi,
      df = 3
    ) +
    dominant_landcover +
    quarter +
    splines::ns(
      time_index,
      df = 3
    ) +
    (1 | county) +
    offset(
      log_population_seeking_care
    ),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = lag_comparison_data
)


# ============================================================
# COMPARE MODELS
# ============================================================

linearity_comparison <- tibble::tibble(
  model = c(
    "All predictors linear",
    "All predictors nonlinear"
  ),
  
  observations = c(
    stats::nobs(
      linear_environmental_model
    ),
    stats::nobs(
      nonlinear_environmental_model
    )
  ),
  
  parameters = c(
    attr(
      stats::logLik(
        linear_environmental_model
      ),
      "df"
    ),
    attr(
      stats::logLik(
        nonlinear_environmental_model
      ),
      "df"
    )
  ),
  
  AIC = c(
    stats::AIC(
      linear_environmental_model
    ),
    stats::AIC(
      nonlinear_environmental_model
    )
  )
) %>%
  dplyr::mutate(
    delta_AIC =
      AIC - min(AIC)
  ) %>%
  dplyr::arrange(
    AIC
  )


print(
  linearity_comparison,
  width = Inf
)


# ============================================================
# LIKELIHOOD-RATIO TEST
# ============================================================

linearity_lrt <- stats::anova(
  linear_environmental_model,
  nonlinear_environmental_model
)


print(
  linearity_lrt
)


# ============================================================
# CHECK MODEL CONVERGENCE
# ============================================================

linearity_convergence <- tibble::tibble(
  model = c(
    "All predictors linear",
    "All predictors nonlinear"
  ),
  
  convergence_code = c(
    linear_environmental_model$fit$convergence,
    nonlinear_environmental_model$fit$convergence
  ),
  
  positive_definite_hessian = c(
    linear_environmental_model$sdr$pdHess,
    nonlinear_environmental_model$sdr$pdHess
  )
)


print(
  linearity_convergence,
  width = Inf
)


# ============================================================
# SAVE RESULTS
# ============================================================

readr::write_csv(
  linearity_comparison,
  file.path(
    environmental_models_folder,
    "linear_nonlinear_comparison.csv"
  )
)


readr::write_csv(
  as.data.frame(
    linearity_lrt
  ),
  file.path(
    environmental_models_folder,
    "linear_nonlinear_likelihood_ratio_test.csv"
  )
)


readr::write_csv(
  linearity_convergence,
  file.path(
    environmental_models_folder,
    "linear_nonlinear_convergence.csv"
  )
)


# ============================================================
# SAVE FITTED MODELS
# ============================================================

saveRDS(
  linear_environmental_model,
  file.path(
    environmental_models_folder,
    "linear_environmental_model.rds"
  )
)


saveRDS(
  nonlinear_environmental_model,
  file.path(
    environmental_models_folder,
    "nonlinear_environmental_model.rds"
  )
)

# ============================================================
# PART R: TEST NONLINEARITY FOR EACH ENVIRONMENTAL PREDICTOR
# ============================================================

# Purpose:
# Test rainfall, temperature, humidity and NDVI individually
# for evidence of nonlinear associations with malaria incidence.
#
# Malaria prevalence is not included in the primary Objective 2
# model.
#
# The health-seeking-adjusted population remains the offset.


# ============================================================
# RAINFALL NONLINEAR
# ============================================================

rainfall_nonlinear_model <- glmmTMB::glmmTMB(
  malaria_cases ~
    splines::ns(
      rainfall_lag1,
      df = 3
    ) +
    temperature_lag1 +
    humidity_lag1 +
    ndvi +
    dominant_landcover +
    quarter +
    splines::ns(
      time_index,
      df = 3
    ) +
    (1 | county) +
    offset(
      log_population_seeking_care
    ),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = lag_comparison_data
)


# ============================================================
# TEMPERATURE NONLINEAR
# ============================================================

temperature_nonlinear_model <- glmmTMB::glmmTMB(
  malaria_cases ~
    rainfall_lag1 +
    splines::ns(
      temperature_lag1,
      df = 3
    ) +
    humidity_lag1 +
    ndvi +
    dominant_landcover +
    quarter +
    splines::ns(
      time_index,
      df = 3
    ) +
    (1 | county) +
    offset(
      log_population_seeking_care
    ),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = lag_comparison_data
)


# ============================================================
# HUMIDITY NONLINEAR
# ============================================================

humidity_nonlinear_model <- glmmTMB::glmmTMB(
  malaria_cases ~
    rainfall_lag1 +
    temperature_lag1 +
    splines::ns(
      humidity_lag1,
      df = 3
    ) +
    ndvi +
    dominant_landcover +
    quarter +
    splines::ns(
      time_index,
      df = 3
    ) +
    (1 | county) +
    offset(
      log_population_seeking_care
    ),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = lag_comparison_data
)


# ============================================================
# NDVI NONLINEAR
# ============================================================

ndvi_nonlinear_model <- glmmTMB::glmmTMB(
  malaria_cases ~
    rainfall_lag1 +
    temperature_lag1 +
    humidity_lag1 +
    splines::ns(
      ndvi,
      df = 3
    ) +
    dominant_landcover +
    quarter +
    splines::ns(
      time_index,
      df = 3
    ) +
    (1 | county) +
    offset(
      log_population_seeking_care
    ),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = lag_comparison_data
)


# ============================================================
# COMPARE AIC VALUES
# ============================================================

individual_nonlinearity_comparison <- tibble::tibble(
  model = c(
    "All predictors linear",
    "Rainfall nonlinear",
    "Temperature nonlinear",
    "Humidity nonlinear",
    "NDVI nonlinear"
  ),
  
  observations = c(
    stats::nobs(
      linear_environmental_model
    ),
    stats::nobs(
      rainfall_nonlinear_model
    ),
    stats::nobs(
      temperature_nonlinear_model
    ),
    stats::nobs(
      humidity_nonlinear_model
    ),
    stats::nobs(
      ndvi_nonlinear_model
    )
  ),
  
  AIC = c(
    stats::AIC(
      linear_environmental_model
    ),
    stats::AIC(
      rainfall_nonlinear_model
    ),
    stats::AIC(
      temperature_nonlinear_model
    ),
    stats::AIC(
      humidity_nonlinear_model
    ),
    stats::AIC(
      ndvi_nonlinear_model
    )
  )
) %>%
  dplyr::mutate(
    delta_AIC =
      AIC - min(AIC)
  ) %>%
  dplyr::arrange(
    AIC
  )


print(
  individual_nonlinearity_comparison,
  width = Inf
)


# ============================================================
# LIKELIHOOD-RATIO TESTS
# ============================================================

rainfall_test <- stats::anova(
  linear_environmental_model,
  rainfall_nonlinear_model
)

temperature_test <- stats::anova(
  linear_environmental_model,
  temperature_nonlinear_model
)

humidity_test <- stats::anova(
  linear_environmental_model,
  humidity_nonlinear_model
)

ndvi_test <- stats::anova(
  linear_environmental_model,
  ndvi_nonlinear_model
)


# ============================================================
# CREATE SUMMARY TABLE
# ============================================================

individual_nonlinearity_tests <- tibble::tibble(
  variable = c(
    "Rainfall",
    "Temperature",
    "Humidity",
    "NDVI"
  ),
  
  chi_square = c(
    rainfall_test$Chisq[2],
    temperature_test$Chisq[2],
    humidity_test$Chisq[2],
    ndvi_test$Chisq[2]
  ),
  
  degrees_of_freedom = c(
    rainfall_test$`Chi Df`[2],
    temperature_test$`Chi Df`[2],
    humidity_test$`Chi Df`[2],
    ndvi_test$`Chi Df`[2]
  ),
  
  p_value = c(
    rainfall_test$`Pr(>Chisq)`[2],
    temperature_test$`Pr(>Chisq)`[2],
    humidity_test$`Pr(>Chisq)`[2],
    ndvi_test$`Pr(>Chisq)`[2]
  )
) %>%
  
  dplyr::mutate(
    nonlinear =
      dplyr::if_else(
        p_value < 0.05,
        "Yes",
        "No"
      )
  )


print(
  individual_nonlinearity_tests,
  width = Inf
)


# ============================================================
# CHECK MODEL CONVERGENCE
# ============================================================

individual_nonlinearity_convergence <- tibble::tibble(
  model = c(
    "Linear baseline",
    "Rainfall nonlinear",
    "Temperature nonlinear",
    "Humidity nonlinear",
    "NDVI nonlinear"
  ),
  
  convergence_code = c(
    linear_environmental_model$fit$convergence,
    rainfall_nonlinear_model$fit$convergence,
    temperature_nonlinear_model$fit$convergence,
    humidity_nonlinear_model$fit$convergence,
    ndvi_nonlinear_model$fit$convergence
  ),
  
  positive_definite_hessian = c(
    linear_environmental_model$sdr$pdHess,
    rainfall_nonlinear_model$sdr$pdHess,
    temperature_nonlinear_model$sdr$pdHess,
    humidity_nonlinear_model$sdr$pdHess,
    ndvi_nonlinear_model$sdr$pdHess
  )
)


print(
  individual_nonlinearity_convergence,
  width = Inf
)


# ============================================================
# SAVE IMPORTANT RESULTS
# ============================================================

readr::write_csv(
  individual_nonlinearity_comparison,
  file.path(
    environmental_models_folder,
    "individual_nonlinearity_comparison.csv"
  )
)


readr::write_csv(
  individual_nonlinearity_tests,
  file.path(
    environmental_models_folder,
    "individual_nonlinearity_tests.csv"
  )
)


readr::write_csv(
  individual_nonlinearity_convergence,
  file.path(
    environmental_models_folder,
    "individual_nonlinearity_convergence.csv"
  )
)


# ============================================================
# SAVE FITTED MODELS
# ============================================================

saveRDS(
  rainfall_nonlinear_model,
  file.path(
    environmental_models_folder,
    "rainfall_nonlinear_model.rds"
  )
)


saveRDS(
  temperature_nonlinear_model,
  file.path(
    environmental_models_folder,
    "temperature_nonlinear_model.rds"
  )
)


saveRDS(
  humidity_nonlinear_model,
  file.path(
    environmental_models_folder,
    "humidity_nonlinear_model.rds"
  )
)


saveRDS(
  ndvi_nonlinear_model,
  file.path(
    environmental_models_folder,
    "ndvi_nonlinear_model.rds"
  )
)

# ============================================================
# PART S: FIT THE SELECTED COMBINED ENVIRONMENTAL MODEL
# ============================================================

# Purpose:
# Fit the selected environmental model after testing
# individual nonlinear relationships.
#
# Rainfall, temperature and NDVI are fitted nonlinearly,
# while humidity is retained as a linear effect.
#
# Malaria prevalence is not included as a predictor in the
# primary Objective 2 incidence model.
#
# The health-seeking-adjusted population remains the offset.


selected_environmental_model <- glmmTMB::glmmTMB(
  malaria_cases ~
    splines::ns(
      rainfall_lag1,
      df = 3
    ) +
    splines::ns(
      temperature_lag1,
      df = 3
    ) +
    humidity_lag1 +
    splines::ns(
      ndvi,
      df = 3
    ) +
    dominant_landcover +
    quarter +
    splines::ns(
      time_index,
      df = 3
    ) +
    (1 | county) +
    offset(
      log_population_seeking_care
    ),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = lag_comparison_data
)


# ============================================================
# DISPLAY THE MODEL
# ============================================================

summary(
  selected_environmental_model
)


# ============================================================
# CHECK NUMBER OF OBSERVATIONS
# ============================================================

cat(
  "Number of observations used:",
  stats::nobs(
    selected_environmental_model
  ),
  "\n"
)


# ============================================================
# COMPARE THE THREE ENVIRONMENTAL MODELS
# ============================================================

combined_model_comparison <- tibble::tibble(
  model = c(
    "All predictors linear",
    "Selected nonlinear model",
    "All predictors nonlinear"
  ),
  
  observations = c(
    stats::nobs(
      linear_environmental_model
    ),
    stats::nobs(
      selected_environmental_model
    ),
    stats::nobs(
      nonlinear_environmental_model
    )
  ),
  
  AIC = c(
    stats::AIC(
      linear_environmental_model
    ),
    stats::AIC(
      selected_environmental_model
    ),
    stats::AIC(
      nonlinear_environmental_model
    )
  ),
  
  BIC = c(
    stats::BIC(
      linear_environmental_model
    ),
    stats::BIC(
      selected_environmental_model
    ),
    stats::BIC(
      nonlinear_environmental_model
    )
  ),
  
  log_likelihood = c(
    as.numeric(
      stats::logLik(
        linear_environmental_model
      )
    ),
    as.numeric(
      stats::logLik(
        selected_environmental_model
      )
    ),
    as.numeric(
      stats::logLik(
        nonlinear_environmental_model
      )
    )
  )
) %>%
  
  dplyr::mutate(
    delta_AIC =
      AIC - min(AIC)
  ) %>%
  
  dplyr::arrange(
    AIC
  )


print(
  combined_model_comparison,
  width = Inf
)


# ============================================================
# LIKELIHOOD-RATIO TEST
# ============================================================

selected_model_test <- stats::anova(
  linear_environmental_model,
  selected_environmental_model
)


print(
  selected_model_test
)


# ============================================================
# SIMPLE CONVERGENCE CHECK
# ============================================================

cat(
  "Convergence code:",
  selected_environmental_model$fit$convergence,
  "\n"
)

cat(
  "Positive-definite Hessian:",
  selected_environmental_model$sdr$pdHess,
  "\n"
)


# ============================================================
# SAVE IMPORTANT RESULTS
# ============================================================

readr::write_csv(
  combined_model_comparison,
  file.path(
    environmental_models_folder,
    "combined_model_comparison.csv"
  )
)


readr::write_csv(
  as.data.frame(
    selected_model_test
  ),
  file.path(
    environmental_models_folder,
    "selected_model_likelihood_ratio_test.csv"
  )
)


saveRDS(
  selected_environmental_model,
  file.path(
    environmental_models_folder,
    "selected_environmental_model.rds"
  )
)


# ============================================================
# PART U: PREPARE CURRENT-QUARTER VECTOR MODELLING DATA
# ============================================================

# File containing the already cleaned and merged quarterly data
strategy2_vector_file <- 
  "~/Malaria_Project/02_clean_data/merged/strategy2_full_join_quarterly_2016_2025.csv"


# Create vector results folder
vector_models_folder <- 
  "~/Malaria_Project/04_results/objective2_revised/06_vector_models"

if (!dir.exists(vector_models_folder)) {
  dir.create(
    vector_models_folder,
    recursive = TRUE
  )
}


# ============================================================
# READ THE ALREADY MERGED QUARTERLY DATASET
# ============================================================

environmental_vector_data <- readr::read_csv(
  strategy2_vector_file,
  show_col_types = FALSE
)


# ============================================================
# BASIC DATA CHECKS
# ============================================================

cat("\nNumber of rows:\n")
print(nrow(environmental_vector_data))

cat("\nNumber of columns:\n")
print(ncol(environmental_vector_data))

cat("\nStudy years:\n")
print(
  range(
    environmental_vector_data$year,
    na.rm = TRUE
  )
)

cat("\nNumber of counties:\n")
print(
  dplyr::n_distinct(
    environmental_vector_data$county
  )
)


# ============================================================
# PREPARE QUARTER, COUNTY AND TIME VARIABLES
# ============================================================

environmental_vector_data <- environmental_vector_data %>%
  dplyr::mutate(
    county = stringr::str_squish(
      as.character(county)
    ),
    
    year = as.integer(year),
    
    quarter_number = as.integer(quarter)
  ) %>%
  dplyr::arrange(
    county,
    year,
    quarter_number
  ) %>%
  dplyr::group_by(county) %>%
  dplyr::mutate(
    time_index = dplyr::row_number()
  ) %>%
  dplyr::ungroup()


# ============================================================
# CREATE ENVIRONMENTAL LAG VARIABLES
# ============================================================

# Female Anopheles is NOT lagged.
# Only rainfall, temperature and humidity use the previous quarter.

environmental_vector_data <- environmental_vector_data %>%
  dplyr::group_by(county) %>%
  dplyr::arrange(
    year,
    quarter_number,
    .by_group = TRUE
  ) %>%
  dplyr::mutate(
    rainfall_lag1 = dplyr::lag(
      rainfall_mm,
      n = 1
    ),
    
    temperature_lag1 = dplyr::lag(
      temperature_c,
      n = 1
    ),
    
    humidity_lag1 = dplyr::lag(
      relative_humidity,
      n = 1
    )
  ) %>%
  dplyr::ungroup()


# ============================================================
# CREATE DOMINANT LAND-COVER CATEGORY
# ============================================================

landcover_labels <- c(
  "Barren",
  "Cropland",
  "Forest",
  "Grassland",
  "Shrub/Savanna",
  "Urban",
  "Water",
  "Wetland"
)

landcover_columns <- c(
  "barren_prop",
  "cropland_prop",
  "forest_prop",
  "grassland_prop",
  "shrub_savanna_prop",
  "urban_prop",
  "water_prop",
  "wetland_prop"
)

environmental_vector_data <- environmental_vector_data %>%
  dplyr::rowwise() %>%
  dplyr::mutate(
    dominant_landcover = {
      
      landcover_values <- dplyr::c_across(
        dplyr::all_of(
          landcover_columns
        )
      )
      
      if (
        all(
          is.na(
            landcover_values
          )
        )
      ) {
        
        NA_character_
        
      } else {
        
        landcover_values[
          is.na(
            landcover_values
          )
        ] <- -Inf
        
        landcover_labels[
          which.max(
            landcover_values
          )
        ]
      }
    }
  ) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(
    dominant_landcover = stats::relevel(
      factor(
        dominant_landcover,
        levels = landcover_labels
      ),
      ref = "Grassland"
    ),
    
    county = factor(county),
    
    quarter = factor(
      quarter_number,
      levels = c(1, 2, 3, 4)
    )
  )


# ============================================================
# CHECK FOR DUPLICATE COUNTY-QUARTERS
# ============================================================

duplicate_county_quarters <- environmental_vector_data %>%
  dplyr::count(
    county,
    year,
    quarter_number
  ) %>%
  dplyr::filter(
    n > 1
  )

cat("\nDuplicate county-quarter rows:\n")
print(
  nrow(
    duplicate_county_quarters
  )
)


# ============================================================
# CHECK VECTOR COVERAGE
# ============================================================

cat("\nTotal county-quarter observations:\n")
print(
  nrow(
    environmental_vector_data
  )
)

cat("\nObservations with vector data:\n")
print(
  sum(
    environmental_vector_data$has_vector_data == 1,
    na.rm = TRUE
  )
)

cat("\nObservations without vector data:\n")
print(
  sum(
    environmental_vector_data$has_vector_data == 0,
    na.rm = TRUE
  )
)

cat("\nPercentage with vector data:\n")
print(
  round(
    mean(
      environmental_vector_data$has_vector_data == 1,
      na.rm = TRUE
    ) * 100,
    2
  )
)


# ============================================================
# CHECK FEMALE ANOPHELES ABUNDANCE
# ============================================================

cat("\nFemale Anopheles abundance summary:\n")
print(
  summary(
    environmental_vector_data$female_anopheles
  )
)

cat("\nObserved zero female Anopheles values:\n")
print(
  sum(
    environmental_vector_data$female_anopheles == 0,
    na.rm = TRUE
  )
)

cat("\nMissing female Anopheles values:\n")
print(
  sum(
    is.na(
      environmental_vector_data$female_anopheles
    )
  )
)


# ============================================================
# VECTOR COVERAGE BY COUNTY
# ============================================================

vector_coverage_by_county <- environmental_vector_data %>%
  dplyr::group_by(county) %>%
  dplyr::summarise(
    total_quarters = dplyr::n(),
    
    quarters_with_vector_data = sum(
      has_vector_data == 1,
      na.rm = TRUE
    ),
    
    percentage_with_vector_data = round(
      mean(
        has_vector_data == 1,
        na.rm = TRUE
      ) * 100,
      2
    ),
    
    total_vector_records = sum(
      vector_records_or_collections,
      na.rm = TRUE
    ),
    
    first_vector_year = dplyr::if_else(
      any(
        has_vector_data == 1,
        na.rm = TRUE
      ),
      min(
        year[
          has_vector_data == 1
        ],
        na.rm = TRUE
      ),
      NA_integer_
    ),
    
    last_vector_year = dplyr::if_else(
      any(
        has_vector_data == 1,
        na.rm = TRUE
      ),
      max(
        year[
          has_vector_data == 1
        ],
        na.rm = TRUE
      ),
      NA_integer_
    ),
    
    .groups = "drop"
  ) %>%
  dplyr::arrange(
    dplyr::desc(
      quarters_with_vector_data
    )
  )

print(
  vector_coverage_by_county,
  width = Inf
)


# ============================================================
# VECTOR COVERAGE BY YEAR
# ============================================================

vector_coverage_by_year <- environmental_vector_data %>%
  dplyr::group_by(year) %>%
  dplyr::summarise(
    counties_with_vector_data = dplyr::n_distinct(
      county[
        has_vector_data == 1
      ]
    ),
    
    county_quarters_with_vector_data = sum(
      has_vector_data == 1,
      na.rm = TRUE
    ),
    
    total_vector_records = sum(
      vector_records_or_collections,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) %>%
  dplyr::arrange(year)

print(
  vector_coverage_by_year,
  width = Inf
)


# ============================================================
# CREATE VECTOR MODELLING DATA
# ============================================================

# This dataset keeps observations with:
# 1. observed current-quarter female Anopheles abundance;
# 2. complete environmental predictors;
# 3. malaria case data;
# 4. care-seeking-adjusted population offset.
#
# Malaria prevalence is retained in the source dataset for
# later endemicity comparison, but it is not required here
# because it is not used as a predictor in the primary
# Objective 2 models.

vector_model_data <- environmental_vector_data %>%
  dplyr::filter(
    has_vector_data == 1,
    !is.na(female_anopheles),
    !is.na(rainfall_lag1),
    !is.na(temperature_lag1),
    !is.na(humidity_lag1),
    !is.na(ndvi),
    !is.na(dominant_landcover),
    !is.na(malaria_cases),
    !is.na(log_population_seeking_care)
  ) %>%
  dplyr::arrange(
    county,
    year,
    quarter_number
  )

# ============================================================
# CHECK FINAL VECTOR MODELLING DATA
# ============================================================

cat("\nFinal observations available for vector modelling:\n")
print(
  nrow(
    vector_model_data
  )
)

cat("\nCounties represented in vector modelling data:\n")
print(
  dplyr::n_distinct(
    vector_model_data$county
  )
)

cat("\nFemale Anopheles summary in modelling data:\n")
print(
  summary(
    vector_model_data$female_anopheles
  )
)


# ============================================================
# AVAILABLE VECTOR QUARTERS BY COUNTY
# ============================================================

vector_quarters_by_county <- vector_model_data %>%
  dplyr::count(
    county,
    name = "available_quarters"
  ) %>%
  dplyr::arrange(
    dplyr::desc(
      available_quarters
    )
  )

print(
  vector_quarters_by_county,
  width = Inf
)


# ============================================================
# SAVE IMPORTANT OUTPUTS
# ============================================================

readr::write_csv(
  vector_coverage_by_county,
  file.path(
    vector_models_folder,
    "vector_coverage_by_county.csv"
  )
)

readr::write_csv(
  vector_coverage_by_year,
  file.path(
    vector_models_folder,
    "vector_coverage_by_year.csv"
  )
)

readr::write_csv(
  vector_model_data,
  file.path(
    vector_models_folder,
    "vector_model_data.csv"
  )
)

readr::write_csv(
  vector_quarters_by_county,
  file.path(
    vector_models_folder,
    "vector_quarters_by_county.csv"
  )
)


# ============================================================
# PART V: FIT AND COMPARE VECTOR MODELS
# ============================================================

# Purpose:
# Assess whether observed current-quarter female Anopheles
# abundance adds explanatory value to the malaria-incidence
# model beyond the environmental predictors.
#
# Malaria prevalence is not included as a predictor in the
# primary Objective 2 analysis.
#
# The health-seeking-adjusted population remains the offset.


# ============================================================
# CHECK OBSERVATIONS USED
# ============================================================

cat(
  "\nObservations used in both models:\n"
)

print(
  nrow(
    vector_model_data
  )
)


cat(
  "\nCounties represented:\n"
)

print(
  dplyr::n_distinct(
    vector_model_data$county
  )
)


# ============================================================
# CREATE LOG-TRANSFORMED FEMALE ANOPHELES ABUNDANCE
# ============================================================

vector_model_data <- vector_model_data %>%
  dplyr::mutate(
    log1p_female_anopheles =
      log1p(
        female_anopheles
      )
  )


cat(
  "\nFemale Anopheles abundance summary:\n"
)

print(
  summary(
    vector_model_data$female_anopheles
  )
)


cat(
  "\nLog1p-transformed female Anopheles summary:\n"
)

print(
  summary(
    vector_model_data$log1p_female_anopheles
  )
)


# ============================================================
# ENVIRONMENTAL-ONLY MODEL ON THE OBSERVED VECTOR SUBSET
# ============================================================

vector_subset_environmental_model <-
  glmmTMB::glmmTMB(
    malaria_cases ~
      splines::ns(
        rainfall_lag1,
        df = 3
      ) +
      splines::ns(
        temperature_lag1,
        df = 3
      ) +
      humidity_lag1 +
      splines::ns(
        ndvi,
        df = 3
      ) +
      dominant_landcover +
      quarter +
      splines::ns(
        time_index,
        df = 3
      ) +
      (1 | county) +
      offset(
        log_population_seeking_care
      ),
    
    family =
      glmmTMB::nbinom2(
        link = "log"
      ),
    
    data =
      vector_model_data
  )


# ============================================================
# ENVIRONMENTAL PLUS FEMALE ANOPHELES MODEL
# ============================================================

environmental_vector_model <-
  glmmTMB::glmmTMB(
    malaria_cases ~
      splines::ns(
        rainfall_lag1,
        df = 3
      ) +
      splines::ns(
        temperature_lag1,
        df = 3
      ) +
      humidity_lag1 +
      splines::ns(
        ndvi,
        df = 3
      ) +
      dominant_landcover +
      log1p_female_anopheles +
      quarter +
      splines::ns(
        time_index,
        df = 3
      ) +
      (1 | county) +
      offset(
        log_population_seeking_care
      ),
    
    family =
      glmmTMB::nbinom2(
        link = "log"
      ),
    
    data =
      vector_model_data
  )


# ============================================================
# DISPLAY COMBINED MODEL
# ============================================================

summary(
  environmental_vector_model
)


# ============================================================
# COMPARE MODEL FIT
# ============================================================

vector_model_comparison <-
  tibble::tibble(
    model = c(
      "Environmental only",
      "Environmental + female Anopheles"
    ),
    
    observations = c(
      stats::nobs(
        vector_subset_environmental_model
      ),
      
      stats::nobs(
        environmental_vector_model
      )
    ),
    
    AIC = c(
      stats::AIC(
        vector_subset_environmental_model
      ),
      
      stats::AIC(
        environmental_vector_model
      )
    ),
    
    BIC = c(
      stats::BIC(
        vector_subset_environmental_model
      ),
      
      stats::BIC(
        environmental_vector_model
      )
    ),
    
    log_likelihood = c(
      as.numeric(
        stats::logLik(
          vector_subset_environmental_model
        )
      ),
      
      as.numeric(
        stats::logLik(
          environmental_vector_model
        )
      )
    )
  ) %>%
  
  dplyr::mutate(
    delta_AIC =
      AIC - min(AIC)
  ) %>%
  
  dplyr::arrange(
    AIC
  )


print(
  vector_model_comparison,
  width = Inf
)


# ============================================================
# LIKELIHOOD-RATIO TEST
# ============================================================

vector_likelihood_ratio_test <-
  stats::anova(
    vector_subset_environmental_model,
    environmental_vector_model
  )


print(
  vector_likelihood_ratio_test
)


# ============================================================
# EXTRACT FEMALE ANOPHELES EFFECT
# ============================================================

vector_coefficient_table <-
  broom.mixed::tidy(
    environmental_vector_model,
    effects = "fixed",
    component = "cond",
    conf.int = TRUE
  ) %>%
  
  dplyr::filter(
    term ==
      "log1p_female_anopheles"
  ) %>%
  
  dplyr::mutate(
    incidence_rate_ratio =
      exp(
        estimate
      ),
    
    lower_IRR =
      exp(
        conf.low
      ),
    
    upper_IRR =
      exp(
        conf.high
      )
  ) %>%
  
  dplyr::select(
    term,
    estimate,
    std.error,
    statistic,
    p.value,
    conf.low,
    conf.high,
    incidence_rate_ratio,
    lower_IRR,
    upper_IRR
  )


print(
  vector_coefficient_table,
  width = Inf
)


# ============================================================
# CONVERGENCE CHECKS
# ============================================================

vector_model_convergence <-
  tibble::tibble(
    model = c(
      "Environmental only",
      "Environmental + female Anopheles"
    ),
    
    convergence_code = c(
      vector_subset_environmental_model$
        fit$convergence,
      
      environmental_vector_model$
        fit$convergence
    ),
    
    positive_definite_hessian = c(
      vector_subset_environmental_model$
        sdr$pdHess,
      
      environmental_vector_model$
        sdr$pdHess
    )
  )


print(
  vector_model_convergence,
  width = Inf
)


# ============================================================
# SAVE IMPORTANT RESULTS
# ============================================================

readr::write_csv(
  vector_model_comparison,
  file.path(
    vector_models_folder,
    "vector_model_comparison.csv"
  )
)


readr::write_csv(
  as.data.frame(
    vector_likelihood_ratio_test
  ),
  file.path(
    vector_models_folder,
    "vector_likelihood_ratio_test.csv"
  )
)


readr::write_csv(
  vector_coefficient_table,
  file.path(
    vector_models_folder,
    "female_anopheles_effect.csv"
  )
)


readr::write_csv(
  vector_model_convergence,
  file.path(
    vector_models_folder,
    "vector_model_convergence.csv"
  )
)


readr::write_csv(
  vector_model_data,
  file.path(
    vector_models_folder,
    "vector_model_data_with_log1p_abundance.csv"
  )
)


saveRDS(
  vector_subset_environmental_model,
  file.path(
    vector_models_folder,
    "vector_subset_environmental_model.rds"
  )
)


saveRDS(
  environmental_vector_model,
  file.path(
    vector_models_folder,
    "environmental_vector_model.rds"
  )
)

# ============================================================
# PART W: PLOT THE EFFECT OF FEMALE ANOPHELES ABUNDANCE
# ============================================================

# Purpose:
# Visualise the adjusted association between current-quarter
# female Anopheles abundance and malaria incidence while holding
# the other model predictors at representative values.
#
# Malaria prevalence is not included because it is not part of
# the primary Objective 2 malaria-incidence model.


# ============================================================
# SET TYPICAL VALUES FOR THE OTHER PREDICTORS
# ============================================================

typical_rainfall <- median(
  vector_model_data$rainfall_lag1,
  na.rm = TRUE
)

typical_temperature <- median(
  vector_model_data$temperature_lag1,
  na.rm = TRUE
)

typical_humidity <- median(
  vector_model_data$humidity_lag1,
  na.rm = TRUE
)

typical_ndvi <- median(
  vector_model_data$ndvi,
  na.rm = TRUE
)

typical_time <- median(
  vector_model_data$time_index,
  na.rm = TRUE
)


# ============================================================
# CREATE FEMALE ANOPHELES PREDICTION VALUES
# ============================================================

female_anopheles_values <- seq(
  from = min(
    vector_model_data$female_anopheles,
    na.rm = TRUE
  ),
  
  to = max(
    vector_model_data$female_anopheles,
    na.rm = TRUE
  ),
  
  length.out = 300
)


# ============================================================
# CREATE PREDICTION DATA
# ============================================================

female_anopheles_predictions <- tibble::tibble(
  female_anopheles = female_anopheles_values,
  
  log1p_female_anopheles = log1p(
    female_anopheles_values
  ),
  
  rainfall_lag1 = typical_rainfall,
  
  temperature_lag1 = typical_temperature,
  
  humidity_lag1 = typical_humidity,
  
  ndvi = typical_ndvi,
  
  dominant_landcover = factor(
    "Grassland",
    levels = levels(
      vector_model_data$dominant_landcover
    )
  ),
  
  quarter = factor(
    "1",
    levels = levels(
      vector_model_data$quarter
    )
  ),
  
  time_index = typical_time,
  
  county = factor(
    levels(
      vector_model_data$county
    )[1],
    levels = levels(
      vector_model_data$county
    )
  ),
  
  # Standardise predictions to 1,000
  # care-seeking-adjusted population
  log_population_seeking_care = log(
    1000
  )
)


# ============================================================
# GENERATE PREDICTIONS AND CONFIDENCE INTERVALS
# ============================================================

female_anopheles_prediction_results <- predict(
  environmental_vector_model,
  newdata = female_anopheles_predictions,
  type = "link",
  se.fit = TRUE,
  re.form = NA
)


female_anopheles_predictions <-
  female_anopheles_predictions %>%
  dplyr::mutate(
    predicted_cases_per_1000 = exp(
      female_anopheles_prediction_results$fit
    ),
    
    lower_ci = exp(
      female_anopheles_prediction_results$fit -
        1.96 *
        female_anopheles_prediction_results$se.fit
    ),
    
    upper_ci = exp(
      female_anopheles_prediction_results$fit +
        1.96 *
        female_anopheles_prediction_results$se.fit
    )
  )


# ============================================================
# CREATE FEMALE ANOPHELES EFFECT PLOT
# ============================================================

female_anopheles_plot <- ggplot2::ggplot(
  female_anopheles_predictions,
  ggplot2::aes(
    x = female_anopheles,
    y = predicted_cases_per_1000
  )
) +
  
  ggplot2::geom_ribbon(
    ggplot2::aes(
      ymin = lower_ci,
      ymax = upper_ci
    ),
    alpha = 0.20
  ) +
  
  ggplot2::geom_line(
    linewidth = 1
  ) +
  
  ggplot2::geom_rug(
    data = vector_model_data,
    ggplot2::aes(
      x = female_anopheles
    ),
    inherit.aes = FALSE,
    sides = "b",
    alpha = 0.25
  ) +
  
  ggplot2::scale_x_continuous(
    expand = ggplot2::expansion(
      mult = c(
        0.02,
        0.10
      )
    )
  ) +
  
  ggplot2::scale_y_continuous(
    expand = ggplot2::expansion(
      mult = c(
        0.02,
        0.10
      )
    )
  ) +
  
  ggplot2::labs(
    title =
      "Predicted effect of female Anopheles abundance",
    
    subtitle =
      "Current-quarter female Anopheles abundance",
    
    x =
      "Female Anopheles abundance",
    
    y =
      "Predicted malaria cases per 1,000 care-seeking-adjusted population"
  ) +
  
  ggplot2::theme_minimal()


print(
  female_anopheles_plot
)


# ============================================================
# SAVE PREDICTION DATA
# ============================================================

readr::write_csv(
  female_anopheles_predictions,
  file.path(
    vector_models_folder,
    "female_anopheles_predictions.csv"
  )
)


# ============================================================
# SAVE THE PLOT
# ============================================================

ggplot2::ggsave(
  filename = file.path(
    plots_folder,
    "female_anopheles_effect_plot.png"
  ),
  
  plot =
    female_anopheles_plot,
  
  width = 10,
  
  height = 6,
  
  dpi = 300
)


# ============================================================
# PART X: FIT THE FEMALE ANOPHELES PREDICTION MODEL
# ============================================================

# ============================================================
# PREPARE OBSERVED VECTOR DATA
# ============================================================

vector_prediction_data <- vector_model_data %>%
  dplyr::mutate(
    county = factor(county),
    
    quarter = factor(
      quarter,
      levels = c(1, 2, 3, 4)
    ),
    
    dominant_landcover = stats::relevel(
      factor(dominant_landcover),
      ref = "Grassland"
    ),
    
    female_anopheles = as.numeric(
      female_anopheles
    )
  ) %>%
  dplyr::filter(
    !is.na(female_anopheles),
    !is.na(rainfall_mm),
    !is.na(temperature_c),
    !is.na(relative_humidity),
    !is.na(ndvi),
    !is.na(dominant_landcover),
    !is.na(quarter),
    !is.na(time_index)
  )


# ============================================================
# CHECK DATA USED IN THE PREDICTION MODEL
# ============================================================

vector_prediction_data_summary <- tibble::tibble(
  observations = nrow(
    vector_prediction_data
  ),
  
  counties = dplyr::n_distinct(
    vector_prediction_data$county
  ),
  
  minimum_female_anopheles = min(
    vector_prediction_data$female_anopheles,
    na.rm = TRUE
  ),
  
  first_quartile_female_anopheles = stats::quantile(
    vector_prediction_data$female_anopheles,
    0.25,
    na.rm = TRUE
  ),
  
  median_female_anopheles = median(
    vector_prediction_data$female_anopheles,
    na.rm = TRUE
  ),
  
  mean_female_anopheles = mean(
    vector_prediction_data$female_anopheles,
    na.rm = TRUE
  ),
  
  third_quartile_female_anopheles = stats::quantile(
    vector_prediction_data$female_anopheles,
    0.75,
    na.rm = TRUE
  ),
  
  maximum_female_anopheles = max(
    vector_prediction_data$female_anopheles,
    na.rm = TRUE
  )
)

print(
  vector_prediction_data_summary,
  width = Inf
)


# ============================================================
# FIT NEGATIVE BINOMIAL FEMALE ANOPHELES MODEL
# ============================================================

female_anopheles_prediction_model <- glmmTMB::glmmTMB(
  female_anopheles ~
    rainfall_mm +
    temperature_c +
    relative_humidity +
    ndvi +
    dominant_landcover +
    quarter +
    splines::ns(time_index, df = 3) +
    (1 | county),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = vector_prediction_data
)


# ============================================================
# DISPLAY MODEL RESULTS
# ============================================================

summary(
  female_anopheles_prediction_model
)


# ============================================================
# MODEL INFORMATION
# ============================================================

female_anopheles_prediction_model_information <- tibble::tibble(
  observations = stats::nobs(
    female_anopheles_prediction_model
  ),
  
  counties = dplyr::n_distinct(
    vector_prediction_data$county
  ),
  
  AIC = stats::AIC(
    female_anopheles_prediction_model
  ),
  
  BIC = stats::BIC(
    female_anopheles_prediction_model
  ),
  
  log_likelihood = as.numeric(
    stats::logLik(
      female_anopheles_prediction_model
    )
  ),
  
  dispersion_parameter = sigma(
    female_anopheles_prediction_model
  ),
  
  convergence_code =
    female_anopheles_prediction_model$fit$convergence,
  
  positive_definite_hessian =
    female_anopheles_prediction_model$sdr$pdHess
)

print(
  female_anopheles_prediction_model_information,
  width = Inf
)


# ============================================================
# EXTRACT FIXED-EFFECT ESTIMATES
# ============================================================

female_anopheles_prediction_coefficients <- broom.mixed::tidy(
  female_anopheles_prediction_model,
  effects = "fixed",
  component = "cond",
  conf.int = TRUE
) %>%
  dplyr::mutate(
    abundance_ratio = exp(estimate),
    lower_abundance_ratio = exp(conf.low),
    upper_abundance_ratio = exp(conf.high)
  )

print(
  female_anopheles_prediction_coefficients,
  width = Inf
)


# ============================================================
# CREATE FITTED VALUES
# ============================================================

vector_prediction_data <- vector_prediction_data %>%
  dplyr::mutate(
    observed_female_anopheles =
      female_anopheles,
    
    fitted_female_anopheles = predict(
      female_anopheles_prediction_model,
      type = "response"
    )
  )


# ============================================================
# SAVE IMPORTANT OUTPUTS
# ============================================================

readr::write_csv(
  vector_prediction_data_summary,
  file.path(
    vector_models_folder,
    "vector_prediction_data_summary.csv"
  )
)

readr::write_csv(
  female_anopheles_prediction_model_information,
  file.path(
    vector_models_folder,
    "female_anopheles_prediction_model_information.csv"
  )
)

readr::write_csv(
  female_anopheles_prediction_coefficients,
  file.path(
    vector_models_folder,
    "female_anopheles_prediction_coefficients.csv"
  )
)

readr::write_csv(
  vector_prediction_data,
  file.path(
    vector_models_folder,
    "vector_prediction_data_with_fitted_values.csv"
  )
)

saveRDS(
  female_anopheles_prediction_model,
  file.path(
    vector_models_folder,
    "female_anopheles_prediction_model.rds"
  )
)

# ============================================================
# PART Y: ASSESS NONLINEAR ENVIRONMENTAL EFFECTS
# ============================================================

# Baseline model already fitted:
# female_anopheles_prediction_model


# ============================================================
# 1. NONLINEAR RAINFALL MODEL
# ============================================================

female_anopheles_rainfall_nonlinear <- glmmTMB::glmmTMB(
  female_anopheles ~
    splines::ns(rainfall_mm, df = 3) +
    temperature_c +
    relative_humidity +
    ndvi +
    dominant_landcover +
    quarter +
    splines::ns(time_index, df = 3) +
    (1 | county),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = vector_prediction_data
)


# ============================================================
# 2. NONLINEAR TEMPERATURE MODEL
# ============================================================

female_anopheles_temperature_nonlinear <- glmmTMB::glmmTMB(
  female_anopheles ~
    rainfall_mm +
    splines::ns(temperature_c, df = 3) +
    relative_humidity +
    ndvi +
    dominant_landcover +
    quarter +
    splines::ns(time_index, df = 3) +
    (1 | county),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = vector_prediction_data
)


# ============================================================
# 3. NONLINEAR HUMIDITY MODEL
# ============================================================

female_anopheles_humidity_nonlinear <- glmmTMB::glmmTMB(
  female_anopheles ~
    rainfall_mm +
    temperature_c +
    splines::ns(relative_humidity, df = 3) +
    ndvi +
    dominant_landcover +
    quarter +
    splines::ns(time_index, df = 3) +
    (1 | county),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = vector_prediction_data
)


# ============================================================
# 4. NONLINEAR NDVI MODEL
# ============================================================

female_anopheles_ndvi_nonlinear <- glmmTMB::glmmTMB(
  female_anopheles ~
    rainfall_mm +
    temperature_c +
    relative_humidity +
    splines::ns(ndvi, df = 3) +
    dominant_landcover +
    quarter +
    splines::ns(time_index, df = 3) +
    (1 | county),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = vector_prediction_data
)


# ============================================================
# COMPARE AIC VALUES
# ============================================================

female_anopheles_nonlinearity_aic <- tibble::tibble(
  model = c(
    "All environmental effects linear",
    "Rainfall nonlinear",
    "Temperature nonlinear",
    "Humidity nonlinear",
    "NDVI nonlinear"
  ),
  
  AIC = c(
    AIC(female_anopheles_prediction_model),
    AIC(female_anopheles_rainfall_nonlinear),
    AIC(female_anopheles_temperature_nonlinear),
    AIC(female_anopheles_humidity_nonlinear),
    AIC(female_anopheles_ndvi_nonlinear)
  ),
  
  BIC = c(
    BIC(female_anopheles_prediction_model),
    BIC(female_anopheles_rainfall_nonlinear),
    BIC(female_anopheles_temperature_nonlinear),
    BIC(female_anopheles_humidity_nonlinear),
    BIC(female_anopheles_ndvi_nonlinear)
  )
) %>%
  dplyr::mutate(
    delta_AIC = AIC - min(AIC)
  ) %>%
  dplyr::arrange(AIC)

print(
  female_anopheles_nonlinearity_aic,
  width = Inf
)


# ============================================================
# LIKELIHOOD-RATIO TESTS
# ============================================================

rainfall_nonlinearity_test <- anova(
  female_anopheles_prediction_model,
  female_anopheles_rainfall_nonlinear
)

temperature_nonlinearity_test <- anova(
  female_anopheles_prediction_model,
  female_anopheles_temperature_nonlinear
)

humidity_nonlinearity_test <- anova(
  female_anopheles_prediction_model,
  female_anopheles_humidity_nonlinear
)

ndvi_nonlinearity_test <- anova(
  female_anopheles_prediction_model,
  female_anopheles_ndvi_nonlinear
)


print(rainfall_nonlinearity_test)
print(temperature_nonlinearity_test)
print(humidity_nonlinearity_test)
print(ndvi_nonlinearity_test)


# ============================================================
# CREATE SUMMARY TABLE
# ============================================================

female_anopheles_nonlinearity_results <- tibble::tibble(
  predictor = c(
    "Rainfall",
    "Temperature",
    "Humidity",
    "NDVI"
  ),
  
  linear_AIC = rep(
    AIC(female_anopheles_prediction_model),
    4
  ),
  
  nonlinear_AIC = c(
    AIC(female_anopheles_rainfall_nonlinear),
    AIC(female_anopheles_temperature_nonlinear),
    AIC(female_anopheles_humidity_nonlinear),
    AIC(female_anopheles_ndvi_nonlinear)
  ),
  
  AIC_improvement = linear_AIC - nonlinear_AIC,
  
  likelihood_ratio_p_value = c(
    rainfall_nonlinearity_test$`Pr(>Chisq)`[2],
    temperature_nonlinearity_test$`Pr(>Chisq)`[2],
    humidity_nonlinearity_test$`Pr(>Chisq)`[2],
    ndvi_nonlinearity_test$`Pr(>Chisq)`[2]
  )
) %>%
  dplyr::mutate(
    nonlinear_supported =
      AIC_improvement >= 2 &
      likelihood_ratio_p_value < 0.05
  )

print(
  female_anopheles_nonlinearity_results,
  width = Inf
)


# ============================================================
# CHECK MODEL CONVERGENCE
# ============================================================

female_anopheles_nonlinearity_convergence <- tibble::tibble(
  model = c(
    "Linear baseline",
    "Rainfall nonlinear",
    "Temperature nonlinear",
    "Humidity nonlinear",
    "NDVI nonlinear"
  ),
  
  convergence_code = c(
    female_anopheles_prediction_model$fit$convergence,
    female_anopheles_rainfall_nonlinear$fit$convergence,
    female_anopheles_temperature_nonlinear$fit$convergence,
    female_anopheles_humidity_nonlinear$fit$convergence,
    female_anopheles_ndvi_nonlinear$fit$convergence
  ),
  
  positive_definite_hessian = c(
    female_anopheles_prediction_model$sdr$pdHess,
    female_anopheles_rainfall_nonlinear$sdr$pdHess,
    female_anopheles_temperature_nonlinear$sdr$pdHess,
    female_anopheles_humidity_nonlinear$sdr$pdHess,
    female_anopheles_ndvi_nonlinear$sdr$pdHess
  )
)

print(
  female_anopheles_nonlinearity_convergence,
  width = Inf
)


# ============================================================
# SAVE RESULTS
# ============================================================

readr::write_csv(
  female_anopheles_nonlinearity_aic,
  file.path(
    vector_models_folder,
    "female_anopheles_nonlinearity_aic.csv"
  )
)

readr::write_csv(
  female_anopheles_nonlinearity_results,
  file.path(
    vector_models_folder,
    "female_anopheles_nonlinearity_results.csv"
  )
)

readr::write_csv(
  female_anopheles_nonlinearity_convergence,
  file.path(
    vector_models_folder,
    "female_anopheles_nonlinearity_convergence.csv"
  )
)


# ============================================================
# PART Z: SELECT THE FINAL FEMALE ANOPHELES MODEL
# ============================================================


# ============================================================
# MODEL 1:
# NDVI NONLINEAR, HUMIDITY LINEAR
# ============================================================

female_anopheles_ndvi_selected_model <- glmmTMB::glmmTMB(
  female_anopheles ~
    rainfall_mm +
    temperature_c +
    relative_humidity +
    splines::ns(ndvi, df = 3) +
    dominant_landcover +
    quarter +
    splines::ns(time_index, df = 3) +
    (1 | county),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = vector_prediction_data
)


# ============================================================
# MODEL 2:
# NDVI AND HUMIDITY BOTH NONLINEAR
# ============================================================

female_anopheles_ndvi_humidity_model <- glmmTMB::glmmTMB(
  female_anopheles ~
    rainfall_mm +
    temperature_c +
    splines::ns(relative_humidity, df = 3) +
    splines::ns(ndvi, df = 3) +
    dominant_landcover +
    quarter +
    splines::ns(time_index, df = 3) +
    (1 | county),
  
  family = glmmTMB::nbinom2(
    link = "log"
  ),
  
  data = vector_prediction_data
)


# ============================================================
# COMPARE THE THREE IMPORTANT MODELS
# ============================================================

female_anopheles_final_model_comparison <- tibble::tibble(
  model = c(
    "All environmental variables linear",
    "NDVI nonlinear, humidity linear",
    "NDVI and humidity nonlinear"
  ),
  
  AIC = c(
    AIC(female_anopheles_prediction_model),
    AIC(female_anopheles_ndvi_selected_model),
    AIC(female_anopheles_ndvi_humidity_model)
  ),
  
  BIC = c(
    BIC(female_anopheles_prediction_model),
    BIC(female_anopheles_ndvi_selected_model),
    BIC(female_anopheles_ndvi_humidity_model)
  ),
  
  log_likelihood = c(
    as.numeric(logLik(female_anopheles_prediction_model)),
    as.numeric(logLik(female_anopheles_ndvi_selected_model)),
    as.numeric(logLik(female_anopheles_ndvi_humidity_model))
  )
) %>%
  dplyr::mutate(
    delta_AIC = AIC - min(AIC),
    delta_BIC = BIC - min(BIC)
  ) %>%
  dplyr::arrange(AIC)

print(
  female_anopheles_final_model_comparison,
  width = Inf
)


# ============================================================
# TEST WHETHER NONLINEAR HUMIDITY ADDS VALUE
# AFTER NDVI IS ALREADY NONLINEAR
# ============================================================

humidity_after_ndvi_test <- anova(
  female_anopheles_ndvi_selected_model,
  female_anopheles_ndvi_humidity_model
)

print(
  humidity_after_ndvi_test
)


# ============================================================
# CHECK CONVERGENCE
# ============================================================

female_anopheles_final_model_convergence <- tibble::tibble(
  model = c(
    "NDVI nonlinear, humidity linear",
    "NDVI and humidity nonlinear"
  ),
  
  convergence_code = c(
    female_anopheles_ndvi_selected_model$fit$convergence,
    female_anopheles_ndvi_humidity_model$fit$convergence
  ),
  
  positive_definite_hessian = c(
    female_anopheles_ndvi_selected_model$sdr$pdHess,
    female_anopheles_ndvi_humidity_model$sdr$pdHess
  )
)

print(
  female_anopheles_final_model_convergence,
  width = Inf
)


# ============================================================
# SAVE COMPARISON RESULTS
# ============================================================

readr::write_csv(
  female_anopheles_final_model_comparison,
  file.path(
    vector_models_folder,
    "female_anopheles_final_model_comparison.csv"
  )
)

readr::write_csv(
  female_anopheles_final_model_convergence,
  file.path(
    vector_models_folder,
    "female_anopheles_final_model_convergence.csv"
  )
)







# ============================================================
# PART AA: VALIDATE THE SELECTED FEMALE ANOPHELES MODEL
# ============================================================

vector_models_folder <-
  "~/Malaria_Project/04_results/objective2_revised/06_vector_models"


# ============================================================
# SET THE SELECTED MODEL
# ============================================================

female_anopheles_final_prediction_model <-
  female_anopheles_ndvi_selected_model


# ============================================================
# CREATE FIVE VALIDATION FOLDS WITHIN EACH COUNTY
# ============================================================

set.seed(123)

vector_validation_data <- vector_prediction_data %>%
  dplyr::group_by(county) %>%
  dplyr::mutate(
    validation_fold = sample(
      rep(
        1:5,
        length.out = dplyr::n()
      )
    )
  ) %>%
  dplyr::ungroup()


# ============================================================
# CHECK NUMBER OF OBSERVATIONS IN EACH FOLD
# ============================================================

validation_fold_summary <- vector_validation_data %>%
  dplyr::count(
    validation_fold,
    name = "observations"
  )

print(
  validation_fold_summary,
  width = Inf
)


# ============================================================
# FIVE-FOLD CROSS-VALIDATION
# ============================================================

female_anopheles_cross_validation <- purrr::map_dfr(
  1:5,
  
  function(current_fold) {
    
    training_data <- vector_validation_data %>%
      dplyr::filter(
        validation_fold != current_fold
      )
    
    testing_data <- vector_validation_data %>%
      dplyr::filter(
        validation_fold == current_fold
      )
    
    fold_model <- glmmTMB::glmmTMB(
      female_anopheles ~
        rainfall_mm +
        temperature_c +
        relative_humidity +
        splines::ns(ndvi, df = 3) +
        dominant_landcover +
        quarter +
        splines::ns(time_index, df = 3) +
        (1 | county),
      
      family = glmmTMB::nbinom2(
        link = "log"
      ),
      
      data = training_data
    )
    
    fold_predictions <- predict(
      fold_model,
      newdata = testing_data,
      type = "response",
      allow.new.levels = TRUE
    )
    
    tibble::tibble(
      validation_fold = current_fold,
      
      county = testing_data$county,
      
      year = testing_data$year,
      
      quarter = testing_data$quarter,
      
      observed_female_anopheles =
        testing_data$female_anopheles,
      
      predicted_female_anopheles =
        as.numeric(fold_predictions),
      
      convergence_code =
        fold_model$fit$convergence,
      
      positive_definite_hessian =
        fold_model$sdr$pdHess
    )
  }
)


# ============================================================
# CHECK CONVERGENCE FOR EACH VALIDATION MODEL
# ============================================================

female_anopheles_validation_convergence <-
  female_anopheles_cross_validation %>%
  dplyr::distinct(
    validation_fold,
    convergence_code,
    positive_definite_hessian
  ) %>%
  dplyr::arrange(
    validation_fold
  )

print(
  female_anopheles_validation_convergence,
  width = Inf
)


# ============================================================
# CALCULATE OVERALL VALIDATION METRICS
# ============================================================

female_anopheles_validation_metrics <-
  female_anopheles_cross_validation %>%
  dplyr::summarise(
    observations = dplyr::n(),
    
    mean_observed = mean(
      observed_female_anopheles,
      na.rm = TRUE
    ),
    
    mean_predicted = mean(
      predicted_female_anopheles,
      na.rm = TRUE
    ),
    
    mean_error = mean(
      predicted_female_anopheles -
        observed_female_anopheles,
      na.rm = TRUE
    ),
    
    MAE = mean(
      abs(
        predicted_female_anopheles -
          observed_female_anopheles
      ),
      na.rm = TRUE
    ),
    
    RMSE = sqrt(
      mean(
        (
          predicted_female_anopheles -
            observed_female_anopheles
        )^2,
        na.rm = TRUE
      )
    ),
    
    log_MAE = mean(
      abs(
        log1p(predicted_female_anopheles) -
          log1p(observed_female_anopheles)
      ),
      na.rm = TRUE
    ),
    
    log_RMSE = sqrt(
      mean(
        (
          log1p(predicted_female_anopheles) -
            log1p(observed_female_anopheles)
        )^2,
        na.rm = TRUE
      )
    ),
    
    pearson_correlation = stats::cor(
      observed_female_anopheles,
      predicted_female_anopheles,
      method = "pearson",
      use = "complete.obs"
    ),
    
    spearman_correlation = stats::cor(
      observed_female_anopheles,
      predicted_female_anopheles,
      method = "spearman",
      use = "complete.obs"
    )
  )

print(
  female_anopheles_validation_metrics,
  width = Inf
)


# ============================================================
# CALCULATE VALIDATION METRICS BY FOLD
# ============================================================

female_anopheles_validation_by_fold <-
  female_anopheles_cross_validation %>%
  dplyr::group_by(
    validation_fold
  ) %>%
  dplyr::summarise(
    observations = dplyr::n(),
    
    MAE = mean(
      abs(
        predicted_female_anopheles -
          observed_female_anopheles
      ),
      na.rm = TRUE
    ),
    
    RMSE = sqrt(
      mean(
        (
          predicted_female_anopheles -
            observed_female_anopheles
        )^2,
        na.rm = TRUE
      )
    ),
    
    log_RMSE = sqrt(
      mean(
        (
          log1p(predicted_female_anopheles) -
            log1p(observed_female_anopheles)
        )^2,
        na.rm = TRUE
      )
    ),
    
    spearman_correlation = stats::cor(
      observed_female_anopheles,
      predicted_female_anopheles,
      method = "spearman",
      use = "complete.obs"
    ),
    
    .groups = "drop"
  )

print(
  female_anopheles_validation_by_fold,
  width = Inf
)


# ============================================================
# CREATE OBSERVED-VERSUS-PREDICTED PLOT
# ============================================================

female_anopheles_validation_plot <-
  ggplot2::ggplot(
    female_anopheles_cross_validation,
    ggplot2::aes(
      x = observed_female_anopheles,
      y = predicted_female_anopheles
    )
  ) +
  ggplot2::geom_point(
    alpha = 0.65
  ) +
  ggplot2::geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed"
  ) +
  ggplot2::scale_x_continuous(
    trans = "log1p"
  ) +
  ggplot2::scale_y_continuous(
    trans = "log1p"
  ) +
  ggplot2::labs(
    title = "Observed versus predicted female Anopheles abundance",
    subtitle = "Five-fold cross-validation within counties",
    x = "Observed female Anopheles abundance",
    y = "Predicted female Anopheles abundance"
  ) +
  ggplot2::theme_minimal()

print(
  female_anopheles_validation_plot
)


# ============================================================
# SAVE VALIDATION OUTPUTS
# ============================================================

readr::write_csv(
  female_anopheles_cross_validation,
  file.path(
    vector_models_folder,
    "female_anopheles_cross_validation_predictions.csv"
  )
)

readr::write_csv(
  female_anopheles_validation_metrics,
  file.path(
    vector_models_folder,
    "female_anopheles_validation_metrics.csv"
  )
)

readr::write_csv(
  female_anopheles_validation_by_fold,
  file.path(
    vector_models_folder,
    "female_anopheles_validation_by_fold.csv"
  )
)

readr::write_csv(
  female_anopheles_validation_convergence,
  file.path(
    vector_models_folder,
    "female_anopheles_validation_convergence.csv"
  )
)

ggplot2::ggsave(
  filename = file.path(
    vector_models_folder,
    "female_anopheles_observed_vs_predicted.png"
  ),
  plot = female_anopheles_validation_plot,
  width = 8,
  height = 6,
  dpi = 300
)

saveRDS(
  female_anopheles_final_prediction_model,
  file.path(
    vector_models_folder,
    "female_anopheles_final_prediction_model.rds"
  )
)


# ============================================================
# CHECK THE FEMALE ANOPHELES DISTRIBUTION
# ============================================================

female_anopheles_distribution_check <- vector_prediction_data %>%
  dplyr::summarise(
    observations = dplyr::n(),
    
    zero_observations = sum(
      female_anopheles == 0,
      na.rm = TRUE
    ),
    
    positive_observations = sum(
      female_anopheles > 0,
      na.rm = TRUE
    ),
    
    zero_percentage = 100 * mean(
      female_anopheles == 0,
      na.rm = TRUE
    ),
    
    minimum = min(
      female_anopheles,
      na.rm = TRUE
    ),
    
    median = median(
      female_anopheles,
      na.rm = TRUE
    ),
    
    mean = mean(
      female_anopheles,
      na.rm = TRUE
    ),
    
    maximum = max(
      female_anopheles,
      na.rm = TRUE
    )
  )

print(
  female_anopheles_distribution_check,
  width = Inf
)

# ============================================================
# PART AB: CONFIRM THE FULL ENVIRONMENTAL–VECTOR DATASET
# ============================================================

complete_quarterly_panel <-
  environmental_vector_data


complete_quarterly_panel_check <-
  complete_quarterly_panel %>%
  dplyr::summarise(
    rows =
      dplyr::n(),
    
    counties =
      dplyr::n_distinct(
        county
      ),
    
    minimum_year =
      min(
        year,
        na.rm = TRUE
      ),
    
    maximum_year =
      max(
        year,
        na.rm = TRUE
      ),
    
    observed_female_anopheles =
      sum(
        !is.na(
          female_anopheles
        )
      ),
    
    missing_female_anopheles =
      sum(
        is.na(
          female_anopheles
        )
      ),
    
    missing_rainfall =
      sum(
        is.na(
          rainfall_mm
        )
      ),
    
    missing_temperature =
      sum(
        is.na(
          temperature_c
        )
      ),
    
    missing_humidity =
      sum(
        is.na(
          relative_humidity
        )
      ),
    
    missing_ndvi =
      sum(
        is.na(
          ndvi
        )
      ),
    
    missing_landcover =
      sum(
        is.na(
          dominant_landcover
        )
      ),
    
    missing_time_index =
      sum(
        is.na(
          time_index
        )
      )
  )


print(
  complete_quarterly_panel_check,
  width = Inf
)


# ============================================================
# CONFIRM REQUIRED VARIABLES
# ============================================================

required_columns <- c(
  "county",
  "year",
  "quarter",
  "rainfall_mm",
  "temperature_c",
  "relative_humidity",
  "ndvi",
  "dominant_landcover",
  "time_index",
  "female_anopheles"
)


missing_columns <-
  setdiff(
    required_columns,
    names(
      complete_quarterly_panel
    )
  )


if (
  length(
    missing_columns
  ) > 0
) {
  stop(
    paste(
      "The full quarterly panel is missing:",
      paste(
        missing_columns,
        collapse = ", "
      )
    )
  )
}


# ============================================================
# PREPARE THE FULL PREDICTION PANEL
# ============================================================

female_anopheles_prediction_panel <-
  complete_quarterly_panel %>%
  dplyr::mutate(
    county =
      factor(
        county,
        levels =
          levels(
            vector_prediction_data$county
          )
      ),
    
    quarter =
      factor(
        quarter,
        levels =
          levels(
            vector_prediction_data$quarter
          )
      ),
    
    dominant_landcover =
      factor(
        dominant_landcover,
        levels =
          levels(
            vector_prediction_data$
              dominant_landcover
          )
      ),
    
    rainfall_mm =
      as.numeric(
        rainfall_mm
      ),
    
    temperature_c =
      as.numeric(
        temperature_c
      ),
    
    relative_humidity =
      as.numeric(
        relative_humidity
      ),
    
    ndvi =
      as.numeric(
        ndvi
      ),
    
    time_index =
      as.numeric(
        time_index
      ),
    
    female_anopheles =
      as.numeric(
        female_anopheles
      ),
    
    female_anopheles_observed =
      !is.na(
        female_anopheles
      )
  )


# ============================================================
# CHECK THE PREDICTION PANEL
# ============================================================

prediction_panel_check <-
  female_anopheles_prediction_panel %>%
  dplyr::summarise(
    rows =
      dplyr::n(),
    
    counties =
      dplyr::n_distinct(
        county
      ),
    
    observed_female_anopheles =
      sum(
        female_anopheles_observed
      ),
    
    missing_female_anopheles =
      sum(
        !female_anopheles_observed
      ),
    
    missing_county =
      sum(
        is.na(
          county
        )
      ),
    
    missing_quarter =
      sum(
        is.na(
          quarter
        )
      ),
    
    missing_landcover =
      sum(
        is.na(
          dominant_landcover
        )
      ),
    
    missing_rainfall =
      sum(
        is.na(
          rainfall_mm
        )
      ),
    
    missing_temperature =
      sum(
        is.na(
          temperature_c
        )
      ),
    
    missing_humidity =
      sum(
        is.na(
          relative_humidity
        )
      ),
    
    missing_ndvi =
      sum(
        is.na(
          ndvi
        )
      ),
    
    missing_time_index =
      sum(
        is.na(
          time_index
        )
      )
  )


print(
  prediction_panel_check,
  width = Inf
)


predictor_missing_total <-
  prediction_panel_check$missing_county +
  prediction_panel_check$missing_quarter +
  prediction_panel_check$missing_landcover +
  prediction_panel_check$missing_rainfall +
  prediction_panel_check$missing_temperature +
  prediction_panel_check$missing_humidity +
  prediction_panel_check$missing_ndvi +
  prediction_panel_check$missing_time_index


if (
  predictor_missing_total > 0
) {
  stop(
    paste(
      "Prediction cannot continue because",
      predictor_missing_total,
      "predictor values are missing or have unmatched factor levels."
    )
  )
}


# ============================================================
# OBTAIN MODEL PREDICTIONS ON THE LOG SCALE
# ============================================================

female_anopheles_prediction_output <-
  predict(
    female_anopheles_final_prediction_model,
    
    newdata =
      female_anopheles_prediction_panel,
    
    type =
      "link",
    
    se.fit =
      TRUE,
    
    allow.new.levels =
      FALSE
  )


female_anopheles_prediction_panel <-
  female_anopheles_prediction_panel %>%
  dplyr::mutate(
    predicted_link =
      as.numeric(
        female_anopheles_prediction_output$fit
      ),
    
    predicted_link_se =
      as.numeric(
        female_anopheles_prediction_output$se.fit
      ),
    
    predicted_mean_female_anopheles =
      exp(
        predicted_link
      )
  )


# ============================================================
# SUMMARISE MODEL PREDICTIONS FOR MISSING ROWS
# ============================================================

female_anopheles_prediction_summary <-
  female_anopheles_prediction_panel %>%
  dplyr::filter(
    !female_anopheles_observed
  ) %>%
  dplyr::summarise(
    missing_rows =
      dplyr::n(),
    
    minimum_predicted_mean =
      min(
        predicted_mean_female_anopheles
      ),
    
    first_quartile_predicted_mean =
      as.numeric(
        stats::quantile(
          predicted_mean_female_anopheles,
          0.25
        )
      ),
    
    median_predicted_mean =
      median(
        predicted_mean_female_anopheles
      ),
    
    mean_predicted_mean =
      mean(
        predicted_mean_female_anopheles
      ),
    
    third_quartile_predicted_mean =
      as.numeric(
        stats::quantile(
          predicted_mean_female_anopheles,
          0.75
        )
      ),
    
    maximum_predicted_mean =
      max(
        predicted_mean_female_anopheles
      )
  )


print(
  female_anopheles_prediction_summary,
  width = Inf
)


# ============================================================
# EXPLORATORY ANALYSIS:
# 20 PLAUSIBLE FEMALE ANOPHELES COMPLETED DATASETS
# NOT USED IN THE FINAL MALARIA MODEL
# ============================================================

# Purpose:
# This exploratory procedure assessed whether uncertainty in
# missing female Anopheles values could be represented using
# several plausible completed datasets.
#
# For each missing county-quarter, a value was drawn on the
# model's log scale using the fitted prediction and its standard
# error. The value was then exponentiated to return to the
# original count scale.
#
# All observed female Anopheles values were preserved unchanged.
# Only missing female Anopheles values were generated.


# ============================================================
# EXPLORATORY OUTPUT FOLDER
# ============================================================

exploratory_vector_folder <-
  file.path(
    vector_models_folder,
    "exploratory_20_datasets"
  )


dir.create(
  exploratory_vector_folder,
  recursive = TRUE,
  showWarnings = FALSE
)


# ============================================================
# CREATE 20 PLAUSIBLE COMPLETED DATASETS
# ============================================================

number_of_completed_datasets <-
  20


set.seed(
  123
)


female_anopheles_completed_panel_long <-
  purrr::map_dfr(
    1:number_of_completed_datasets,
    
    function(
    completed_dataset_number
    ) {
      
      current_panel <-
        female_anopheles_prediction_panel
      
      
      missing_rows <-
        !current_panel$
        female_anopheles_observed
      
      
      plausible_link <-
        stats::rnorm(
          n =
            sum(
              missing_rows
            ),
          
          mean =
            current_panel$
            predicted_link[
              missing_rows
            ],
          
          sd =
            current_panel$
            predicted_link_se[
              missing_rows
            ]
        )
      
      
      plausible_female_anopheles <-
        round(
          exp(
            plausible_link
          )
        )
      
      
      current_panel$
        female_anopheles_completed <-
        current_panel$
        female_anopheles
      
      
      current_panel$
        female_anopheles_completed[
          missing_rows
        ] <-
        plausible_female_anopheles
      
      
      current_panel %>%
        dplyr::mutate(
          completed_dataset =
            completed_dataset_number,
          
          female_anopheles_source =
            dplyr::if_else(
              female_anopheles_observed,
              "Observed",
              "Model-estimated"
            )
        )
    }
  )


# ============================================================
# CHECK EXPECTED NUMBER OF ROWS
# ============================================================

expected_total_rows <-
  nrow(
    female_anopheles_prediction_panel
  ) *
  number_of_completed_datasets


actual_total_rows <-
  nrow(
    female_anopheles_completed_panel_long
  )


if (
  actual_total_rows !=
  expected_total_rows
) {
  stop(
    paste(
      "Unexpected number of completed rows.",
      "Expected:",
      expected_total_rows,
      "Obtained:",
      actual_total_rows
    )
  )
}


# ============================================================
# CONFIRM OBSERVED VALUES WERE NOT CHANGED
# ============================================================

exploratory_observed_value_check <-
  female_anopheles_completed_panel_long %>%
  dplyr::filter(
    female_anopheles_source ==
      "Observed"
  ) %>%
  dplyr::summarise(
    observed_rows_checked =
      dplyr::n(),
    
    changed_observed_values =
      sum(
        female_anopheles_completed !=
          female_anopheles,
        na.rm = TRUE
      )
  )


print(
  exploratory_observed_value_check,
  width = Inf
)


if (
  exploratory_observed_value_check$
  changed_observed_values != 0
) {
  stop(
    "At least one observed female Anopheles value was changed."
  )
}


# ============================================================
# CHECK THE EXPLORATORY COMPLETED VALUES
# ============================================================

exploratory_completed_value_check <-
  female_anopheles_completed_panel_long %>%
  dplyr::summarise(
    total_rows =
      dplyr::n(),
    
    completed_datasets =
      dplyr::n_distinct(
        completed_dataset
      ),
    
    missing_completed_values =
      sum(
        is.na(
          female_anopheles_completed
        )
      ),
    
    negative_completed_values =
      sum(
        female_anopheles_completed < 0,
        na.rm = TRUE
      ),
    
    maximum_completed_value =
      max(
        female_anopheles_completed,
        na.rm = TRUE
      )
  )


print(
  exploratory_completed_value_check,
  width = Inf
)


if (
  exploratory_completed_value_check$
  missing_completed_values > 0 ||
  exploratory_completed_value_check$
  negative_completed_values > 0
) {
  stop(
    "The exploratory completed datasets contain missing or negative values."
  )
}


# ============================================================
# SUMMARISE EXPLORATORY MODEL-ESTIMATED VALUES
# ============================================================

observed_maximum_female_anopheles <-
  max(
    female_anopheles_prediction_panel$
      female_anopheles[
        female_anopheles_prediction_panel$
          female_anopheles_observed
      ],
    na.rm = TRUE
  )


exploratory_completed_summary <-
  female_anopheles_completed_panel_long %>%
  dplyr::filter(
    female_anopheles_source ==
      "Model-estimated"
  ) %>%
  dplyr::summarise(
    estimated_values =
      dplyr::n(),
    
    minimum =
      min(
        female_anopheles_completed
      ),
    
    first_quartile =
      as.numeric(
        stats::quantile(
          female_anopheles_completed,
          0.25
        )
      ),
    
    median =
      median(
        female_anopheles_completed
      ),
    
    mean =
      mean(
        female_anopheles_completed
      ),
    
    third_quartile =
      as.numeric(
        stats::quantile(
          female_anopheles_completed,
          0.75
        )
      ),
    
    maximum =
      max(
        female_anopheles_completed
      ),
    
    above_observed_maximum =
      sum(
        female_anopheles_completed >
          observed_maximum_female_anopheles
      ),
    
    percentage_above_observed_maximum =
      100 *
      mean(
        female_anopheles_completed >
          observed_maximum_female_anopheles
      )
  )


print(
  exploratory_completed_summary,
  width = Inf
)


# ============================================================
# SUMMARISE EACH EXPLORATORY DATASET
# ============================================================

exploratory_summary_by_dataset <-
  female_anopheles_completed_panel_long %>%
  dplyr::filter(
    female_anopheles_source ==
      "Model-estimated"
  ) %>%
  dplyr::group_by(
    completed_dataset
  ) %>%
  dplyr::summarise(
    estimated_values =
      dplyr::n(),
    
    minimum_estimated =
      min(
        female_anopheles_completed
      ),
    
    median_estimated =
      median(
        female_anopheles_completed
      ),
    
    mean_estimated =
      mean(
        female_anopheles_completed
      ),
    
    maximum_estimated =
      max(
        female_anopheles_completed
      ),
    
    above_observed_maximum =
      sum(
        female_anopheles_completed >
          observed_maximum_female_anopheles
      ),
    
    .groups =
      "drop"
  )


print(
  exploratory_summary_by_dataset,
  n = Inf,
  width = Inf
)


# ============================================================
# SHOW THE 20 LARGEST EXPLORATORY ESTIMATES
# ============================================================

largest_exploratory_estimated_values <-
  female_anopheles_completed_panel_long %>%
  dplyr::filter(
    female_anopheles_source ==
      "Model-estimated"
  ) %>%
  dplyr::arrange(
    dplyr::desc(
      female_anopheles_completed
    )
  ) %>%
  dplyr::select(
    completed_dataset,
    county,
    year,
    quarter,
    rainfall_mm,
    temperature_c,
    relative_humidity,
    ndvi,
    dominant_landcover,
    predicted_mean_female_anopheles,
    predicted_link_se,
    female_anopheles_completed
  ) %>%
  dplyr::slice_head(
    n = 20
  )


print(
  largest_exploratory_estimated_values,
  n = 20,
  width = Inf
)


# ============================================================
# SAVE EXPLORATORY OUTPUTS
# ============================================================

readr::write_csv(
  female_anopheles_completed_panel_long,
  file.path(
    exploratory_vector_folder,
    "exploratory_20_completed_datasets.csv"
  )
)


readr::write_csv(
  prediction_panel_check,
  file.path(
    exploratory_vector_folder,
    "prediction_panel_check.csv"
  )
)


readr::write_csv(
  female_anopheles_prediction_summary,
  file.path(
    exploratory_vector_folder,
    "predicted_mean_summary.csv"
  )
)


readr::write_csv(
  exploratory_observed_value_check,
  file.path(
    exploratory_vector_folder,
    "observed_value_check.csv"
  )
)


readr::write_csv(
  exploratory_completed_value_check,
  file.path(
    exploratory_vector_folder,
    "completed_value_check.csv"
  )
)


readr::write_csv(
  exploratory_completed_summary,
  file.path(
    exploratory_vector_folder,
    "generated_value_summary.csv"
  )
)


readr::write_csv(
  exploratory_summary_by_dataset,
  file.path(
    exploratory_vector_folder,
    "summary_by_dataset.csv"
  )
)


readr::write_csv(
  largest_exploratory_estimated_values,
  file.path(
    exploratory_vector_folder,
    "largest_generated_values.csv"
  )
)


saveRDS(
  female_anopheles_completed_panel_long,
  file.path(
    exploratory_vector_folder,
    "exploratory_20_completed_datasets.rds"
  )
)


# ============================================================
# DECISION FROM THE EXPLORATORY ANALYSIS
# ============================================================

# The exploratory procedure successfully generated 20 completed
# datasets and preserved all observed female Anopheles values.
#
# However, random draws on the log scale produced an unstable
# upper tail after exponentiation.
#
# The model-predicted means ranged approximately from 4.59 to
# 1530, while the generated values reached 9742.
#
# A total of 80 out of 6540 generated missing values,
# approximately 1.22%, exceeded the observed maximum of 1408.
#
# These exploratory datasets were therefore retained for
# documentation but were not used in the final malaria model.
#
# The final completed panel below uses the model-predicted mean
# for each missing female Anopheles value.
#
# Uncertainty from the vector prediction stage will be examined
# later using a two-stage bootstrap.


# ============================================================
# PART AC: CREATE THE FINAL FEMALE ANOPHELES COMPLETED PANEL
# USING MODEL-PREDICTED MEANS
# ============================================================

female_anopheles_completed_panel <-
  female_anopheles_prediction_panel %>%
  dplyr::mutate(
    female_anopheles_completed =
      dplyr::if_else(
        female_anopheles_observed,
        female_anopheles,
        predicted_mean_female_anopheles
      ),
    
    female_anopheles_source =
      dplyr::if_else(
        female_anopheles_observed,
        "Observed",
        "Model-predicted mean"
      ),
    
    log1p_female_anopheles_completed =
      log1p(
        female_anopheles_completed
      )
  )


# ============================================================
# CONFIRM OBSERVED VALUES WERE PRESERVED
# ============================================================

final_observed_value_check <-
  female_anopheles_completed_panel %>%
  dplyr::filter(
    female_anopheles_source ==
      "Observed"
  ) %>%
  dplyr::summarise(
    observed_rows_checked =
      dplyr::n(),
    
    changed_observed_values =
      sum(
        female_anopheles_completed !=
          female_anopheles,
        na.rm = TRUE
      )
  )


print(
  final_observed_value_check,
  width = Inf
)


# ============================================================
# CHECK THE FINAL COMPLETED PANEL
# ============================================================

final_completed_panel_check <-
  female_anopheles_completed_panel %>%
  dplyr::summarise(
    total_rows =
      dplyr::n(),
    
    observed_rows =
      sum(
        female_anopheles_source ==
          "Observed"
      ),
    
    model_predicted_rows =
      sum(
        female_anopheles_source ==
          "Model-predicted mean"
      ),
    
    missing_completed_values =
      sum(
        is.na(
          female_anopheles_completed
        )
      ),
    
    negative_completed_values =
      sum(
        female_anopheles_completed < 0,
        na.rm = TRUE
      ),
    
    minimum_completed_value =
      min(
        female_anopheles_completed,
        na.rm = TRUE
      ),
    
    median_completed_value =
      median(
        female_anopheles_completed,
        na.rm = TRUE
      ),
    
    mean_completed_value =
      mean(
        female_anopheles_completed,
        na.rm = TRUE
      ),
    
    maximum_completed_value =
      max(
        female_anopheles_completed,
        na.rm = TRUE
      )
  )


print(
  final_completed_panel_check,
  width = Inf
)


# ============================================================
# SUMMARISE FINAL MODEL-PREDICTED VALUES
# ============================================================

final_predicted_missing_summary <-
  female_anopheles_completed_panel %>%
  dplyr::filter(
    female_anopheles_source ==
      "Model-predicted mean"
  ) %>%
  dplyr::summarise(
    predicted_rows =
      dplyr::n(),
    
    minimum =
      min(
        female_anopheles_completed
      ),
    
    first_quartile =
      as.numeric(
        stats::quantile(
          female_anopheles_completed,
          0.25
        )
      ),
    
    median =
      median(
        female_anopheles_completed
      ),
    
    mean =
      mean(
        female_anopheles_completed
      ),
    
    third_quartile =
      as.numeric(
        stats::quantile(
          female_anopheles_completed,
          0.75
        )
      ),
    
    maximum =
      max(
        female_anopheles_completed
      )
  )


print(
  final_predicted_missing_summary,
  width = Inf
)


# ============================================================
# SHOW THE LARGEST FINAL MODEL-PREDICTED VALUES
# ============================================================

largest_final_predicted_values <-
  female_anopheles_completed_panel %>%
  dplyr::filter(
    female_anopheles_source ==
      "Model-predicted mean"
  ) %>%
  dplyr::arrange(
    dplyr::desc(
      female_anopheles_completed
    )
  ) %>%
  dplyr::select(
    county,
    year,
    quarter,
    rainfall_mm,
    temperature_c,
    relative_humidity,
    ndvi,
    dominant_landcover,
    female_anopheles_completed
  ) %>%
  dplyr::slice_head(
    n = 20
  )


print(
  largest_final_predicted_values,
  n = 20,
  width = Inf
)


# ============================================================
# STOP IF FINAL CHECKS FAIL
# ============================================================

if (
  final_observed_value_check$
  changed_observed_values > 0
) {
  stop(
    "Observed female Anopheles values were changed."
  )
}


if (
  final_completed_panel_check$
  missing_completed_values > 0 ||
  final_completed_panel_check$
  negative_completed_values > 0
) {
  stop(
    "The final completed panel contains missing or negative values."
  )
}


# ============================================================
# SAVE FINAL COMPLETED PANEL
# ============================================================

readr::write_csv(
  female_anopheles_completed_panel,
  file.path(
    vector_models_folder,
    "female_anopheles_completed_quarterly_panel.csv"
  )
)


saveRDS(
  female_anopheles_completed_panel,
  file.path(
    vector_models_folder,
    "female_anopheles_completed_quarterly_panel.rds"
  )
)


readr::write_csv(
  final_observed_value_check,
  file.path(
    vector_models_folder,
    "female_anopheles_final_observed_value_check.csv"
  )
)


readr::write_csv(
  final_completed_panel_check,
  file.path(
    vector_models_folder,
    "female_anopheles_final_completed_panel_check.csv"
  )
)


readr::write_csv(
  final_predicted_missing_summary,
  file.path(
    vector_models_folder,
    "female_anopheles_final_predicted_missing_summary.csv"
  )
)


readr::write_csv(
  largest_final_predicted_values,
  file.path(
    vector_models_folder,
    "female_anopheles_final_largest_predicted_values.csv"
  )
)



# ============================================================
# PART AD: CHECK VARIABLES FOR THE COMPLETED-PANEL MALARIA MODEL
# ============================================================

# Purpose:
# Confirm that all variables required for the completed-panel
# malaria-incidence model are available.
#
# Malaria prevalence is retained in the master dataset for later
# endemicity comparison and stratification, but it is not required
# as a predictor in the primary Objective 2 malaria model.


cat("\nMALARIA OUTCOME VARIABLES\n")

grep(
  "malaria|case|incidence",
  names(
    female_anopheles_completed_panel
  ),
  value = TRUE,
  ignore.case = TRUE
)


cat("\nHEALTH-SEEKING, POPULATION AND OFFSET VARIABLES\n")

grep(
  "health_seeking|population|offset|log_population",
  names(
    female_anopheles_completed_panel
  ),
  value = TRUE,
  ignore.case = TRUE
)


cat("\nENVIRONMENTAL LAG VARIABLES\n")

grep(
  "rainfall|temperature|humidity|ndvi",
  names(
    female_anopheles_completed_panel
  ),
  value = TRUE,
  ignore.case = TRUE
)


cat("\nFEMALE ANOPHELES VARIABLES\n")

grep(
  "female_anopheles",
  names(
    female_anopheles_completed_panel
  ),
  value = TRUE,
  ignore.case = TRUE
)


# ============================================================
# CONFIRM VARIABLES REQUIRED FOR THE MALARIA MODEL
# ============================================================

required_completed_panel_variables <- c(
  "malaria_cases",
  "health_seeking_2022",
  "population_seeking_care",
  "log_population_seeking_care",
  "rainfall_lag1",
  "temperature_lag1",
  "humidity_lag1",
  "ndvi",
  "dominant_landcover",
  "quarter",
  "time_index",
  "county",
  "log1p_female_anopheles_completed"
)


missing_completed_panel_variables <- setdiff(
  required_completed_panel_variables,
  names(
    female_anopheles_completed_panel
  )
)


if (
  length(
    missing_completed_panel_variables
  ) > 0
) {
  
  stop(
    paste(
      "Missing required completed-panel variables:",
      paste(
        missing_completed_panel_variables,
        collapse = ", "
      )
    )
  )
}


cat(
  "\nAll required completed-panel malaria variables are present.\n"
)

# ============================================================
# PART AE: PREPARE DATA FOR COMPLETED-PANEL MALARIA MODELS
# ============================================================

# Purpose:
# Prepare the completed quarterly panel for the primary
# malaria-incidence models.
#
# Malaria prevalence is not required here because it is not
# included as a predictor in the primary Objective 2 model.
#
# The health-seeking-adjusted population remains the offset.

completed_panel_malaria_data <-
  female_anopheles_completed_panel %>%
  dplyr::filter(
    has_case_data == TRUE
  ) %>%
  dplyr::filter(
    !is.na(malaria_cases),
    !is.na(log_population_seeking_care),
    !is.na(rainfall_lag1),
    !is.na(temperature_lag1),
    !is.na(humidity_lag1),
    !is.na(ndvi),
    !is.na(dominant_landcover),
    !is.na(quarter),
    !is.na(time_index),
    !is.na(log1p_female_anopheles_completed)
  )


# ============================================================
# CHECK THE COMPLETED-PANEL MALARIA DATA
# ============================================================

completed_panel_malaria_data_check <-
  completed_panel_malaria_data %>%
  dplyr::summarise(
    rows =
      dplyr::n(),
    
    counties =
      dplyr::n_distinct(
        county
      ),
    
    minimum_year =
      min(
        year,
        na.rm = TRUE
      ),
    
    maximum_year =
      max(
        year,
        na.rm = TRUE
      ),
    
    observed_vector_rows =
      sum(
        female_anopheles_source ==
          "Observed"
      ),
    
    model_predicted_vector_rows =
      sum(
        female_anopheles_source ==
          "Model-predicted mean"
      ),
    
    missing_malaria_cases =
      sum(
        is.na(
          malaria_cases
        )
      ),
    
    missing_log_population_seeking_care =
      sum(
        is.na(
          log_population_seeking_care
        )
      ),
    
    missing_vector_predictor =
      sum(
        is.na(
          log1p_female_anopheles_completed
        )
      )
  )


print(
  completed_panel_malaria_data_check,
  width = Inf
)

# ============================================================
# PART AF: FIT COMPLETED-PANEL MALARIA MODELS
# ============================================================

# Purpose:
# Fit the completed-panel malaria-incidence models using the
# environmental predictors and completed female Anopheles
# abundance.
#
# Malaria prevalence is not included as a predictor in the
# primary Objective 2 malaria-incidence models.
#
# The health-seeking-adjusted population remains the offset.


# ============================================================
# ENVIRONMENTAL-ONLY COMPLETED-PANEL MODEL
# ============================================================

completed_panel_environmental_model <-
  glmmTMB::glmmTMB(
    malaria_cases ~
      splines::ns(
        rainfall_lag1,
        df = 3
      ) +
      splines::ns(
        temperature_lag1,
        df = 3
      ) +
      humidity_lag1 +
      splines::ns(
        ndvi,
        df = 3
      ) +
      dominant_landcover +
      quarter +
      splines::ns(
        time_index,
        df = 3
      ) +
      (1 | county) +
      offset(
        log_population_seeking_care
      ),
    
    family =
      glmmTMB::nbinom2(
        link = "log"
      ),
    
    data =
      completed_panel_malaria_data
  )


# ============================================================
# ENVIRONMENTAL PLUS COMPLETED FEMALE ANOPHELES MODEL
# ============================================================

completed_panel_environmental_vector_model <-
  glmmTMB::glmmTMB(
    malaria_cases ~
      splines::ns(
        rainfall_lag1,
        df = 3
      ) +
      splines::ns(
        temperature_lag1,
        df = 3
      ) +
      humidity_lag1 +
      splines::ns(
        ndvi,
        df = 3
      ) +
      dominant_landcover +
      quarter +
      splines::ns(
        time_index,
        df = 3
      ) +
      log1p_female_anopheles_completed +
      (1 | county) +
      offset(
        log_population_seeking_care
      ),
    
    family =
      glmmTMB::nbinom2(
        link = "log"
      ),
    
    data =
      completed_panel_malaria_data
  )


# ============================================================
# CHECK MODEL CONVERGENCE
# ============================================================

completed_panel_model_convergence <-
  tibble::tibble(
    model = c(
      "Environmental only",
      "Environmental + female Anopheles"
    ),
    
    convergence_code = c(
      completed_panel_environmental_model$
        fit$convergence,
      
      completed_panel_environmental_vector_model$
        fit$convergence
    ),
    
    positive_definite_hessian = c(
      completed_panel_environmental_model$
        sdr$pdHess,
      
      completed_panel_environmental_vector_model$
        sdr$pdHess
    )
  )


print(
  completed_panel_model_convergence,
  width = Inf
)

# ============================================================
# PART AG: COMPARE COMPLETED-PANEL MALARIA MODELS
# AND SUMMARISE THE FEMALE ANOPHELES EFFECT
# ============================================================

# ============================================================
# MODEL FIT STATISTICS
# ============================================================

completed_panel_model_comparison <-
  tibble::tibble(
    model = c(
      "Environmental only",
      "Environmental plus female Anopheles"
    ),
    
    AIC = c(
      AIC(
        completed_panel_environmental_model
      ),
      
      AIC(
        completed_panel_environmental_vector_model
      )
    ),
    
    BIC = c(
      BIC(
        completed_panel_environmental_model
      ),
      
      BIC(
        completed_panel_environmental_vector_model
      )
    ),
    
    log_likelihood = c(
      as.numeric(
        logLik(
          completed_panel_environmental_model
        )
      ),
      
      as.numeric(
        logLik(
          completed_panel_environmental_vector_model
        )
      )
    )
  )


# ============================================================
# LIKELIHOOD-RATIO TEST
# ============================================================

completed_panel_likelihood_ratio_test <-
  anova(
    completed_panel_environmental_model,
    completed_panel_environmental_vector_model
  )


# ============================================================
# EXTRACT FEMALE ANOPHELES COEFFICIENT
# ============================================================

completed_panel_vector_coefficient <-
  summary(
    completed_panel_environmental_vector_model
  )$
  coefficients$
  cond[
    "log1p_female_anopheles_completed",
    ,
    drop = FALSE
  ]


# ============================================================
# CALCULATE INCIDENCE-RATE RATIO AND 95% CONFIDENCE INTERVAL
# ============================================================

completed_panel_vector_effect <-
  tibble::tibble(
    coefficient =
      completed_panel_vector_coefficient[
        1,
        "Estimate"
      ],
    
    standard_error =
      completed_panel_vector_coefficient[
        1,
        "Std. Error"
      ],
    
    z_value =
      completed_panel_vector_coefficient[
        1,
        "z value"
      ],
    
    p_value =
      completed_panel_vector_coefficient[
        1,
        "Pr(>|z|)"
      ],
    
    incidence_rate_ratio =
      exp(
        coefficient
      ),
    
    lower_95_CI =
      exp(
        coefficient -
          1.96 *
          standard_error
      ),
    
    upper_95_CI =
      exp(
        coefficient +
          1.96 *
          standard_error
      )
  )


# ============================================================
# CALCULATE AIC DIFFERENCE
# ============================================================

completed_panel_aic_difference <-
  completed_panel_model_comparison %>%
  dplyr::summarise(
    environmental_model_AIC =
      AIC[
        model ==
          "Environmental only"
      ],
    
    environmental_vector_model_AIC =
      AIC[
        model ==
          "Environmental plus female Anopheles"
      ],
    
    AIC_improvement =
      environmental_model_AIC -
      environmental_vector_model_AIC
  )


# ============================================================
# PRINT ALL RESULTS
# ============================================================

cat(
  "\nCOMPLETED-PANEL MODEL COMPARISON\n"
)

print(
  completed_panel_model_comparison,
  width = Inf
)


cat(
  "\nLIKELIHOOD-RATIO TEST\n"
)

print(
  completed_panel_likelihood_ratio_test
)


cat(
  "\nFEMALE ANOPHELES COEFFICIENT\n"
)

print(
  completed_panel_vector_coefficient
)


cat(
  "\nFEMALE ANOPHELES EFFECT\n"
)

print(
  completed_panel_vector_effect,
  width = Inf
)


cat(
  "\nAIC IMPROVEMENT AFTER ADDING FEMALE ANOPHELES\n"
)

print(
  completed_panel_aic_difference,
  width = Inf
)


# ============================================================
# SAVE RESULTS
# ============================================================

completed_panel_results_folder <-
  "~/Malaria_Project/04_results/objective2_revised/07_completed_panel_models"


dir.create(
  completed_panel_results_folder,
  recursive = TRUE,
  showWarnings = FALSE
)


readr::write_csv(
  completed_panel_model_comparison,
  file.path(
    completed_panel_results_folder,
    "completed_panel_model_comparison.csv"
  )
)


readr::write_csv(
  completed_panel_vector_effect,
  file.path(
    completed_panel_results_folder,
    "completed_panel_female_anopheles_effect.csv"
  )
)


readr::write_csv(
  completed_panel_aic_difference,
  file.path(
    completed_panel_results_folder,
    "completed_panel_aic_difference.csv"
  )
)


capture.output(
  completed_panel_likelihood_ratio_test,
  file =
    file.path(
      completed_panel_results_folder,
      "completed_panel_likelihood_ratio_test.txt"
    )
)


capture.output(
  completed_panel_vector_coefficient,
  file =
    file.path(
      completed_panel_results_folder,
      "completed_panel_vector_coefficient.txt"
    )
)


saveRDS(
  completed_panel_environmental_model,
  file.path(
    completed_panel_results_folder,
    "completed_panel_environmental_model.rds"
  )
)


saveRDS(
  completed_panel_environmental_vector_model,
  file.path(
    completed_panel_results_folder,
    "completed_panel_environmental_vector_model.rds"
  )
)


# ============================================================
# PART AH: FINAL TWO-STAGE BOOTSTRAP
# ============================================================

set.seed(2026)


# ============================================================
# NUMBER OF BOOTSTRAP REPETITIONS
# ============================================================



number_of_bootstrap_repetitions <- 200


# ============================================================
# CREATE EMPTY RESULTS TABLE
# ============================================================

bootstrap_results <- tibble::tibble(
  bootstrap_repetition =
    seq_len(
      number_of_bootstrap_repetitions
    ),
  
  vector_model_convergence =
    NA_integer_,
  
  vector_model_positive_definite_hessian =
    NA,
  
  malaria_model_convergence =
    NA_integer_,
  
  malaria_model_positive_definite_hessian =
    NA,
  
  female_anopheles_coefficient =
    NA_real_
)


# ============================================================
# RUN THE TWO-STAGE BOOTSTRAP
# ============================================================

for (
  bootstrap_number in
  seq_len(
    number_of_bootstrap_repetitions
  )
) {
  
  cat(
    "\nRunning bootstrap repetition",
    bootstrap_number,
    "of",
    number_of_bootstrap_repetitions,
    "\n"
  )
  
  
  bootstrap_result <- tryCatch(
    {
      
      
      # ======================================================
      # STAGE 1A: SIMULATE A PLAUSIBLE VECTOR RESPONSE
      # ======================================================
      
      simulated_female_anopheles <- as.numeric(
        simulate(
          female_anopheles_final_prediction_model,
          nsim = 1
        )[[1]]
      )
      
      
      bootstrap_vector_data <- vector_prediction_data %>%
        dplyr::mutate(
          female_anopheles =
            simulated_female_anopheles
        )
      
      
      # ======================================================
      # STAGE 1B: REFIT THE VECTOR PREDICTION MODEL
      # ======================================================
      
      bootstrap_vector_model <- glmmTMB::glmmTMB(
        formula =
          formula(
            female_anopheles_final_prediction_model
          ),
        
        family =
          glmmTMB::nbinom2(
            link = "log"
          ),
        
        data =
          bootstrap_vector_data
      )
      
      
      # ======================================================
      # CHECK VECTOR MODEL CONVERGENCE
      # ======================================================
      
      vector_convergence <-
        bootstrap_vector_model$fit$convergence
      
      
      vector_positive_definite_hessian <-
        bootstrap_vector_model$sdr$pdHess
      
      
      # ======================================================
      # STAGE 1C: PREDICT VECTOR ABUNDANCE FOR FULL PANEL
      # ======================================================
      
      bootstrap_predicted_female_anopheles <- as.numeric(
        predict(
          bootstrap_vector_model,
          
          newdata =
            female_anopheles_completed_panel,
          
          type = "response",
          
          allow.new.levels = TRUE
        )
      )
      
      
      # ======================================================
      # STAGE 1D: CREATE BOOTSTRAP-COMPLETED VECTOR PANEL
      # ======================================================
      
      bootstrap_completed_panel <-
        female_anopheles_completed_panel %>%
        dplyr::mutate(
          
          bootstrap_predicted_female_anopheles =
            bootstrap_predicted_female_anopheles,
          
          bootstrap_female_anopheles_completed =
            dplyr::if_else(
              female_anopheles_observed,
              female_anopheles,
              bootstrap_predicted_female_anopheles
            ),
          
          bootstrap_log1p_female_anopheles =
            log1p(
              bootstrap_female_anopheles_completed
            )
        )
      
      
      # ======================================================
      # STAGE 2A: PREPARE BOOTSTRAP MALARIA DATA
      # ======================================================
      
      bootstrap_malaria_data <-
        bootstrap_completed_panel %>%
        dplyr::filter(
          has_case_data == TRUE
        ) %>%
        dplyr::filter(
          !is.na(malaria_cases),
          !is.na(log_population_seeking_care),
          !is.na(rainfall_lag1),
          !is.na(temperature_lag1),
          !is.na(humidity_lag1),
          !is.na(ndvi),
          !is.na(dominant_landcover),
          !is.na(quarter),
          !is.na(time_index),
          !is.na(
            bootstrap_log1p_female_anopheles
          )
        )
      
      # ======================================================
      # STAGE 2B: REFIT THE MALARIA MODEL
      # ======================================================
      
      bootstrap_malaria_model <- glmmTMB::glmmTMB(
        malaria_cases ~
          splines::ns(
            rainfall_lag1,
            df = 3
          ) +
          splines::ns(
            temperature_lag1,
            df = 3
          ) +
          humidity_lag1 +
          splines::ns(
            ndvi,
            df = 3
          ) +
          dominant_landcover +
          quarter +
          splines::ns(
            time_index,
            df = 3
          ) +
          bootstrap_log1p_female_anopheles +
          (1 | county) +
          offset(
            log_population_seeking_care
          ),
        
        family =
          glmmTMB::nbinom2(
            link = "log"
          ),
        
        data =
          bootstrap_malaria_data
      )
      
      
      # ======================================================
      # CHECK MALARIA MODEL CONVERGENCE
      # ======================================================
      
      malaria_convergence <-
        bootstrap_malaria_model$fit$convergence
      
      
      malaria_positive_definite_hessian <-
        bootstrap_malaria_model$sdr$pdHess
      
      
      # ======================================================
      # STAGE 2C: EXTRACT FEMALE ANOPHELES COEFFICIENT
      # ======================================================
      
      bootstrap_coefficient <-
        summary(
          bootstrap_malaria_model
        )$coefficients$cond[
          "bootstrap_log1p_female_anopheles",
          "Estimate"
        ]
      
      
      # ======================================================
      # RETURN RESULTS FROM THIS REPETITION
      # ======================================================
      
      tibble::tibble(
        vector_model_convergence =
          vector_convergence,
        
        vector_model_positive_definite_hessian =
          vector_positive_definite_hessian,
        
        malaria_model_convergence =
          malaria_convergence,
        
        malaria_model_positive_definite_hessian =
          malaria_positive_definite_hessian,
        
        female_anopheles_coefficient =
          bootstrap_coefficient
      )
    },
    
    
    # ========================================================
    # HANDLE FAILED REPETITIONS
    # ========================================================
    
    error = function(error_message) {
      
      cat(
        "Bootstrap repetition",
        bootstrap_number,
        "failed:",
        conditionMessage(
          error_message
        ),
        "\n"
      )
      
      
      tibble::tibble(
        vector_model_convergence =
          NA_integer_,
        
        vector_model_positive_definite_hessian =
          NA,
        
        malaria_model_convergence =
          NA_integer_,
        
        malaria_model_positive_definite_hessian =
          NA,
        
        female_anopheles_coefficient =
          NA_real_
      )
    }
  )
  
  
  # ==========================================================
  # STORE RESULTS FROM CURRENT REPETITION
  # ==========================================================
  
  bootstrap_results[
    bootstrap_number,
    names(
      bootstrap_result
    )
  ] <- bootstrap_result
}


# ============================================================
# IDENTIFY SUCCESSFUL BOOTSTRAP REPETITIONS
# ============================================================

bootstrap_results <- bootstrap_results %>%
  dplyr::mutate(
    successful_repetition =
      !is.na(
        female_anopheles_coefficient
      ) &
      vector_model_convergence == 0 &
      vector_model_positive_definite_hessian == TRUE &
      malaria_model_convergence == 0 &
      malaria_model_positive_definite_hessian == TRUE
  )


successful_bootstrap_results <-
  bootstrap_results %>%
  dplyr::filter(
    successful_repetition
  )


# ============================================================
# DISPLAY SUCCESS / FAILURE COUNTS
# ============================================================

cat(
  "\nSuccessful bootstrap repetitions:",
  nrow(
    successful_bootstrap_results
  ),
  "out of",
  number_of_bootstrap_repetitions,
  "\n"
)


cat(
  "Failed bootstrap repetitions:",
  number_of_bootstrap_repetitions -
    nrow(
      successful_bootstrap_results
    ),
  "\n"
)


# ============================================================
# STOP IF NONE SUCCEEDED
# ============================================================

if (
  nrow(
    successful_bootstrap_results
  ) == 0
) {
  
  stop(
    "No bootstrap repetitions were successful."
  )
}


# ============================================================
# SUMMARISE FINAL BOOTSTRAP RESULTS
# ============================================================

bootstrap_final_summary <- tibble::tibble(
  
  requested_repetitions =
    number_of_bootstrap_repetitions,
  
  successful_repetitions =
    nrow(
      successful_bootstrap_results
    ),
  
  failed_repetitions =
    number_of_bootstrap_repetitions -
    nrow(
      successful_bootstrap_results
    ),
  
  success_percentage =
    (
      nrow(
        successful_bootstrap_results
      ) /
        number_of_bootstrap_repetitions
    ) * 100,
  
  original_completed_panel_coefficient =
    completed_panel_vector_effect$
    coefficient,
  
  mean_bootstrap_coefficient =
    mean(
      successful_bootstrap_results$
        female_anopheles_coefficient,
      na.rm = TRUE
    ),
  
  bootstrap_standard_error =
    stats::sd(
      successful_bootstrap_results$
        female_anopheles_coefficient,
      na.rm = TRUE
    ),
  
  median_bootstrap_coefficient =
    stats::median(
      successful_bootstrap_results$
        female_anopheles_coefficient,
      na.rm = TRUE
    ),
  
  lower_95_percentile_coefficient =
    as.numeric(
      stats::quantile(
        successful_bootstrap_results$
          female_anopheles_coefficient,
        probs = 0.025,
        na.rm = TRUE
      )
    ),
  
  upper_95_percentile_coefficient =
    as.numeric(
      stats::quantile(
        successful_bootstrap_results$
          female_anopheles_coefficient,
        probs = 0.975,
        na.rm = TRUE
      )
    ),
  
  positive_coefficients =
    sum(
      successful_bootstrap_results$
        female_anopheles_coefficient > 0,
      na.rm = TRUE
    ),
  
  percentage_positive_coefficients =
    mean(
      successful_bootstrap_results$
        female_anopheles_coefficient > 0,
      na.rm = TRUE
    ) * 100
)


# ============================================================
# PRINT FINAL RESULTS
# ============================================================

cat(
  "\nFINAL BOOTSTRAP REPETITION RESULTS\n"
)

print(
  bootstrap_results,
  width = Inf,
  n = Inf
)


cat(
  "\nFINAL BOOTSTRAP SUMMARY\n"
)

print(
  bootstrap_final_summary,
  width = Inf
)


# ============================================================
# CREATE RESULTS FOLDER
# ============================================================

bootstrap_results_folder <-
  "~/Malaria_Project/04_results/objective2_revised/08_bootstrap"


dir.create(
  bootstrap_results_folder,
  recursive = TRUE,
  showWarnings = FALSE
)


# ============================================================
# SAVE FINAL BOOTSTRAP RESULTS
# ============================================================

readr::write_csv(
  bootstrap_results,
  file.path(
    bootstrap_results_folder,
    "final_bootstrap_repetitions.csv"
  )
)


readr::write_csv(
  successful_bootstrap_results,
  file.path(
    bootstrap_results_folder,
    "final_bootstrap_successful_repetitions.csv"
  )
)


readr::write_csv(
  bootstrap_final_summary,
  file.path(
    bootstrap_results_folder,
    "final_bootstrap_summary.csv"
  )
)


saveRDS(
  bootstrap_results,
  file.path(
    bootstrap_results_folder,
    "final_bootstrap_repetitions.rds"
  )
)


saveRDS(
  bootstrap_final_summary,
  file.path(
    bootstrap_results_folder,
    "final_bootstrap_summary.rds"
  )
)

# ============================================================
# PART AI: FINAL FEMALE ANOPHELES RESULTS SUMMARY
# ============================================================

vector_summary_folder <-
  "~/Malaria_Project/04_results/objective2_revised/10_final_summary"


dir.create(
  vector_summary_folder,
  recursive = TRUE,
  showWarnings = FALSE
)


# ============================================================
# EXTRACT OBSERVED-ONLY FEMALE ANOPHELES RESULT
# ============================================================

observed_vector_coefficient_table <-
  summary(
    environmental_vector_model
  )$coefficients$cond


observed_vector_row <-
  grep(
    pattern = "anopheles",
    x = rownames(
      observed_vector_coefficient_table
    ),
    ignore.case = TRUE,
    value = TRUE
  )[1]


observed_vector_estimate <-
  as.numeric(
    observed_vector_coefficient_table[
      observed_vector_row,
      "Estimate"
    ]
  )


observed_vector_standard_error <-
  as.numeric(
    observed_vector_coefficient_table[
      observed_vector_row,
      "Std. Error"
    ]
  )


observed_vector_p_value <-
  as.numeric(
    observed_vector_coefficient_table[
      observed_vector_row,
      "Pr(>|z|)"
    ]
  )


observed_vector_lower_CI <-
  observed_vector_estimate -
  1.96 *
  observed_vector_standard_error


observed_vector_upper_CI <-
  observed_vector_estimate +
  1.96 *
  observed_vector_standard_error


# ============================================================
# EXTRACT COMPLETED-PANEL FEMALE ANOPHELES RESULT
# ============================================================

completed_vector_coefficient_table <-
  summary(
    completed_panel_environmental_vector_model
  )$coefficients$cond


completed_vector_row <-
  grep(
    pattern = "anopheles",
    x = rownames(
      completed_vector_coefficient_table
    ),
    ignore.case = TRUE,
    value = TRUE
  )[1]


completed_vector_estimate <-
  as.numeric(
    completed_vector_coefficient_table[
      completed_vector_row,
      "Estimate"
    ]
  )


completed_vector_standard_error <-
  as.numeric(
    completed_vector_coefficient_table[
      completed_vector_row,
      "Std. Error"
    ]
  )


completed_vector_p_value <-
  as.numeric(
    completed_vector_coefficient_table[
      completed_vector_row,
      "Pr(>|z|)"
    ]
  )


completed_vector_lower_CI <-
  completed_vector_estimate -
  1.96 *
  completed_vector_standard_error


completed_vector_upper_CI <-
  completed_vector_estimate +
  1.96 *
  completed_vector_standard_error


# ============================================================
# EXTRACT BOOTSTRAP RESULTS
# ============================================================

bootstrap_mean_estimate <-
  as.numeric(
    bootstrap_final_summary$
      mean_bootstrap_coefficient
  )


bootstrap_standard_error <-
  as.numeric(
    bootstrap_final_summary$
      bootstrap_standard_error
  )


bootstrap_lower_CI <-
  as.numeric(
    bootstrap_final_summary$
      lower_95_percentile_coefficient
  )


bootstrap_upper_CI <-
  as.numeric(
    bootstrap_final_summary$
      upper_95_percentile_coefficient
  )


bootstrap_positive_percentage <-
  as.numeric(
    bootstrap_final_summary$
      percentage_positive_coefficients
  )


bootstrap_successful_repetitions <-
  as.numeric(
    bootstrap_final_summary$
      successful_repetitions
  )


# ============================================================
# CREATE FINAL RESULTS TABLE
# ============================================================

final_female_anopheles_results <-
  tibble::tibble(
    analysis = c(
      "Observed vector data",
      "Completed quarterly panel",
      "Two-stage bootstrap"
    ),
    
    role = c(
      "Primary direct-data analysis",
      "Secondary model-assisted analysis",
      "Uncertainty and stability assessment"
    ),
    
    observations_or_repetitions = c(
      stats::nobs(
        environmental_vector_model
      ),
      stats::nobs(
        completed_panel_environmental_vector_model
      ),
      bootstrap_successful_repetitions
    ),
    
    coefficient = c(
      observed_vector_estimate,
      completed_vector_estimate,
      bootstrap_mean_estimate
    ),
    
    standard_error = c(
      observed_vector_standard_error,
      completed_vector_standard_error,
      bootstrap_standard_error
    ),
    
    lower_95_interval = c(
      observed_vector_lower_CI,
      completed_vector_lower_CI,
      bootstrap_lower_CI
    ),
    
    upper_95_interval = c(
      observed_vector_upper_CI,
      completed_vector_upper_CI,
      bootstrap_upper_CI
    ),
    
    p_value = c(
      observed_vector_p_value,
      completed_vector_p_value,
      NA_real_
    ),
    
    percentage_positive_bootstrap_estimates = c(
      NA_real_,
      NA_real_,
      bootstrap_positive_percentage
    )
  ) %>%
  
  dplyr::mutate(
    dplyr::across(
      c(
        coefficient,
        standard_error,
        lower_95_interval,
        upper_95_interval,
        p_value,
        percentage_positive_bootstrap_estimates
      ),
      ~ round(
        .x,
        4
      )
    )
  )


# ============================================================
# PRINT FINAL RESULTS
# ============================================================

cat(
  "\nOBSERVED-ONLY COEFFICIENT NAME\n"
)

print(
  observed_vector_row
)


cat(
  "\nCOMPLETED-PANEL COEFFICIENT NAME\n"
)

print(
  completed_vector_row
)


cat(
  "\nFINAL FEMALE ANOPHELES RESULTS\n"
)

print(
  final_female_anopheles_results,
  width = Inf
)


# ============================================================
# SAVE FINAL RESULTS
# ============================================================

readr::write_csv(
  final_female_anopheles_results,
  file.path(
    vector_summary_folder,
    "final_female_anopheles_results.csv"
  )
)


saveRDS(
  final_female_anopheles_results,
  file.path(
    vector_summary_folder,
    "final_female_anopheles_results.rds"
  )
)


# ============================================================
# PART AJ: DIAGNOSTICS FOR THE PRIMARY VECTOR MODEL
# ============================================================

# Primary model:
# environmental_vector_model



library(DHARMa)


# ============================================================
# CREATE DIAGNOSTICS FOLDER
# ============================================================

diagnostics_folder <-
  "~/Malaria_Project/04_results/objective2_revised/11_model_diagnostics"

dir.create(
  diagnostics_folder,
  recursive = TRUE,
  showWarnings = FALSE
)


# ============================================================
# SIMULATE DHARMa RESIDUALS
# ============================================================

set.seed(123)

vector_model_simulated_residuals <-
  DHARMa::simulateResiduals(
    fittedModel = environmental_vector_model,
    n = 1000
  )


# ============================================================
# DISPLAY GENERAL DIAGNOSTIC PLOT
# ============================================================

plot(
  vector_model_simulated_residuals
)


# ============================================================
# SAVE GENERAL DIAGNOSTIC PLOT
# ============================================================

png(
  filename = file.path(
    diagnostics_folder,
    "primary_vector_model_DHARMa_diagnostics.png"
  ),
  width = 1800,
  height = 1400,
  res = 200
)

plot(
  vector_model_simulated_residuals
)

dev.off()


# ============================================================
# FORMAL DIAGNOSTIC TESTS
# ============================================================

vector_uniformity_test <-
  DHARMa::testUniformity(
    vector_model_simulated_residuals
  )

vector_dispersion_test <-
  DHARMa::testDispersion(
    vector_model_simulated_residuals
  )

vector_zero_inflation_test <-
  DHARMa::testZeroInflation(
    vector_model_simulated_residuals
  )

vector_outlier_test <-
  DHARMa::testOutliers(
    vector_model_simulated_residuals
  )


# ============================================================
# PRINT FORMAL TEST RESULTS
# ============================================================

cat(
  "\n============================================================\n"
)

cat(
  "UNIFORMITY TEST\n"
)

cat(
  "============================================================\n"
)

print(
  vector_uniformity_test
)


cat(
  "\n============================================================\n"
)

cat(
  "DISPERSION TEST\n"
)

cat(
  "============================================================\n"
)

print(
  vector_dispersion_test
)


cat(
  "\n============================================================\n"
)

cat(
  "ZERO-INFLATION TEST\n"
)

cat(
  "============================================================\n"
)

print(
  vector_zero_inflation_test
)


cat(
  "\n============================================================\n"
)

cat(
  "OUTLIER TEST\n"
)

cat(
  "============================================================\n"
)

print(
  vector_outlier_test
)


# ============================================================
# CREATE COMPACT DIAGNOSTIC SUMMARY TABLE
# ============================================================

vector_diagnostic_summary <-
  tibble::tibble(
    diagnostic_test = c(
      "Uniformity",
      "Dispersion",
      "Zero inflation",
      "Outliers"
    ),
    
    statistic = c(
      unname(
        vector_uniformity_test$statistic
      ),
      
      unname(
        vector_dispersion_test$statistic
      ),
      
      unname(
        vector_zero_inflation_test$statistic
      ),
      
      unname(
        vector_outlier_test$statistic
      )
    ),
    
    p_value = c(
      vector_uniformity_test$p.value,
      vector_dispersion_test$p.value,
      vector_zero_inflation_test$p.value,
      vector_outlier_test$p.value
    )
  ) %>%
  
  dplyr::mutate(
    conclusion = dplyr::case_when(
      diagnostic_test == "Uniformity" &
        p_value >= 0.05 ~
        "No evidence of non-uniform residuals",
      
      diagnostic_test == "Uniformity" &
        p_value < 0.05 ~
        "Evidence of non-uniform residuals",
      
      diagnostic_test == "Dispersion" &
        p_value >= 0.05 ~
        "No evidence of residual dispersion",
      
      diagnostic_test == "Dispersion" &
        p_value < 0.05 ~
        "Evidence of residual dispersion",
      
      diagnostic_test == "Zero inflation" &
        p_value >= 0.05 ~
        "No evidence of excess zeros",
      
      diagnostic_test == "Zero inflation" &
        p_value < 0.05 ~
        "Evidence of excess zeros",
      
      diagnostic_test == "Outliers" &
        p_value >= 0.05 ~
        "No evidence of excess outliers",
      
      diagnostic_test == "Outliers" &
        p_value < 0.05 ~
        "Evidence of excess outliers",
      
      TRUE ~
        NA_character_
    )
  ) %>%
  
  dplyr::mutate(
    dplyr::across(
      c(
        statistic,
        p_value
      ),
      ~ round(
        .x,
        4
      )
    )
  )


cat(
  "\n============================================================\n"
)

cat(
  "PRIMARY VECTOR MODEL DIAGNOSTIC SUMMARY\n"
)

cat(
  "============================================================\n"
)

print(
  vector_diagnostic_summary,
  width = Inf
)


# ============================================================
# SAVE DIAGNOSTIC SUMMARY
# ============================================================

readr::write_csv(
  vector_diagnostic_summary,
  file.path(
    diagnostics_folder,
    "primary_vector_model_diagnostic_summary.csv"
  )
)

saveRDS(
  vector_model_simulated_residuals,
  file.path(
    diagnostics_folder,
    "primary_vector_model_DHARMa_residuals.rds"
  )
)


# ============================================================
# CHECK SAVED FILES
# ============================================================

cat(
  "\nDiagnostic plot saved:",
  file.exists(
    file.path(
      diagnostics_folder,
      "primary_vector_model_DHARMa_diagnostics.png"
    )
  ),
  "\n"
)

cat(
  "Diagnostic summary saved:",
  file.exists(
    file.path(
      diagnostics_folder,
      "primary_vector_model_diagnostic_summary.csv"
    )
  ),
  "\n"
)

cat(
  "DHARMa residual object saved:",
  file.exists(
    file.path(
      diagnostics_folder,
      "primary_vector_model_DHARMa_residuals.rds"
    )
  ),
  "\n"
)

cat(
  "\nDiagnostics folder:\n",
  diagnostics_folder,
  "\n"
)



# ============================================================
# PART AK: LOAD KENYA COUNTY BOUNDARIES
# ============================================================

library(sf)


# ============================================================
# DEFINE COUNTY SHAPEFILE PATH
# ============================================================

county_shapefile_path <-
  "/home/guest/Malaria_Project/01_raw_data/shapefiles/kenya_counties/ken_admin1.shp"


# ============================================================
# LOAD KENYA COUNTY BOUNDARIES
# ============================================================

kenya_counties <-
  sf::st_read(
    county_shapefile_path,
    quiet = TRUE
  )


# ============================================================
# CHECK THE SPATIAL OBJECT
# ============================================================

cat(
  "\nKENYA COUNTY BOUNDARIES LOADED\n"
)

cat(
  "Number of spatial features:",
  nrow(
    kenya_counties
  ),
  "\n"
)

cat(
  "Coordinate reference system:\n"
)

print(
  sf::st_crs(
    kenya_counties
  )
)

cat(
  "\nAVAILABLE COLUMN NAMES\n"
)

print(
  names(
    kenya_counties
  )
)

cat(
  "\nFIRST SIX RECORDS\n"
)

print(
  head(
    sf::st_drop_geometry(
      kenya_counties
    )
  )
)


# ============================================================
# CHECK GEOMETRY VALIDITY
# ============================================================

cat(
  "\nInvalid geometries:",
  sum(
    !sf::st_is_valid(
      kenya_counties
    )
  ),
  "\n"
)

# ============================================================
# PART AL: RESIDUAL SPATIAL AUTOCORRELATION
# ============================================================

library(sf)
library(spdep)
library(dplyr)
library(ggplot2)


# ============================================================
# CREATE COUNTY-LEVEL RESIDUAL SUMMARY
# ============================================================

vector_residual_data <-
  vector_model_data %>%
  dplyr::mutate(
    DHARMa_residual =
      vector_model_simulated_residuals$scaledResiduals
  )


county_residual_summary <-
  vector_residual_data %>%
  dplyr::group_by(
    county
  ) %>%
  dplyr::summarise(
    observations =
      dplyr::n(),
    
    mean_residual =
      mean(
        DHARMa_residual,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )


cat(
  "\nCOUNTY-LEVEL RESIDUAL SUMMARY\n"
)

print(
  county_residual_summary,
  width = Inf
)


# ============================================================
# JOIN RESIDUALS TO COUNTY BOUNDARIES
# ============================================================

study_county_residual_map <-
  kenya_counties %>%
  dplyr::rename(
    county = adm1_name
  ) %>%
  dplyr::inner_join(
    county_residual_summary,
    by = "county"
  )


cat(
  "\nCOUNTIES MATCHED TO THE SHAPEFILE:",
  nrow(
    study_county_residual_map
  ),
  "\n"
)


cat(
  "\nCOUNTIES NOT MATCHED TO THE SHAPEFILE\n"
)

print(
  dplyr::anti_join(
    county_residual_summary,
    sf::st_drop_geometry(
      kenya_counties
    ) %>%
      dplyr::transmute(
        county = adm1_name
      ),
    by = "county"
  )
)


# ============================================================
# CHECK THAT ALL 12 COUNTIES MATCHED
# ============================================================

if (
  nrow(
    study_county_residual_map
  ) != 12
) {
  
  stop(
    "Not all 12 study counties matched the shapefile. Check county names before continuing."
  )
}


# ============================================================
# CREATE COUNTY CENTROID COORDINATES
# ============================================================

study_county_coordinates <-
  study_county_residual_map %>%
  sf::st_drop_geometry() %>%
  dplyr::select(
    county,
    center_lon,
    center_lat
  )


coordinate_matrix <-
  as.matrix(
    study_county_coordinates[
      ,
      c(
        "center_lon",
        "center_lat"
      )
    ]
  )


# ============================================================
# CREATE 3-NEAREST-NEIGHBOUR SPATIAL WEIGHTS
# ============================================================

county_knn <-
  spdep::knearneigh(
    coordinate_matrix,
    k = 3,
    longlat = TRUE
  )


county_neighbours <-
  spdep::knn2nb(
    county_knn,
    row.names =
      study_county_coordinates$county
  )


county_spatial_weights <-
  spdep::nb2listw(
    county_neighbours,
    style = "W",
    zero.policy = TRUE
  )


cat(
  "\nNUMBER OF NEIGHBOURS PER COUNTY\n"
)

print(
  spdep::card(
    county_neighbours
  )
)


# ============================================================
# GLOBAL MORAN'S I TEST
# ============================================================

residual_moran_test <-
  spdep::moran.test(
    study_county_residual_map$mean_residual,
    listw = county_spatial_weights,
    zero.policy = TRUE,
    alternative = "two.sided"
  )


cat(
  "\n============================================================\n"
)

cat(
  "GLOBAL MORAN'S I FOR COUNTY-LEVEL MODEL RESIDUALS\n"
)

cat(
  "============================================================\n"
)

print(
  residual_moran_test
)


# ============================================================
# PERMUTATION MORAN'S I TEST
# ============================================================

set.seed(123)

residual_moran_permutation <-
  spdep::moran.mc(
    study_county_residual_map$mean_residual,
    listw = county_spatial_weights,
    nsim = 999,
    zero.policy = TRUE,
    alternative = "two.sided"
  )


cat(
  "\n============================================================\n"
)

cat(
  "PERMUTATION MORAN'S I TEST\n"
)

cat(
  "============================================================\n"
)

print(
  residual_moran_permutation
)


# ============================================================
# CREATE MORAN'S I SUMMARY TABLE
# ============================================================

residual_moran_summary <-
  tibble::tibble(
    model =
      "Environmental plus observed female Anopheles",
    
    residual_level =
      "County mean DHARMa residual",
    
    spatial_weights =
      "3-nearest neighbours",
    
    counties =
      nrow(
        study_county_residual_map
      ),
    
    morans_I =
      unname(
        residual_moran_test$estimate[
          "Moran I statistic"
        ]
      ),
    
    expected_I =
      unname(
        residual_moran_test$estimate[
          "Expectation"
        ]
      ),
    
    analytical_p_value =
      residual_moran_test$p.value,
    
    permutation_p_value =
      residual_moran_permutation$p.value
  ) %>%
  
  dplyr::mutate(
    conclusion =
      dplyr::case_when(
        permutation_p_value < 0.05 &
          morans_I > 0 ~
          "Significant positive residual spatial autocorrelation",
        
        permutation_p_value < 0.05 &
          morans_I < 0 ~
          "Significant negative residual spatial autocorrelation",
        
        permutation_p_value >= 0.05 ~
          "No significant residual spatial autocorrelation",
        
        TRUE ~
          NA_character_
      )
  ) %>%
  
  dplyr::mutate(
    dplyr::across(
      c(
        morans_I,
        expected_I,
        analytical_p_value,
        permutation_p_value
      ),
      ~ round(
        .x,
        4
      )
    )
  )


cat(
  "\n============================================================\n"
)

cat(
  "RESIDUAL SPATIAL AUTOCORRELATION SUMMARY\n"
)

cat(
  "============================================================\n"
)

print(
  residual_moran_summary,
  width = Inf
)


# ============================================================
# CREATE RESIDUAL MAP
# ============================================================

residual_spatial_map <-
  ggplot2::ggplot(
    study_county_residual_map
  ) +
  
  ggplot2::geom_sf(
    ggplot2::aes(
      fill = mean_residual
    ),
    linewidth = 0.3
  ) +
  
  ggplot2::labs(
    title =
      "County-level residuals from the primary vector model",
    
    subtitle =
      "Mean DHARMa residual by study county",
    
    fill =
      "Mean residual"
  ) +
  
  ggplot2::theme_minimal()


print(
  residual_spatial_map
)


# ============================================================
# SAVE RESULTS
# ============================================================

ggplot2::ggsave(
  filename =
    file.path(
      diagnostics_folder,
      "primary_vector_model_county_residual_map.png"
    ),
  
  plot =
    residual_spatial_map,
  
  width = 9,
  height = 7,
  dpi = 300
)


readr::write_csv(
  residual_moran_summary,
  file.path(
    diagnostics_folder,
    "primary_vector_model_residual_morans_I.csv"
  )
)


readr::write_csv(
  county_residual_summary,
  file.path(
    diagnostics_folder,
    "primary_vector_model_county_residuals.csv"
  )
)


saveRDS(
  study_county_residual_map,
  file.path(
    diagnostics_folder,
    "primary_vector_model_county_residual_map.rds"
  )
)


# ============================================================
# CHECK SAVED OUTPUTS
# ============================================================

cat(
  "\nMoran's I summary saved:",
  file.exists(
    file.path(
      diagnostics_folder,
      "primary_vector_model_residual_morans_I.csv"
    )
  ),
  "\n"
)

cat(
  "County residual map saved:",
  file.exists(
    file.path(
      diagnostics_folder,
      "primary_vector_model_county_residual_map.png"
    )
  ),
  "\n"
)

