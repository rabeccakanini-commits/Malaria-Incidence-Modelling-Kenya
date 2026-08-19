# ==========================================================
# 01_clean_malaria_cases_2016_2025.R
# Project: Malaria spatio-temporal modelling in Kenya
# Purpose: Clean malaria case data for 2016–2025
# ==========================================================


# STEP 1: Set project and load packages

rm(list = ls())

setwd("~/Malaria_Project")

library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)
library(janitor)


# STEP 2: Define folders

raw_malaria_dir <- "01_raw_data/malaria_cases"
clean_malaria_dir <- "02_clean_data/malaria"


# STEP 3: List malaria raw files

malaria_files <- tibble(
  file_name = list.files(
    path = raw_malaria_dir,
    pattern = "\\.csv$",
    full.names = FALSE
  )
) %>%
  mutate(
    file_path = file.path(raw_malaria_dir, file_name)
  )

malaria_files


# STEP 4: Inspect column names for all malaria files

column_check <- malaria_files %>%
  rowwise() %>%
  mutate(
    column_number = list(seq_along(names(read_csv(file_path, show_col_types = FALSE)))),
    column_name = list(names(read_csv(file_path, show_col_types = FALSE)))
  ) %>%
  ungroup() %>%
  select(file_name, column_number, column_name) %>%
  unnest(cols = c(column_number, column_name))

print(column_check, n = Inf)

# STEP 5: Inspect full malaria-related indicator names 

indicator_check <- malaria_files %>%
  rowwise() %>%
  mutate(
    indicators = list(
      read_csv(file_path, show_col_types = FALSE) %>%
        clean_names() %>%
        distinct(dataname) %>%
        arrange(dataname)
    )
  ) %>%
  ungroup() %>%
  select(file_name, indicators) %>%
  unnest(indicators) %>%
  filter(str_detect(str_to_lower(dataname), "malaria"))

indicator_check %>%
  group_by(file_name) %>%
  summarise(
    indicators = paste(dataname, collapse = "\n"),
    .groups = "drop"
  ) %>%
  rowwise() %>%
  do({
    cat("\n============================================\n")
    cat("FILE:", .$file_name, "\n")
    cat("============================================\n")
    cat(.$indicators, "\n")
    data.frame()
  })

# STEP 6: Inspect county names in all malaria files

county_check <- malaria_files %>%
  rowwise() %>%
  mutate(
    counties = list(
      read_csv(file_path, show_col_types = FALSE) %>%
        clean_names() %>%
        distinct(orgunitlevel2) %>%
        arrange(orgunitlevel2)
    )
  ) %>%
  ungroup() %>%
  select(file_name, counties) %>%
  unnest(counties)

county_summary <- county_check %>%
  group_by(file_name) %>%
  summarise(
    number_of_counties = n_distinct(orgunitlevel2),
    .groups = "drop"
  )

print(county_summary, n = Inf)

print(county_check, n = Inf, width = Inf)

# STEP 7: Inspect monthly columns in all malaria files

month_check <- malaria_files %>%
  rowwise() %>%
  mutate(
    month_columns = list(
      names(read_csv(file_path, show_col_types = FALSE) %>% clean_names())[
        str_detect(
          names(read_csv(file_path, show_col_types = FALSE) %>% clean_names()),
          "january|february|march|april|may|june|july|august|september|october|november|december"
        )
      ]
    )
  ) %>%
  ungroup() %>%
  select(file_name, month_columns) %>%
  unnest(month_columns)

month_summary <- month_check %>%
  group_by(file_name) %>%
  summarise(
    number_of_month_columns = n(),
    first_month_column = first(month_columns),
    last_month_column = last(month_columns),
    .groups = "drop"
  )

print(month_summary, n = Inf)

print(month_check, n = Inf)

# STEP 8: Define cleaning rules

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

case_indicators <- c(
  "Confirmed Malaria (only Positive cases) <5 yrs",
  "Confirmed Malaria (only Positive cases) >5 yrs"
)

test_indicators <- c(
  "MOH 705A Rev 2020_ Tested for Malaria <5 yrs",
  "MOH 705A Rev 2020_ Tested for Malaria >5 yrs"
)

selected_malaria_files <- tibble(
  year = 2016:2025,
  file_name = c(
    "Confirmed malaria cases - 2014 - 2016.csv",
    "Malaria data 2017.csv",
    "Malaria data 2018.csv",
    "Malaria data 2019.csv",
    "Malaria data 2020.csv",
    "Malaria data 2021.csv",
    "Malaria data 2022.csv",
    "Malaria data 2023.csv",
    "Malaria data 2024.csv",
    "Malaria tests and Cases data (2).csv"
  )
) %>%
  mutate(
    file_path = file.path(raw_malaria_dir, file_name),
    file_exists = file.exists(file_path)
  )

selected_malaria_files

# STEP 9: Create a function to clean malaria cases for one year

clean_one_malaria_year <- function(cleaning_year) {
  
  malaria_file <- selected_malaria_files %>%
    filter(year == cleaning_year)
  
  raw_data <- read_csv(malaria_file$file_path, show_col_types = FALSE) %>%
    clean_names()
  
  raw_selected <- raw_data %>%
    filter(dataname %in% case_indicators) %>%
    mutate(
      county = str_squish(orgunitlevel2),
      county = str_to_title(county),
      county = str_replace_all(county, " County$", ""),
      county = str_replace_all(county, "Elgeyo Marakwet", "Elgeyo-Marakwet"),
      county = str_replace_all(county, "Elgeyo-marakwet", "Elgeyo-Marakwet")
    ) %>%
    filter(county %in% study_counties)
  
  month_columns <- names(raw_selected)[
    str_detect(names(raw_selected), paste0("_", cleaning_year, "$"))
  ]
  
  clean_long <- raw_selected %>%
    pivot_longer(
      cols = all_of(month_columns),
      names_to = "month_text",
      values_to = "value"
    ) %>%
    mutate(
      month_text = str_replace_all(month_text, "_", " "),
      date = parse_date_time(month_text, orders = "B Y"),
      date = as.Date(date),
      value = parse_number(as.character(value)),
      indicator = case_when(
        dataname == "Confirmed Malaria (only Positive cases) <5 yrs" ~ "cases_under5",
        dataname == "Confirmed Malaria (only Positive cases) >5 yrs" ~ "cases_over5"
      )
    )
  
  clean_wide <- clean_long %>%
    group_by(county, orgunitlevel3, date, indicator) %>%
    summarise(
      value = sum(value, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    pivot_wider(
      names_from = indicator,
      values_from = value,
      values_fill = 0
    ) %>%
    mutate(
      malaria_cases = cases_under5 + cases_over5
    )
  
  clean_county_month <- clean_wide %>%
    group_by(county, date) %>%
    summarise(
      malaria_cases = sum(malaria_cases, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      year = year(date),
      month = month(date)
    ) %>%
    select(
      county,
      date,
      year,
      month,
      malaria_cases
    ) %>%
    arrange(county, date)
  
  return(clean_county_month)
}

# STEP 10: Clean malaria cases for all study years

malaria_cases_2016_2025 <- study_years %>%
  lapply(clean_one_malaria_year) %>%
  bind_rows() %>%
  arrange(county, date)

malaria_cases_2016_2025

# STEP 11: Check final cleaned malaria cases dataset

malaria_cases_check <- malaria_cases_2016_2025 %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    months = n_distinct(date),
    missing_cases = sum(is.na(malaria_cases)),
    total_cases = sum(malaria_cases, na.rm = TRUE),
    minimum_cases = min(malaria_cases, na.rm = TRUE),
    maximum_cases = max(malaria_cases, na.rm = TRUE)
  )

malaria_cases_check

# STEP 12: Check rows by year

malaria_cases_by_year <- malaria_cases_2016_2025 %>%
  count(year)

malaria_cases_by_year

# STEP 13: Check rows by county

malaria_cases_by_county <- malaria_cases_2016_2025 %>%
  count(county)

malaria_cases_by_county

# STEP 14: Final quality checks before saving

final_missing_check <- malaria_cases_2016_2025 %>%
  summarise(
    missing_county = sum(is.na(county)),
    missing_date = sum(is.na(date)),
    missing_year = sum(is.na(year)),
    missing_month = sum(is.na(month)),
    missing_malaria_cases = sum(is.na(malaria_cases))
  )

final_duplicate_check <- malaria_cases_2016_2025 %>%
  count(county, date) %>%
  filter(n > 1)

final_negative_check <- malaria_cases_2016_2025 %>%
  filter(malaria_cases < 0)

final_year_check <- malaria_cases_2016_2025 %>%
  count(year)

final_county_check <- malaria_cases_2016_2025 %>%
  count(county)

final_date_range_check <- malaria_cases_2016_2025 %>%
  summarise(
    first_date = min(date),
    last_date = max(date)
  )

final_missing_check
final_duplicate_check
final_negative_check
final_year_check
final_county_check
final_date_range_check

# STEP 15: Save cleaned malaria cases dataset

write_csv(
  malaria_cases_2016_2025,
  file.path(clean_malaria_dir, "malaria_cases_2016_2025_county_month.csv")
)