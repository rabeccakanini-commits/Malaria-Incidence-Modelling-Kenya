# ==========================================================
# 06_clean_vector_data_2016_2025_FINAL.R
# Project: Malaria spatio-temporal modelling in Kenya
# Purpose: Clean vector surveillance data for 2016–2025
# ==========================================================

rm(list = ls())
setwd("~/Malaria_Project")

library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(lubridate)
library(janitor)

# Folders
raw_vector_dir <- "01_raw_data/vector_surveillance"
clean_vector_dir <- "02_clean_data/vector"

dir.create(clean_vector_dir, recursive = TRUE, showWarnings = FALSE)

# Study period
start_year <- 2016
end_year <- 2025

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

# Function to standardise county names
standardise_county <- function(x) {
  x %>%
    str_squish() %>%
    str_remove("\\s+County$") %>%
    str_to_title() %>%
    str_replace("Elgeyo Marakwet", "Elgeyo-Marakwet")
}

# Function to standardise Anopheles species names
standardise_species <- function(x) {
  x_clean <- str_to_lower(str_squish(x))
  
  case_when(
    str_detect(x_clean, "gambiae") ~ "gambiae_sl",
    str_detect(x_clean, "funestus") ~ "funestus_sl",
    str_detect(x_clean, "unknown") ~ "unknown",
    is.na(x_clean) | x_clean == "" | x_clean == "na" ~ NA_character_,
    TRUE ~ "other_anopheles"
  )
}

# ==========================================================
# STEP 1: Read raw vector datasets
# ==========================================================

emfl_data <- read_csv(
  file.path(raw_vector_dir, "EMFL-All data (10).csv"),
  col_types = cols(.default = "c")
)

moh_data <- read_csv(
  file.path(raw_vector_dir, "MoH data overall.csv"),
  col_types = cols(.default = "c")
)

nmcp_data <- read_csv(
  file.path(raw_vector_dir, "NMCP_Merged_Morpho_Household_data_April2026.csv"),
  col_types = cols(.default = "c")
)

# ==========================================================
# STEP 2: Inspect raw dataset sizes
# ==========================================================

raw_vector_size_check <- tibble(
  dataset = c("MoH", "NMCP", "EMFL"),
  rows = c(nrow(moh_data), nrow(nmcp_data), nrow(emfl_data)),
  columns = c(ncol(moh_data), ncol(nmcp_data), ncol(emfl_data))
)

raw_vector_size_check

# ==========================================================
# STEP 3: Inspect column names
# ==========================================================

moh_columns <- names(moh_data)
nmcp_columns <- names(nmcp_data)
emfl_columns <- names(emfl_data)

moh_columns
nmcp_columns
emfl_columns

# =========================================================
# STEP 4: Inspect date and year coverage
# =========================================================

# MoH: use YEAROFCOLLECTION and MONTH because DATE has mixed formats
moh_year_check <- moh_data %>%
  mutate(
    year = as.numeric(YEAROFCOLLECTION),
    month = match(str_to_title(MONTH), month.name)
  ) %>%
  summarise(
    dataset = "MoH",
    rows = n(),
    missing_year = sum(is.na(year)),
    missing_month = sum(is.na(month)),
    first_year = min(year, na.rm = TRUE),
    last_year = max(year, na.rm = TRUE)
  )

moh_by_year <- moh_data %>%
  mutate(
    year = as.numeric(YEAROFCOLLECTION)
  ) %>%
  count(year) %>%
  arrange(year)

# NMCP: use Collection_Date
nmcp_year_check <- nmcp_data %>%
  mutate(
    date_original = dmy(Collection_Date),
    year = year(date_original),
    month = month(date_original)
  ) %>%
  summarise(
    dataset = "NMCP",
    rows = n(),
    missing_date = sum(is.na(date_original)),
    first_date = min(date_original, na.rm = TRUE),
    last_date = max(date_original, na.rm = TRUE),
    first_year = min(year, na.rm = TRUE),
    last_year = max(year, na.rm = TRUE)
  )

nmcp_by_year <- nmcp_data %>%
  mutate(
    date_original = dmy(Collection_Date),
    year = year(date_original)
  ) %>%
  count(year) %>%
  arrange(year)

# EMFL: use date_of_collection
emfl_year_check <- emfl_data %>%
  mutate(
    date_original = parse_date_time(
      date_of_collection,
      orders = c("d-B-Y", "d-b-Y", "d B Y", "d b Y")
    ) %>% as.Date(),
    year = year(date_original),
    month = month(date_original)
  ) %>%
  summarise(
    dataset = "EMFL",
    rows = n(),
    missing_date = sum(is.na(date_original)),
    first_date = min(date_original, na.rm = TRUE),
    last_date = max(date_original, na.rm = TRUE),
    first_year = min(year, na.rm = TRUE),
    last_year = max(year, na.rm = TRUE)
  )

emfl_by_year <- emfl_data %>%
  mutate(
    date_original = parse_date_time(
      date_of_collection,
      orders = c("d-B-Y", "d-b-Y", "d B Y", "d b Y")
    ) %>% as.Date(),
    year = year(date_original)
  ) %>%
  count(year) %>%
  arrange(year)

moh_year_check
moh_by_year

nmcp_year_check
nmcp_by_year

emfl_year_check
emfl_by_year

# ==========================================================
# STEP 5: Inspect MoH records with missing year or month
# ==========================================================

moh_missing_year_month <- moh_data %>%
  mutate(
    year = as.numeric(YEAROFCOLLECTION),
    month_number = match(str_to_title(MONTH), month.name)
  ) %>%
  filter(
    is.na(year) | is.na(month_number)
  ) %>%
  select(
    SPECIMENID,
    DATE,
    YEAROFCOLLECTION,
    MONTH,
    COUNTY,
    SUBCOUNTY,
    VILLAGE,
    SPECIES,
    SEX,
    METHODCOLLECTION
  )

moh_missing_year_month_check <- moh_missing_year_month %>%
  summarise(
    rows = n(),
    missing_YEAROFCOLLECTION = sum(is.na(YEAROFCOLLECTION) | YEAROFCOLLECTION == ""),
    missing_MONTH = sum(is.na(MONTH) | MONTH == "")
  )

moh_empty_rows_check <- moh_missing_year_month %>%
  mutate(
    all_key_fields_missing =
      (is.na(DATE) | DATE == "") &
      (is.na(YEAROFCOLLECTION) | YEAROFCOLLECTION == "") &
      (is.na(MONTH) | MONTH == "") &
      (is.na(COUNTY) | COUNTY == "") &
      (is.na(SPECIES) | SPECIES == "") &
      (is.na(SEX) | SEX == "")
  ) %>%
  count(all_key_fields_missing)

moh_incomplete_date_rows <- moh_missing_year_month %>%
  mutate(
    all_key_fields_missing =
      (is.na(DATE) | DATE == "") &
      (is.na(YEAROFCOLLECTION) | YEAROFCOLLECTION == "") &
      (is.na(MONTH) | MONTH == "") &
      (is.na(COUNTY) | COUNTY == "") &
      (is.na(SPECIES) | SPECIES == "") &
      (is.na(SEX) | SEX == "")
  ) %>%
  filter(all_key_fields_missing == FALSE)

moh_incomplete_date_summary <- moh_incomplete_date_rows %>%
  summarise(
    rows = n(),
    missing_DATE = sum(is.na(DATE) | DATE == ""),
    missing_YEAROFCOLLECTION = sum(is.na(YEAROFCOLLECTION) | YEAROFCOLLECTION == ""),
    missing_MONTH = sum(is.na(MONTH) | MONTH == ""),
    missing_COUNTY = sum(is.na(COUNTY) | COUNTY == ""),
    missing_SPECIES = sum(is.na(SPECIES) | SPECIES == ""),
    missing_SEX = sum(is.na(SEX) | SEX == "")
  )

moh_incomplete_date_values <- moh_incomplete_date_rows %>%
  count(DATE, YEAROFCOLLECTION, MONTH, sort = TRUE)

moh_missing_year_month_check
moh_empty_rows_check
moh_incomplete_date_summary
moh_incomplete_date_values

# ==========================================================
# STEP 6: Inspect county coverage before filtering
# ==========================================================

# MoH county coverage
moh_county_check <- moh_data %>%
  mutate(
    county = standardise_county(COUNTY)
  ) %>%
  count(county, sort = TRUE)

moh_study_county_check <- moh_county_check %>%
  filter(county %in% study_counties)

moh_missing_study_counties <- setdiff(
  study_counties,
  moh_study_county_check$county
)

# NMCP county coverage
nmcp_county_check <- nmcp_data %>%
  mutate(
    county = standardise_county(County_household)
  ) %>%
  count(county, sort = TRUE)

nmcp_study_county_check <- nmcp_county_check %>%
  filter(county %in% study_counties)

nmcp_missing_study_counties <- setdiff(
  study_counties,
  nmcp_study_county_check$county
)

# EMFL county coverage
emfl_county_check <- emfl_data %>%
  mutate(
    county = standardise_county(county_name)
  ) %>%
  count(county, sort = TRUE)

emfl_study_county_check <- emfl_county_check %>%
  filter(county %in% study_counties)

emfl_missing_study_counties <- setdiff(
  study_counties,
  emfl_study_county_check$county
)

moh_study_county_check
moh_missing_study_counties

nmcp_study_county_check
nmcp_missing_study_counties

emfl_study_county_check
emfl_missing_study_counties

# ==========================================================
# STEP 7: Inspect species, sex, and count variables
# ==========================================================

# MoH species and sex
moh_species_check <- moh_data %>%
  count(SPECIES, sort = TRUE)

moh_sex_check <- moh_data %>%
  count(SEX, sort = TRUE)

# NMCP Anopheles species and sex columns
nmcp_species_check <- nmcp_data %>%
  count(Species_Anopheles, sort = TRUE)

nmcp_sex_check <- nmcp_data %>%
  count(Sex_Anopheles, sort = TRUE)

nmcp_anopheles_count_check <- nmcp_data %>%
  mutate(
    number_of_anopheles = as.numeric(na_if(Number_of_Anopheles, "na"))
  ) %>%
  summarise(
    rows = n(),
    missing_number_of_anopheles = sum(is.na(number_of_anopheles)),
    min_number_of_anopheles = min(number_of_anopheles, na.rm = TRUE),
    max_number_of_anopheles = max(number_of_anopheles, na.rm = TRUE),
    total_number_of_anopheles = sum(number_of_anopheles, na.rm = TRUE)
  )

# EMFL species, sex, and count columns
emfl_species_check <- emfl_data %>%
  count(genus, sort = TRUE)

emfl_sex_check <- emfl_data %>%
  count(mosquito_sex, sort = TRUE)

emfl_count_check <- emfl_data %>%
  mutate(
    no_of_mosquito_num = as.numeric(no_of_mosquito),
    no_of_anoph_males_num = as.numeric(no_of_anoph_males),
    no_of_anoph_females_num = as.numeric(no_of_anoph_females)
  ) %>%
  summarise(
    rows = n(),
    missing_no_of_mosquito = sum(is.na(no_of_mosquito_num)),
    missing_no_of_anoph_males = sum(is.na(no_of_anoph_males_num)),
    missing_no_of_anoph_females = sum(is.na(no_of_anoph_females_num)),
    total_mosquitoes = sum(no_of_mosquito_num, na.rm = TRUE),
    total_anoph_males = sum(no_of_anoph_males_num, na.rm = TRUE),
    total_anoph_females = sum(no_of_anoph_females_num, na.rm = TRUE)
  )

moh_species_check
moh_sex_check

nmcp_species_check
nmcp_sex_check
nmcp_anopheles_count_check

emfl_species_check
emfl_sex_check
emfl_count_check

# ==========================================================
# STEP 8: Inspect repeated identifiers before cleaning
# ==========================================================

# NMCP:
# We check whether Unique_ID, HH_Unique_ID, and Composite_Key are repeated.
# This helps us avoid overcounting repeated mosquito counts.

nmcp_identifier_check <- nmcp_data %>%
  mutate(
    county = standardise_county(County_household),
    date_original = dmy(Collection_Date),
    year = year(date_original)
  ) %>%
  filter(
    county %in% study_counties,
    year >= start_year,
    year <= end_year
  ) %>%
  summarise(
    rows = n(),
    unique_Unique_ID = n_distinct(Unique_ID, na.rm = TRUE),
    unique_HH_Unique_ID = n_distinct(HH_Unique_ID, na.rm = TRUE),
    unique_Composite_Key = n_distinct(Composite_Key, na.rm = TRUE)
  )

nmcp_unique_id_repeats <- nmcp_data %>%
  mutate(
    county = standardise_county(County_household),
    date_original = dmy(Collection_Date),
    year = year(date_original)
  ) %>%
  filter(
    county %in% study_counties,
    year >= start_year,
    year <= end_year,
    !is.na(Unique_ID)
  ) %>%
  count(Unique_ID, sort = TRUE) %>%
  filter(n > 1)


# EMFL:
# We create a collection_id from cup_id_value, program_instance, or tei_uid.
# Then we check whether the same collection_id appears more than once.

emfl_identifier_check <- emfl_data %>%
  mutate(
    county = standardise_county(county_name),
    date_original = parse_date_time(
      date_of_collection,
      orders = c("d-B-Y", "d-b-Y", "d B Y", "d b Y")
    ) %>% as.Date(),
    year = year(date_original),
    collection_id = coalesce(cup_id_value, program_instance, tei_uid)
  ) %>%
  filter(
    county %in% study_counties,
    year >= start_year,
    year <= end_year
  ) %>%
  summarise(
    rows = n(),
    unique_program_instance = n_distinct(program_instance, na.rm = TRUE),
    unique_tei_uid = n_distinct(tei_uid, na.rm = TRUE),
    unique_cup_id_value = n_distinct(cup_id_value, na.rm = TRUE),
    unique_collection_id = n_distinct(collection_id, na.rm = TRUE)
  )

emfl_collection_id_repeats <- emfl_data %>%
  mutate(
    county = standardise_county(county_name),
    date_original = parse_date_time(
      date_of_collection,
      orders = c("d-B-Y", "d-b-Y", "d B Y", "d b Y")
    ) %>% as.Date(),
    year = year(date_original),
    collection_id = coalesce(cup_id_value, program_instance, tei_uid)
  ) %>%
  filter(
    county %in% study_counties,
    year >= start_year,
    year <= end_year,
    !is.na(collection_id)
  ) %>%
  count(collection_id, sort = TRUE) %>%
  filter(n > 1)

nmcp_identifier_check
head(nmcp_unique_id_repeats, 20)

emfl_identifier_check
head(emfl_collection_id_repeats, 20)

# ==========================================================
# STEP 9: Inspect whether mosquito counts are repeated within identifiers
# ==========================================================

# NMCP: Check whether Number_of_Anopheles is repeated within each Unique_ID
nmcp_count_repetition_check <- nmcp_data %>%
  mutate(
    county = standardise_county(County_household),
    date_original = dmy(Collection_Date),
    year = year(date_original),
    number_of_anopheles = as.numeric(na_if(Number_of_Anopheles, "na"))
  ) %>%
  filter(
    county %in% study_counties,
    year >= start_year,
    year <= end_year,
    !is.na(Unique_ID)
  ) %>%
  group_by(Unique_ID) %>%
  summarise(
    rows_per_unique_id = n(),
    county = first(county),
    first_date = min(date_original, na.rm = TRUE),
    last_date = max(date_original, na.rm = TRUE),
    unique_dates = n_distinct(date_original, na.rm = TRUE),
    unique_anopheles_values = n_distinct(number_of_anopheles, na.rm = TRUE),
    first_anopheles_value = first(number_of_anopheles),
    max_anopheles_value = max(number_of_anopheles, na.rm = TRUE),
    sum_anopheles_if_rows_summed = sum(number_of_anopheles, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(rows_per_unique_id))

# EMFL: Check whether count values are repeated within each collection_id
emfl_count_repetition_check <- emfl_data %>%
  mutate(
    county = standardise_county(county_name),
    date_original = parse_date_time(
      date_of_collection,
      orders = c("d-B-Y", "d-b-Y", "d B Y", "d b Y")
    ) %>% as.Date(),
    year = year(date_original),
    collection_id = coalesce(cup_id_value, program_instance, tei_uid),
    no_of_mosquito_num = as.numeric(no_of_mosquito),
    no_of_anoph_males_num = as.numeric(no_of_anoph_males),
    no_of_anoph_females_num = as.numeric(no_of_anoph_females)
  ) %>%
  filter(
    county %in% study_counties,
    year >= start_year,
    year <= end_year,
    !is.na(collection_id)
  ) %>%
  group_by(collection_id) %>%
  summarise(
    rows_per_collection_id = n(),
    county = first(county),
    first_date = min(date_original, na.rm = TRUE),
    last_date = max(date_original, na.rm = TRUE),
    unique_dates = n_distinct(date_original, na.rm = TRUE),
    unique_female_counts = n_distinct(no_of_anoph_females_num, na.rm = TRUE),
    first_female_count = first(no_of_anoph_females_num),
    max_female_count = max(no_of_anoph_females_num, na.rm = TRUE),
    sum_female_if_rows_summed = sum(no_of_anoph_females_num, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(rows_per_collection_id))

head(nmcp_count_repetition_check, 20)
head(emfl_count_repetition_check, 20)

# View NMCP repetition check clearly

nmcp_count_repetition_check %>%
  select(
    Unique_ID,
    rows_per_unique_id,
    county,
    first_date,
    last_date,
    unique_dates,
    unique_anopheles_values,
    first_anopheles_value,
    max_anopheles_value,
    sum_anopheles_if_rows_summed
  ) %>%
  head(20) %>%
  as.data.frame()

# View EMFL repetition check clearly

emfl_count_repetition_check %>%
  select(
    collection_id,
    rows_per_collection_id,
    county,
    first_date,
    last_date,
    unique_dates,
    unique_female_counts,
    first_female_count,
    max_female_count,
    sum_female_if_rows_summed
  ) %>%
  head(20) %>%
  as.data.frame()

# ==========================================================
# STEP 10: Inspect NMCP repeated records by Unique_ID and date
# ==========================================================

nmcp_unique_id_date_check <- nmcp_data %>%
  mutate(
    county = standardise_county(County_household),
    date_original = dmy(Collection_Date),
    year = year(date_original),
    number_of_anopheles = as.numeric(na_if(Number_of_Anopheles, "na"))
  ) %>%
  filter(
    county %in% study_counties,
    year >= start_year,
    year <= end_year,
    !is.na(Unique_ID),
    !is.na(date_original)
  ) %>%
  group_by(Unique_ID, date_original) %>%
  summarise(
    rows_per_unique_id_date = n(),
    county = first(county),
    unique_anopheles_values = n_distinct(number_of_anopheles, na.rm = TRUE),
    first_anopheles_value = first(number_of_anopheles),
    max_anopheles_value = max(number_of_anopheles, na.rm = TRUE),
    sum_anopheles_if_rows_summed = sum(number_of_anopheles, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(rows_per_unique_id_date))

nmcp_unique_id_date_summary <- nmcp_unique_id_date_check %>%
  summarise(
    unique_id_date_records = n(),
    records_with_repeated_rows = sum(rows_per_unique_id_date > 1),
    max_rows_for_one_unique_id_date = max(rows_per_unique_id_date, na.rm = TRUE),
    records_with_more_than_one_anopheles_value =
      sum(unique_anopheles_values > 1)
  )

nmcp_unique_id_date_summary

nmcp_unique_id_date_check %>%
  head(30) %>%
  as.data.frame()

# ==========================================================
# STEP 11: Inspect NMCP groups with different Anopheles values
# ==========================================================

# Identify Unique_ID + date groups that have more than one Anopheles value
nmcp_problem_groups <- nmcp_unique_id_date_check %>%
  filter(unique_anopheles_values > 1) %>%
  arrange(desc(rows_per_unique_id_date))

# Pick the first few problem groups for detailed inspection
nmcp_problem_examples <- nmcp_data %>%
  mutate(
    county = standardise_county(County_household),
    date_original = dmy(Collection_Date),
    year = year(date_original),
    number_of_anopheles = as.numeric(na_if(Number_of_Anopheles, "na"))
  ) %>%
  semi_join(
    nmcp_problem_groups %>%
      select(Unique_ID, date_original) %>%
      head(10),
    by = c("Unique_ID", "date_original")
  ) %>%
  select(
    Unique_ID,
    date_original,
    county,
    County_household,
    SubCounty_household,
    Ward_household,
    Village_household,
    Household_ID,
    HH_Unique_ID,
    Composite_Key,
    Method_of_Collection_household,
    Number_of_Anopheles,
    number_of_anopheles,
    Presence_of_Mosquito,
    Total_Number_of_Mosquitoes_Collected,
    Number_of_Culex,
    Number_of_Aedes
  ) %>%
  arrange(Unique_ID, date_original, number_of_anopheles)

# Summary of how many problematic groups exist
nmcp_problem_groups_summary <- nmcp_problem_groups %>%
  summarise(
    problem_groups = n(),
    max_rows_in_problem_group = max(rows_per_unique_id_date, na.rm = TRUE),
    max_unique_anopheles_values = max(unique_anopheles_values, na.rm = TRUE)
  )

nmcp_problem_groups_summary

nmcp_problem_groups %>%
  head(20) %>%
  as.data.frame()

nmcp_problem_examples %>%
  head(100) %>%
  as.data.frame()


# ==========================================================
# STEP 12: Clean NMCP and EMFL at collection level
# ==========================================================

# Helper function:
# This returns the maximum value, but gives NA if all values are missing.
safe_max <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  } else {
    return(max(x, na.rm = TRUE))
  }
}

# ---------------------------
# Clean NMCP
# ---------------------------

nmcp_collection_clean <- nmcp_data %>%
  mutate(
    county = standardise_county(County_household),
    date_original = dmy(Collection_Date),
    year = year(date_original),
    month = month(date_original),
    date = floor_date(date_original, unit = "month"),
    number_of_anopheles = as.numeric(na_if(Number_of_Anopheles, "na"))
  ) %>%
  filter(
    county %in% study_counties,
    year >= start_year,
    year <= end_year,
    !is.na(Unique_ID),
    !is.na(date_original)
  ) %>%
  group_by(
    Unique_ID,
    date_original
  ) %>%
  summarise(
    county = first(county),
    date = first(date),
    year = first(year),
    month = first(month),
    method_collection = first(Method_of_Collection_household),
    total_anopheles = safe_max(number_of_anopheles),
    female_anopheles = safe_max(number_of_anopheles),
    total_mosquitoes = NA_real_,
    data_source = "NMCP",
    .groups = "drop"
  )

# ---------------------------
# Clean EMFL
# ---------------------------

emfl_collection_clean <- emfl_data %>%
  mutate(
    county = standardise_county(county_name),
    date_original = parse_date_time(
      date_of_collection,
      orders = c("d-B-Y", "d-b-Y", "d B Y", "d b Y")
    ) %>% as.Date(),
    year = year(date_original),
    month = month(date_original),
    date = floor_date(date_original, unit = "month"),
    collection_id = coalesce(cup_id_value, program_instance, tei_uid),
    no_of_mosquito_num = as.numeric(no_of_mosquito),
    no_of_anoph_males_num = as.numeric(no_of_anoph_males),
    no_of_anoph_females_num = as.numeric(no_of_anoph_females)
  ) %>%
  filter(
    county %in% study_counties,
    year >= start_year,
    year <= end_year,
    !is.na(collection_id),
    !is.na(date_original)
  ) %>%
  group_by(
    collection_id,
    date_original
  ) %>%
  summarise(
    county = first(county),
    date = first(date),
    year = first(year),
    month = first(month),
    method_collection = first(collection_method),
    total_mosquitoes = safe_max(no_of_mosquito_num),
    male_anopheles = safe_max(no_of_anoph_males_num),
    female_anopheles = safe_max(no_of_anoph_females_num),
    data_source = "EMFL",
    .groups = "drop"
  ) %>%
  mutate(
    total_anopheles = case_when(
      is.na(male_anopheles) & is.na(female_anopheles) ~ NA_real_,
      TRUE ~ coalesce(male_anopheles, 0) + coalesce(female_anopheles, 0)
    )
  ) %>%
  select(
    collection_id,
    date_original,
    county,
    date,
    year,
    month,
    method_collection,
    total_mosquitoes,
    total_anopheles,
    male_anopheles,
    female_anopheles,
    data_source
  )

# ==========================================================
# STEP 13: Check cleaned NMCP and EMFL collection-level data
# ==========================================================

nmcp_collection_check <- nmcp_collection_clean %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_date = min(date_original, na.rm = TRUE),
    last_date = max(date_original, na.rm = TRUE),
    missing_female_anopheles = sum(is.na(female_anopheles)),
    total_female_anopheles = sum(female_anopheles, na.rm = TRUE)
  )

emfl_collection_check <- emfl_collection_clean %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_date = min(date_original, na.rm = TRUE),
    last_date = max(date_original, na.rm = TRUE),
    missing_female_anopheles = sum(is.na(female_anopheles)),
    total_female_anopheles = sum(female_anopheles, na.rm = TRUE)
  )

nmcp_collection_by_year <- nmcp_collection_clean %>%
  count(year, sort = FALSE)

emfl_collection_by_year <- emfl_collection_clean %>%
  count(year, sort = FALSE)

nmcp_collection_check
nmcp_collection_by_year

emfl_collection_check
emfl_collection_by_year

# ==========================================================
# View EMFL records with missing female Anopheles
# ==========================================================

emfl_missing_female_records <- emfl_collection_clean %>%
  filter(is.na(female_anopheles)) %>%
  select(
    collection_id,
    date_original,
    county,
    date,
    year,
    month,
    method_collection,
    total_mosquitoes,
    total_anopheles,
    male_anopheles,
    female_anopheles,
    data_source
  ) %>%
  arrange(county, date_original)

emfl_missing_female_summary <- emfl_missing_female_records %>%
  count(county, year, month, sort = TRUE)

nrow(emfl_missing_female_records)

emfl_missing_female_summary

emfl_missing_female_records %>%
  as.data.frame()

# ==========================================================
# STEP 14: Inspect MoH species by sex
# ==========================================================

moh_species_sex_check <- moh_data %>%
  mutate(
    county = standardise_county(COUNTY),
    year = as.numeric(YEAROFCOLLECTION),
    month_number = match(str_to_title(MONTH), month.name)
  ) %>%
  filter(
    county %in% study_counties,
    year >= start_year,
    year <= end_year,
    !is.na(year),
    !is.na(month_number)
  ) %>%
  count(SPECIES, SEX, sort = TRUE)

moh_species_sex_check

# Cleaning decision for MoH species:
# MoH contains known Anopheles species, Unknown species, and missing species.
# For the main female Anopheles variable, only clearly identified Anopheles
# species are counted: An. gambiae and An. funestus.
# Records labelled as Unknown or with missing species are not included in
# female_anopheles because we cannot confidently confirm that they are
# Anopheles mosquitoes.
# These records remain in the cleaned MoH dataset as mosquito records, but
# they contribute 0 to total_anopheles, female_anopheles, and male_anopheles.

# ==========================================================
# STEP 15: Clean MoH specimen-level data
# ==========================================================

moh_clean <- moh_data %>%
  mutate(
    county = standardise_county(COUNTY),
    year = as.numeric(YEAROFCOLLECTION),
    month = match(str_to_title(MONTH), month.name),
    date = make_date(year = year, month = month, day = 1),
    species_group = standardise_species(SPECIES),
    
    is_known_anopheles = species_group %in% c("gambiae_sl", "funestus_sl"),
    is_female = SEX == "Female",
    is_male = SEX == "Male",
    
    total_mosquitoes = 1,
    total_anopheles = if_else(is_known_anopheles, 1, 0),
    female_anopheles = if_else(is_known_anopheles & is_female, 1, 0),
    male_anopheles = if_else(is_known_anopheles & is_male, 1, 0),
    
    method_collection = METHODCOLLECTION,
    data_source = "MoH"
  ) %>%
  filter(
    county %in% study_counties,
    year >= start_year,
    year <= end_year,
    !is.na(year),
    !is.na(month),
    !is.na(date)
  ) %>%
  select(
    SPECIMENID,
    county,
    date,
    year,
    month,
    method_collection,
    SPECIES,
    SEX,
    species_group,
    total_mosquitoes,
    total_anopheles,
    male_anopheles,
    female_anopheles,
    data_source
  )

# ==========================================================
# STEP 16: Check cleaned MoH data
# ==========================================================

moh_clean_check <- moh_clean %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_date = min(date, na.rm = TRUE),
    last_date = max(date, na.rm = TRUE),
    total_mosquitoes = sum(total_mosquitoes, na.rm = TRUE),
    total_anopheles = sum(total_anopheles, na.rm = TRUE),
    total_female_anopheles = sum(female_anopheles, na.rm = TRUE),
    total_male_anopheles = sum(male_anopheles, na.rm = TRUE)
  )

moh_clean_by_year <- moh_clean %>%
  group_by(year) %>%
  summarise(
    rows = n(),
    total_female_anopheles = sum(female_anopheles, na.rm = TRUE),
    .groups = "drop"
  )

moh_clean_check
moh_clean_by_year

# ==========================================================
# STEP 17: Aggregate vector datasets to county-month level
# ==========================================================

# ---------------------------
# MoH county-month aggregation
# ---------------------------
# MoH is specimen-level, so we sum the specimen indicators within each county-month.

moh_county_month <- moh_clean %>%
  group_by(county, date, year, month) %>%
  summarise(
    moh_records = n(),
    moh_total_mosquitoes = sum(total_mosquitoes, na.rm = TRUE),
    moh_total_anopheles = sum(total_anopheles, na.rm = TRUE),
    moh_male_anopheles = sum(male_anopheles, na.rm = TRUE),
    moh_female_anopheles = sum(female_anopheles, na.rm = TRUE),
    .groups = "drop"
  )

# ---------------------------
# NMCP county-month aggregation
# ---------------------------
# NMCP has already been collapsed to collection level.
# Here we sum collection-level Anopheles counts within each county-month.

nmcp_county_month <- nmcp_collection_clean %>%
  group_by(county, date, year, month) %>%
  summarise(
    nmcp_collections = n(),
    nmcp_total_anopheles = sum(total_anopheles, na.rm = TRUE),
    nmcp_female_anopheles = sum(female_anopheles, na.rm = TRUE),
    .groups = "drop"
  )

# ---------------------------
# EMFL county-month aggregation
# ---------------------------
# EMFL has already been collapsed to collection level.
# Missing female Anopheles values are not changed to zero.
# We count how many collections had known and missing female Anopheles values.

emfl_county_month <- emfl_collection_clean %>%
  group_by(county, date, year, month) %>%
  summarise(
    emfl_collections = n(),
    emfl_collections_with_known_female = sum(!is.na(female_anopheles)),
    emfl_collections_missing_female = sum(is.na(female_anopheles)),
    emfl_total_mosquitoes = sum(total_mosquitoes, na.rm = TRUE),
    emfl_total_anopheles = sum(total_anopheles, na.rm = TRUE),
    emfl_male_anopheles = sum(male_anopheles, na.rm = TRUE),
    emfl_female_anopheles = sum(female_anopheles, na.rm = TRUE),
    .groups = "drop"
  )

# ==========================================================
# STEP 18: Check county-month vector datasets
# ==========================================================

moh_county_month_check <- moh_county_month %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_date = min(date, na.rm = TRUE),
    last_date = max(date, na.rm = TRUE),
    total_records = sum(moh_records, na.rm = TRUE),
    total_mosquitoes = sum(moh_total_mosquitoes, na.rm = TRUE),
    total_anopheles = sum(moh_total_anopheles, na.rm = TRUE),
    total_female_anopheles = sum(moh_female_anopheles, na.rm = TRUE),
    total_male_anopheles = sum(moh_male_anopheles, na.rm = TRUE)
  )

nmcp_county_month_check <- nmcp_county_month %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_date = min(date, na.rm = TRUE),
    last_date = max(date, na.rm = TRUE),
    total_collections = sum(nmcp_collections, na.rm = TRUE),
    total_anopheles = sum(nmcp_total_anopheles, na.rm = TRUE),
    total_female_anopheles = sum(nmcp_female_anopheles, na.rm = TRUE)
  )

emfl_county_month_check <- emfl_county_month %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_date = min(date, na.rm = TRUE),
    last_date = max(date, na.rm = TRUE),
    total_collections = sum(emfl_collections, na.rm = TRUE),
    total_known_female_collections =
      sum(emfl_collections_with_known_female, na.rm = TRUE),
    total_missing_female_collections =
      sum(emfl_collections_missing_female, na.rm = TRUE),
    total_mosquitoes = sum(emfl_total_mosquitoes, na.rm = TRUE),
    total_anopheles = sum(emfl_total_anopheles, na.rm = TRUE),
    total_female_anopheles = sum(emfl_female_anopheles, na.rm = TRUE),
    total_male_anopheles = sum(emfl_male_anopheles, na.rm = TRUE)
  )

moh_county_month_check
nmcp_county_month_check
emfl_county_month_check

# ==========================================================
# STEP 19: Combine vector county-month datasets
# ==========================================================

vector_county_month <- moh_county_month %>%
  full_join(
    nmcp_county_month,
    by = c("county", "date", "year", "month")
  ) %>%
  full_join(
    emfl_county_month,
    by = c("county", "date", "year", "month")
  ) %>%
  mutate(
    has_moh_data = !is.na(moh_records),
    has_nmcp_data = !is.na(nmcp_collections),
    has_emfl_data = !is.na(emfl_collections),
    
    total_vector_records_or_collections =
      coalesce(moh_records, 0) +
      coalesce(nmcp_collections, 0) +
      coalesce(emfl_collections, 0),
    
    total_female_anopheles =
      coalesce(moh_female_anopheles, 0) +
      coalesce(nmcp_female_anopheles, 0) +
      coalesce(emfl_female_anopheles, 0),
    
    total_anopheles =
      coalesce(moh_total_anopheles, 0) +
      coalesce(nmcp_total_anopheles, 0) +
      coalesce(emfl_total_anopheles, 0),
    
    total_male_anopheles =
      coalesce(moh_male_anopheles, 0) +
      coalesce(emfl_male_anopheles, 0),
    
    total_mosquitoes =
      coalesce(moh_total_mosquitoes, 0) +
      coalesce(emfl_total_mosquitoes, 0)
  ) %>%
  arrange(county, date)

# ==========================================================
# STEP 20: Check combined vector county-month dataset
# ==========================================================

vector_county_month_check <- vector_county_month %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_date = min(date, na.rm = TRUE),
    last_date = max(date, na.rm = TRUE),
    total_records_or_collections =
      sum(total_vector_records_or_collections, na.rm = TRUE),
    total_female_anopheles =
      sum(total_female_anopheles, na.rm = TRUE),
    total_anopheles =
      sum(total_anopheles, na.rm = TRUE),
    total_male_anopheles =
      sum(total_male_anopheles, na.rm = TRUE),
    total_mosquitoes =
      sum(total_mosquitoes, na.rm = TRUE)
  )

vector_source_coverage <- vector_county_month %>%
  summarise(
    county_months_with_moh = sum(has_moh_data, na.rm = TRUE),
    county_months_with_nmcp = sum(has_nmcp_data, na.rm = TRUE),
    county_months_with_emfl = sum(has_emfl_data, na.rm = TRUE),
    county_months_with_any_vector_data = n()
  )

as.data.frame(vector_county_month_check)
as.data.frame(vector_source_coverage)

# ==========================================================
# STEP 21: Create final clean vector summary dataset
# ==========================================================

# This is the final clean vector dataset for analysis.
# It treats MoH, NMCP, and EMFL as parts of one vector surveillance dataset.
# Source-specific columns are removed here to make the dataset simple.

vector_county_month_clean_summary <- vector_county_month %>%
  transmute(
    county,
    date,
    year,
    month,
    
    vector_records_or_collections =
      total_vector_records_or_collections,
    
    total_mosquitoes,
    total_anopheles,
    female_anopheles = total_female_anopheles,
    male_anopheles = total_male_anopheles
  ) %>%
  arrange(county, date)

# ==========================================================
# STEP 22: Check final clean vector summary dataset
# ==========================================================

vector_summary_check <- vector_county_month_clean_summary %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_date = min(date, na.rm = TRUE),
    last_date = max(date, na.rm = TRUE),
    total_records_or_collections =
      sum(vector_records_or_collections, na.rm = TRUE),
    total_mosquitoes =
      sum(total_mosquitoes, na.rm = TRUE),
    total_anopheles =
      sum(total_anopheles, na.rm = TRUE),
    total_female_anopheles =
      sum(female_anopheles, na.rm = TRUE),
    total_male_anopheles =
      sum(male_anopheles, na.rm = TRUE)
  )

vector_summary_missing_check <- vector_county_month_clean_summary %>%
  summarise(
    missing_county = sum(is.na(county)),
    missing_date = sum(is.na(date)),
    missing_year = sum(is.na(year)),
    missing_month = sum(is.na(month)),
    missing_vector_records_or_collections =
      sum(is.na(vector_records_or_collections)),
    missing_total_mosquitoes =
      sum(is.na(total_mosquitoes)),
    missing_total_anopheles =
      sum(is.na(total_anopheles)),
    missing_female_anopheles =
      sum(is.na(female_anopheles)),
    missing_male_anopheles =
      sum(is.na(male_anopheles))
  )

vector_summary_check
vector_summary_missing_check

write_csv(
  vector_county_month_clean_summary,
  file.path(clean_vector_dir, "vector_county_month_clean_summary_2016_2025.csv")
)

# ==========================================================
# STEP 25: Create final modelling-ready vector dataset
# ==========================================================

vector_county_month_model_ready <- vector_county_month_clean_summary %>%
  select(
    county,
    date,
    year,
    month,
    vector_records_or_collections,
    female_anopheles,
    total_anopheles
  ) %>%
  arrange(county, date)

vector_model_ready_check <- vector_county_month_model_ready %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_date = min(date, na.rm = TRUE),
    last_date = max(date, na.rm = TRUE),
    total_records_or_collections =
      sum(vector_records_or_collections, na.rm = TRUE),
    total_female_anopheles =
      sum(female_anopheles, na.rm = TRUE),
    total_anopheles =
      sum(total_anopheles, na.rm = TRUE),
    missing_female_anopheles =
      sum(is.na(female_anopheles)),
    missing_total_anopheles =
      sum(is.na(total_anopheles))
  )

vector_model_ready_check

write_csv(
  vector_county_month_model_ready,
  file.path(clean_vector_dir, "vector_county_month_model_ready_2016_2025.csv")
)

file.exists(
  file.path(clean_vector_dir, "vector_county_month_model_ready_2016_2025.csv")
)


