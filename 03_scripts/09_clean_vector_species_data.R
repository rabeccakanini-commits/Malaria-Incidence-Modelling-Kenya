# ==========================================================
# 09_clean_vector_species_data.R
#
# Purpose:
# Create a cleaned Anopheles species dataset for
# Objective 1 descriptive mapping.
#
# Species sources:
#   1. EMFL
#   2. MOH
#
# NMCP is excluded from the species dataset because its
# species fields do not contain usable species identification.
# ==========================================================


# ==========================================================
# 0. LOAD PACKAGES
# ==========================================================

library(readr)
library(dplyr)
library(stringr)
library(lubridate)
library(tidyr)


# ==========================================================
# 1. DEFINE STUDY COUNTIES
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


# ==========================================================
# 2. READ SOURCE DATASETS
# ==========================================================

emfl_raw <- read_csv(
  "~/Malaria_Project/01_raw_data/vector_surveillance/EMFL-All data (10).csv",
  show_col_types = FALSE
)

moh_raw <- read_csv(
  "~/Malaria_Project/02_clean_data/vector/moh_clean_specimen_level_2016_2025.csv",
  show_col_types = FALSE
)


# ==========================================================
# 3. COUNTY NAME CLEANING FUNCTION
# ==========================================================

clean_county_name <- function(x) {
  
  x <- x %>%
    as.character() %>%
    str_squish() %>%
    str_to_lower() %>%
    str_replace_all("_", " ") %>%
    str_replace_all("-", " ") %>%
    str_replace_all("\\bcounty\\b", "") %>%
    str_squish()
  
  case_when(
    
    x == "baringo" ~ "Baringo",
    
    x %in% c(
      "west pokot",
      "westpokot"
    ) ~ "West Pokot",
    
    x == "turkana" ~ "Turkana",
    
    x == "marsabit" ~ "Marsabit",
    
    x == "kwale" ~ "Kwale",
    
    x == "kirinyaga" ~ "Kirinyaga",
    
    x == "kilifi" ~ "Kilifi",
    
    x %in% c(
      "elgeyo marakwet",
      "elgeyomarakwet"
    ) ~ "Elgeyo-Marakwet",
    
    x == "migori" ~ "Migori",
    
    x == "kisumu" ~ "Kisumu",
    
    x == "kisii" ~ "Kisii",
    
    x == "isiolo" ~ "Isiolo",
    
    TRUE ~ str_to_title(x)
  )
}


# ==========================================================
# 4. PREPARE EMFL SPECIES RECORDS
# ==========================================================

emfl_species <- emfl_raw %>%
  transmute(
    
    county_original = county_name,
    
    county = clean_county_name(
      county_name
    ),
    
    date = suppressWarnings(
      parse_date_time(
        date_of_collection,
        orders = c(
          "ymd",
          "dmy",
          "mdy",
          "ymd HMS",
          "dmy HMS",
          "mdy HMS"
        )
      )
    ),
    
    genus_original = genus,
    
    molecular_original =
      mlr_vector_species_complex,
    
    species_group = case_when(
      
      str_to_upper(
        str_squish(genus)
      ) == "GAMBIAE_SL" ~
        "An. gambiae s.l.",
      
      str_to_upper(
        str_squish(genus)
      ) == "FUNESTUS_SL" ~
        "An. funestus s.l.",
      
      str_to_lower(
        str_squish(genus)
      ) == "an_pharoensis" ~
        "An. pharoensis",
      
      str_to_lower(
        str_squish(genus)
      ) == "an_rufipes" ~
        "An. rufipes",
      
      str_to_lower(
        str_squish(genus)
      ) == "an_maculipalpis" ~
        "An. maculipalpis",
      
      TRUE ~ NA_character_
    ),
    
    molecular_species = case_when(
      
      str_to_upper(
        str_squish(
          mlr_vector_species_complex
        )
      ) == "ARABIENSIS" ~
        "An. arabiensis",
      
      str_to_upper(
        str_squish(
          mlr_vector_species_complex
        )
      ) == "GAMBIAE_SS" ~
        "An. gambiae s.s.",
      
      str_to_upper(
        str_squish(
          mlr_vector_species_complex
        )
      ) == "FUNESTUS_SS" ~
        "An. funestus s.s.",
      
      TRUE ~ NA_character_
    ),
    
    data_source = "EMFL"
  ) %>%
  mutate(
    date = as.Date(date),
    year = year(date)
  )


# ==========================================================
# 5. CHECK EMFL BEFORE FILTERING
# ==========================================================

cat(
  "\n================ EMFL CHECK =================\n"
)

emfl_species %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_date = min(date, na.rm = TRUE),
    last_date = max(date, na.rm = TRUE),
    missing_dates = sum(is.na(date)),
    usable_species_group =
      sum(!is.na(species_group)),
    usable_molecular_species =
      sum(!is.na(molecular_species))
  ) %>%
  print(width = Inf)

emfl_species %>%
  count(
    county_original,
    county,
    sort = TRUE
  ) %>%
  print(n = Inf)


# ==========================================================
# 6. PREPARE MOH SPECIES RECORDS
# ==========================================================

moh_species <- moh_raw %>%
  transmute(
    
    county_original = county,
    
    county = clean_county_name(
      county
    ),
    
    date = as.Date(date),
    
    genus_original = SPECIES,
    
    molecular_original =
      NA_character_,
    
    species_group = case_when(
      
      str_to_lower(
        str_squish(species_group)
      ) == "gambiae_sl" ~
        "An. gambiae s.l.",
      
      str_to_lower(
        str_squish(species_group)
      ) == "funestus_sl" ~
        "An. funestus s.l.",
      
      str_to_lower(
        str_squish(SPECIES)
      ) == "unknown" ~
        "Unknown Anopheles species",
      
      TRUE ~ NA_character_
    ),
    
    molecular_species =
      NA_character_,
    
    data_source = "MOH"
  ) %>%
  mutate(
    year = year(date)
  )


# ==========================================================
# 7. CHECK MOH BEFORE COMBINING
# ==========================================================

cat(
  "\n================ MOH CHECK ==================\n"
)

moh_species %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_date = min(date, na.rm = TRUE),
    last_date = max(date, na.rm = TRUE),
    usable_species =
      sum(!is.na(species_group))
  ) %>%
  print(width = Inf)

moh_species %>%
  count(
    species_group,
    sort = TRUE
  ) %>%
  print(n = Inf)


# ==========================================================
# 8. COMBINE EMFL AND MOH
# ==========================================================

combined_species_all <- bind_rows(
  emfl_species,
  moh_species
)


# ==========================================================
# 9. CHECK COVERAGE BEFORE FILTERING
# ==========================================================

cat(
  "\n============= SOURCE COVERAGE BEFORE FILTERING =============\n"
)

combined_species_all %>%
  group_by(
    data_source
  ) %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_year = min(year, na.rm = TRUE),
    last_year = max(year, na.rm = TRUE),
    usable_species =
      sum(
        !is.na(species_group) |
          !is.na(molecular_species)
      ),
    .groups = "drop"
  ) %>%
  print(width = Inf)


# ==========================================================
# 10. CHECK COUNTY NAMES
# ==========================================================

combined_species_all %>%
  count(
    data_source,
    county,
    sort = TRUE
  ) %>%
  print(n = Inf)

cat(
  "\nCounties outside study list:\n"
)

print(
  setdiff(
    unique(
      combined_species_all$county
    ),
    study_counties
  )
)


# ==========================================================
# 11. RESTRICT TO STUDY COUNTIES AND PERIOD
# ==========================================================

combined_species <- combined_species_all %>%
  filter(
    county %in% study_counties,
    !is.na(year),
    year >= 2016,
    year <= 2025
  )





# ==========================================================
# 12. KEEP USABLE SPECIES RECORDS
# ==========================================================

combined_species <- combined_species %>%
  filter(
    !is.na(species_group) |
      !is.na(molecular_species)
  )


# ==========================================================
# 13. CHECK SOURCES AFTER FILTERING
# ==========================================================

cat(
  "\n============= SOURCE COVERAGE AFTER FILTERING =============\n"
)

combined_species %>%
  group_by(
    data_source
  ) %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_year = min(year),
    last_year = max(year),
    species_groups =
      n_distinct(
        species_group,
        na.rm = TRUE
      ),
    molecular_species =
      n_distinct(
        molecular_species,
        na.rm = TRUE
      ),
    .groups = "drop"
  ) %>%
  print(width = Inf)


# ==========================================================
# 14. STOP IF EMFL WAS LOST
# ==========================================================

if (
  !"EMFL" %in%
  combined_species$data_source
) {
  
  stop(
    paste(
      "EMFL records disappeared after filtering.",
      "Check county names above."
    )
  )
}


# ==========================================================
# 15. CREATE FINAL SPECIES LABEL
# ==========================================================
# Molecular identification takes priority where available.
# Otherwise broader species-group identification is used.

combined_species <- combined_species %>%
  mutate(
    species_recorded = coalesce(
      molecular_species,
      species_group
    )
  )


# ==========================================================
# 16. CHECK SPECIES GROUPS
# ==========================================================

cat(
  "\n================ SPECIES GROUPS =================\n"
)

combined_species %>%
  count(
    data_source,
    species_group,
    sort = TRUE
  ) %>%
  print(n = Inf)


# ==========================================================
# 17. CHECK MOLECULAR SPECIES
# ==========================================================

cat(
  "\n================ MOLECULAR SPECIES =================\n"
)

combined_species %>%
  filter(
    !is.na(molecular_species)
  ) %>%
  count(
    data_source,
    molecular_species,
    sort = TRUE
  ) %>%
  print(n = Inf)


# ==========================================================
# 18. CHECK FINAL SPECIES LABELS
# ==========================================================

cat(
  "\n================ FINAL SPECIES LABELS =================\n"
)

combined_species %>%
  count(
    data_source,
    species_recorded,
    sort = TRUE
  ) %>%
  print(n = Inf)


# ==========================================================
# 19. CHECK SOURCE-YEAR COVERAGE
# ==========================================================

cat(
  "\n================ SOURCE-YEAR COVERAGE =================\n"
)

combined_species %>%
  count(
    data_source,
    year
  ) %>%
  arrange(
    data_source,
    year
  ) %>%
  print(n = Inf)


# ==========================================================
# 20. CREATE COUNTY-YEAR-SPECIES PRESENCE DATASET
# ==========================================================
# One row indicates that a species/group was recorded
# in a county during a particular year from a particular
# surveillance source.

vector_species_presence <- combined_species %>%
  select(
    county,
    year,
    species_group,
    molecular_species,
    species_recorded,
    data_source
  ) %>%
  distinct() %>%
  arrange(
    county,
    year,
    data_source,
    species_recorded
  )


# ==========================================================
# 21. PREVIEW FINAL DATASET
# ==========================================================

vector_species_presence %>%
  print(
    n = 100
  )


# ==========================================================
# 22. FINAL SOURCE SUMMARY
# ==========================================================

cat(
  "\n================ FINAL SOURCE SUMMARY =================\n"
)

vector_species_presence %>%
  group_by(
    data_source
  ) %>%
  summarise(
    rows = n(),
    counties = n_distinct(county),
    first_year = min(year),
    last_year = max(year),
    species_recorded =
      n_distinct(species_recorded),
    .groups = "drop"
  ) %>%
  print(width = Inf)


# ==========================================================
# 23. COUNTY-SPECIES SUMMARY
# ==========================================================

cat(
  "\n================ COUNTY-SPECIES SUMMARY =================\n"
)

vector_species_presence %>%
  count(
    county,
    species_recorded,
    sort = TRUE
  ) %>%
  print(n = Inf)


# ==========================================================
# 24. SAVE CLEANED SPECIES DATASET
# ==========================================================

output_file <-
  "~/Malaria_Project/02_clean_data/vector/vector_species_presence_2016_2025.csv"

write_csv(
  vector_species_presence,
  output_file
)

cat(
  "\nSaved species dataset to:\n",
  output_file,
  "\n"
)


# ==========================================================
# 25. FINAL VALIDATION
# ==========================================================

final_validation <- vector_species_presence %>%
  summarise(
    rows = n(),
    sources = n_distinct(data_source),
    counties = n_distinct(county),
    years = n_distinct(year),
    first_year = min(year),
    last_year = max(year),
    species_recorded =
      n_distinct(species_recorded),
    missing_county =
      sum(is.na(county)),
    missing_year =
      sum(is.na(year)),
    missing_species =
      sum(is.na(species_recorded))
  )

print(
  final_validation,
  width = Inf
)


# ==========================================================
# 26. CONFIRM SOURCES RETAINED
# ==========================================================

vector_species_presence %>%
  count(
    data_source
  ) %>%
  print(n = Inf)