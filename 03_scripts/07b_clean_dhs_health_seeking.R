# ============================================================
# 07b_clean_dhs_health_seeking_corrected.R
#
# Kenya DHS 2022
# Health-seeking behaviour preparation
#
# Primary definition:
# Formal facility/provider care seeking among children
# under 5 with fever in the previous 2 weeks.
#
# Excludes:
# pharmacy, shop, market, itinerant drug seller,
# traditional practitioner, unspecified other sources.
# ============================================================


# ------------------------------------------------------------
# 1. LOAD PACKAGES
# ------------------------------------------------------------

library(haven)
library(dplyr)
library(labelled)
library(survey)


# ------------------------------------------------------------
# 2. SET PROJECT DIRECTORY
# ------------------------------------------------------------

setwd("~/Malaria_Project")


# ------------------------------------------------------------
# 3. READ KENYA DHS 2022 CHILDREN'S RECODE
# ------------------------------------------------------------

dhs_kr <- read_dta(
  "01_raw_data/dhs/KEKR8CDT/KEKR8CFL.DTA"
)


# ------------------------------------------------------------
# 4. BASIC CHECK
# ------------------------------------------------------------

cat(
  "\n============================================\n",
  "DHS DATA DIMENSIONS\n",
  "============================================\n"
)

print(dim(dhs_kr))


# ------------------------------------------------------------
# 5. CHECK COUNTY VARIABLE
# ------------------------------------------------------------

cat(
  "\n============================================\n",
  "COUNTIES AVAILABLE IN V024\n",
  "============================================\n"
)

print(
  table(
    as_factor(dhs_kr$v024),
    useNA = "ifany"
  )
)


# ------------------------------------------------------------
# 6. DEFINE THE 12 STUDY COUNTIES
# ------------------------------------------------------------

study_counties <- c(
  "baringo",
  "elgeyo-marakwet",
  "isiolo",
  "kilifi",
  "kirinyaga",
  "kisii",
  "kisumu",
  "kwale",
  "marsabit",
  "migori",
  "turkana",
  "west pokot"
)


# ------------------------------------------------------------
# 7. CHECK LABELS FOR ALL H32 CARE-SEEKING VARIABLES
# ------------------------------------------------------------

h32_vars <- grep(
  "^h32",
  names(dhs_kr),
  value = TRUE
)

h32_labels <- data.frame(
  variable = h32_vars,
  label = sapply(
    dhs_kr[h32_vars],
    function(x) attr(x, "label")
  )
)

cat(
  "\n============================================\n",
  "H32 CARE-SEEKING VARIABLE LABELS\n",
  "============================================\n"
)

print(h32_labels)


# ------------------------------------------------------------
# 8. DEFINE FORMAL FACILITY / PROVIDER SOURCES
# ------------------------------------------------------------

# Included:
#
# PUBLIC SECTOR
# h32a = government hospital
# h32b = government health center
# h32c = government dispensary
# h32d = public mobile clinic
# h32e = community health worker / fieldworker
# h32f = other public sector
#
# PRIVATE MEDICAL SECTOR
# h32j = private hospital
# h32l = private doctor
# h32m = private clinic
# h32n = private mobile clinic
# h32o = community health worker / fieldworker
# h32p = other private medical sector
#
# NGO / FAITH-BASED MEDICAL SECTOR
# h32na = NGO hospital
# h32nb = NGO clinic
# h32nc = other NGO medical sector
# h32nd = faith-based / mission sources
#
# Excluded:
# h32k = private pharmacy
# h32s = shop
# h32t = traditional practitioner
# h32u = market
# h32v = itinerant drug seller
# h32x = unspecified other source

qualifying_h32 <- c(
  
  # Public sector
  "h32a",
  "h32b",
  "h32c",
  "h32d",
  "h32e",
  "h32f",
  
  # Private medical sector
  "h32j",
  "h32l",
  "h32m",
  "h32n",
  "h32o",
  "h32p",
  
  # NGO / faith-based medical sector
  "h32na",
  "h32nb",
  "h32nc",
  "h32nd"
)


# Keep only variables actually present in the KDHS dataset

qualifying_h32 <- qualifying_h32[
  qualifying_h32 %in% names(dhs_kr)
]


cat(
  "\n============================================\n",
  "FORMAL CARE-SEEKING VARIABLES USED\n",
  "============================================\n"
)

print(qualifying_h32)


# ------------------------------------------------------------
# 9. PREPARE DHS DATA
# ------------------------------------------------------------

dhs_health <- dhs_kr %>%
  mutate(
    
    county =
      as.character(
        as_factor(v024)
      ),
    
    fever =
      as.character(
        as_factor(h22)
      ),
    
    # DHS sampling weight
    weight =
      v005 / 1000000
  )


# ------------------------------------------------------------
# 10. KEEP CHILDREN WITH FEVER IN PREVIOUS TWO WEEKS
# ------------------------------------------------------------

dhs_fever <- dhs_health %>%
  filter(
    fever == "yes"
  )


cat(
  "\n============================================\n",
  "TOTAL CHILDREN WITH FEVER\n",
  "============================================\n"
)

print(nrow(dhs_fever))


# ------------------------------------------------------------
# 11. CREATE FORMAL HEALTH-SEEKING INDICATOR
# ------------------------------------------------------------

# 1 = advice/treatment sought from at least one
#     formal facility/provider source
#
# 0 = no formal facility/provider source reported

dhs_fever <- dhs_fever %>%
  rowwise() %>%
  mutate(
    
    health_seeking =
      as.integer(
        
        any(
          c_across(
            all_of(qualifying_h32)
          ) == 1,
          na.rm = TRUE
        )
        
      )
  ) %>%
  ungroup()


# ------------------------------------------------------------
# 12. CHECK OVERALL HEALTH-SEEKING INDICATOR
# ------------------------------------------------------------

cat(
  "\n============================================\n",
  "FORMAL HEALTH-SEEKING INDICATOR\n",
  "============================================\n"
)

print(
  table(
    dhs_fever$health_seeking,
    useNA = "ifany"
  )
)

cat(
  "\nOverall unweighted proportions:\n"
)

print(
  prop.table(
    table(
      dhs_fever$health_seeking
    )
  )
)


# ------------------------------------------------------------
# 13. KEEP ONLY THE 12 STUDY COUNTIES
# ------------------------------------------------------------

dhs_fever_study <- dhs_fever %>%
  filter(
    county %in% study_counties
  )


# ------------------------------------------------------------
# 14. CHECK NUMBER OF FEVER CASES PER COUNTY
# ------------------------------------------------------------

cat(
  "\n============================================\n",
  "FEVER SAMPLE SIZE IN 12 STUDY COUNTIES\n",
  "============================================\n"
)

print(
  table(
    dhs_fever_study$county
  )
)


# ------------------------------------------------------------
# 15. CREATE DHS SURVEY DESIGN
# ------------------------------------------------------------

dhs_design <- svydesign(
  
  ids = ~v021,
  
  strata = ~v022,
  
  weights = ~weight,
  
  data = dhs_fever_study,
  
  nest = TRUE
)


# ------------------------------------------------------------
# 16. CALCULATE COUNTY-LEVEL SURVEY-WEIGHTED ESTIMATES
# ------------------------------------------------------------

county_health_seeking_svy <- svyby(
  
  ~health_seeking,
  
  ~county,
  
  design = dhs_design,
  
  FUN = svymean,
  
  vartype = c(
    "se",
    "ci"
  ),
  
  na.rm = TRUE
)


# ------------------------------------------------------------
# 17. FORMAT COUNTY RESULTS
# ------------------------------------------------------------

county_health_seeking_final <-
  county_health_seeking_svy %>%
  as.data.frame() %>%
  mutate(
    
    health_seeking_percent =
      health_seeking * 100,
    
    se_percent =
      se * 100,
    
    ci_lower_percent =
      ci_l * 100,
    
    ci_upper_percent =
      ci_u * 100
    
  ) %>%
  select(
    
    county,
    
    health_seeking_percent,
    
    se_percent,
    
    ci_lower_percent,
    
    ci_upper_percent
    
  ) %>%
  arrange(
    county
  )


# ------------------------------------------------------------
# 18. ADD UNWEIGHTED FEVER SAMPLE SIZE
# ------------------------------------------------------------

county_fever_n <- dhs_fever_study %>%
  count(
    county,
    name = "n_fever"
  )


county_health_seeking_final <-
  county_health_seeking_final %>%
  left_join(
    county_fever_n,
    by = "county"
  ) %>%
  relocate(
    n_fever,
    .after = county
  )


# ------------------------------------------------------------
# 19. FLAG SMALL SAMPLE SIZES
# ------------------------------------------------------------

county_health_seeking_final <-
  county_health_seeking_final %>%
  mutate(
    
    reliability_flag = case_when(
      
      n_fever < 25 ~
        "Very small denominator (<25): high uncertainty",
      
      n_fever >= 25 & n_fever < 50 ~
        "Small denominator (25-49): interpret cautiously",
      
      TRUE ~
        "50+ fever observations"
    )
  )


# ------------------------------------------------------------
# 20. CREATE MODEL VARIABLE
# ------------------------------------------------------------

# Convert percentage to proportion:
#
# 75% = 0.75

county_health_seeking_final <-
  county_health_seeking_final %>%
  mutate(
    
    health_seeking_2022 =
      health_seeking_percent / 100
  )


# ------------------------------------------------------------
# 21. STANDARDISE COUNTY NAMES
# ------------------------------------------------------------

county_health_seeking_final <-
  county_health_seeking_final %>%
  mutate(
    
    county = case_when(
      
      county == "baringo" ~
        "Baringo",
      
      county == "elgeyo-marakwet" ~
        "Elgeyo-Marakwet",
      
      county == "isiolo" ~
        "Isiolo",
      
      county == "kilifi" ~
        "Kilifi",
      
      county == "kirinyaga" ~
        "Kirinyaga",
      
      county == "kisii" ~
        "Kisii",
      
      county == "kisumu" ~
        "Kisumu",
      
      county == "kwale" ~
        "Kwale",
      
      county == "marsabit" ~
        "Marsabit",
      
      county == "migori" ~
        "Migori",
      
      county == "turkana" ~
        "Turkana",
      
      county == "west pokot" ~
        "West Pokot",
      
      TRUE ~ county
    )
  )


# ------------------------------------------------------------
# 22. FINAL DISPLAY
# ------------------------------------------------------------

cat(
  "\n============================================\n",
  "FINAL CORRECTED COUNTY HEALTH-SEEKING ESTIMATES\n",
  "============================================\n"
)

print(
  county_health_seeking_final,
  row.names = FALSE
)


# ------------------------------------------------------------
# 23. CHECK LOW-SAMPLE COUNTIES
# ------------------------------------------------------------

cat(
  "\n============================================\n",
  "COUNTIES REQUIRING CAUTION\n",
  "============================================\n"
)

print(
  county_health_seeking_final %>%
    filter(
      n_fever < 50
    ) %>%
    select(
      county,
      n_fever,
      health_seeking_percent,
      ci_lower_percent,
      ci_upper_percent,
      reliability_flag
    )
)


# ------------------------------------------------------------
# 24. CREATE OUTPUT DIRECTORY
# ------------------------------------------------------------

output_directory <-
  "02_clean_data/dhs"

if (
  !dir.exists(
    output_directory
  )
) {
  
  dir.create(
    output_directory,
    recursive = TRUE
  )
}


# ------------------------------------------------------------
# 25. SAVE CORRECTED COUNTY-LEVEL DHS FILE
# ------------------------------------------------------------

# Save as a NEW file first.
# Do not overwrite the previous health-seeking file yet.

write.csv(
  
  county_health_seeking_final,
  
  file.path(
    output_directory,
    "county_health_seeking_2022_formal_care.csv"
  ),
  
  row.names = FALSE
)


# ------------------------------------------------------------
# 26. CONFIRM OUTPUT
# ------------------------------------------------------------

cat(
  "\n============================================\n",
  "CORRECTED DHS HEALTH-SEEKING DATA SAVED\n",
  "============================================\n"
)

cat(
  "File:",
  file.path(
    output_directory,
    "county_health_seeking_2022_formal_care.csv"
  ),
  "\n"
)



# ------------------------------------------------------------
# CHECK POSSIBLE TIMING-OF-CARE VARIABLE
# ------------------------------------------------------------

timing_vars <- grep(
  "^h33",
  names(dhs_kr),
  value = TRUE
)

timing_labels <- data.frame(
  variable = timing_vars,
  label = sapply(
    dhs_kr[timing_vars],
    function(x) attr(x, "label")
  )
)

print(timing_labels)

# Show value labels / distribution for H33 variables
for (v in timing_vars) {
  
  cat(
    "\n============================================\n",
    v,
    "\n============================================\n"
  )
  
  print(
    table(
      as_factor(dhs_kr[[v]]),
      useNA = "ifany"
    )
  )
}