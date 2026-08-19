# ============================================================
# 07d_extract_map_pfpr_rasters.R
#
# Malaria Atlas Project (MAP)
# Pixel-level Pf parasite prevalence (PfPR)
# Study period: 2016–2025
#
# Available raster years: 2016–2024
# 2025 will be handled separately after validation
# ============================================================


# ------------------------------------------------------------
# 1. LOAD PACKAGE
# ------------------------------------------------------------

library(terra)


# ------------------------------------------------------------
# 2. SET PROJECT DIRECTORY
# ------------------------------------------------------------

setwd("~/Malaria_Project")


# ------------------------------------------------------------
# 3. DEFINE RASTER FOLDER
# ------------------------------------------------------------

pfpr_raster_dir <-
  "01_raw_data/malaria_prevalence/MAP_GBD2024_PfPR_rasters"


# ------------------------------------------------------------
# 4. READ ONE RASTER FIRST: 2016
#
# We inspect one year before processing all years.
# ------------------------------------------------------------

pfpr_2016 <- rast(
  file.path(
    pfpr_raster_dir,
    "2025_GBD2024_Global_PfPR_2016.tif"
  )
)


# ------------------------------------------------------------
# 5. BASIC RASTER INSPECTION
# ------------------------------------------------------------

print(
  pfpr_2016
)


cat(
  "\n============================================\n",
  "PFPR 2016 CRS\n",
  "============================================\n"
)

print(
  crs(
    pfpr_2016
  )
)


cat(
  "\n============================================\n",
  "PFPR 2016 EXTENT\n",
  "============================================\n"
)

print(
  ext(
    pfpr_2016
  )
)


cat(
  "\n============================================\n",
  "PFPR 2016 RESOLUTION\n",
  "============================================\n"
)

print(
  res(
    pfpr_2016
  )
)


cat(
  "\n============================================\n",
  "PFPR 2016 VALUE SUMMARY\n",
  "============================================\n"
)

pfpr_2016_summary <- global(
  pfpr_2016,
  fun = c(
    "min",
    "max",
    "mean"
  ),
  na.rm = TRUE
)

print(
  pfpr_2016_summary
)


# ------------------------------------------------------------
# 6. SELECT THE MAIN PFPR ESTIMATE
#
# The raster contains four layers:
# Data = modelled Pf parasite prevalence estimate
# Mask = sparsely populated areas
# LCI  = lower uncertainty interval
# UCI  = upper uncertainty interval
#
# For the main prevalence covariate we use the Data layer.
# ------------------------------------------------------------

pfpr_2016_data <- pfpr_2016[["Data"]]


cat(
  "\n============================================\n",
  "MAIN PFPR DATA LAYER\n",
  "============================================\n"
)

print(
  pfpr_2016_data
)


# ------------------------------------------------------------
# 7. READ KENYA COUNTY SHAPEFILE
# ------------------------------------------------------------

kenya_counties <- vect(
  "01_raw_data/shapefiles/kenya_counties/ken_admin1.shp"
)

cat(
  "\n============================================\n",
  "KENYA COUNTY SHAPEFILE\n",
  "============================================\n"
)

print(
  kenya_counties
)


cat(
  "\n============================================\n",
  "COUNTY SHAPEFILE COLUMN NAMES\n",
  "============================================\n"
)

print(
  names(
    kenya_counties
  )
)


cat(
  "\n============================================\n",
  "COUNTY SHAPEFILE CRS\n",
  "============================================\n"
)

print(
  crs(
    kenya_counties
  )
)



# ------------------------------------------------------------
# 8. DEFINE THE 12 STUDY COUNTIES
# ------------------------------------------------------------

study_counties <- c(
  "Baringo",
  "Elgeyo-Marakwet",
  "Isiolo",
  "Kilifi",
  "Kirinyaga",
  "Kisii",
  "Kisumu",
  "Kwale",
  "Marsabit",
  "Migori",
  "Turkana",
  "West Pokot"
)


# ------------------------------------------------------------
# 9. CHECK COUNTY NAMES IN SHAPEFILE
# ------------------------------------------------------------

cat(
  "\n============================================\n",
  "COUNTY NAMES IN SHAPEFILE\n",
  "============================================\n"
)

print(
  sort(
    kenya_counties$adm1_name
  )
)


# ------------------------------------------------------------
# 10. SELECT THE 12 STUDY COUNTIES
# ------------------------------------------------------------

study_counties_shape <- kenya_counties[
  kenya_counties$adm1_name %in% study_counties,
]


cat(
  "\n============================================\n",
  "SELECTED STUDY COUNTIES\n",
  "============================================\n"
)

print(
  study_counties_shape$adm1_name
)


cat(
  "\nNumber of selected counties:\n"
)

print(
  nrow(
    study_counties_shape
  )
)


# ------------------------------------------------------------
# 11. AUTOMATIC CHECK
# ------------------------------------------------------------

if (
  nrow(
    study_counties_shape
  ) != 12
) {
  
  stop(
    paste0(
      "ERROR: Expected 12 study counties but selected ",
      nrow(
        study_counties_shape
      ),
      ". Check county-name spelling."
    )
  )
}



# ------------------------------------------------------------
# 12. CROP 2016 PFPR RASTER TO STUDY COUNTIES
# ------------------------------------------------------------

pfpr_2016_crop <- crop(
  pfpr_2016_data,
  study_counties_shape
)


# ------------------------------------------------------------
# 13. MASK 2016 PFPR RASTER TO STUDY COUNTIES
#
# Crop reduces the raster to the bounding box.
# Mask removes pixels outside the selected county boundaries.
# ------------------------------------------------------------

pfpr_2016_mask <- mask(
  pfpr_2016_crop,
  study_counties_shape
)


# ------------------------------------------------------------
# 14. INSPECT CROPPED AND MASKED PFPR RASTER
# ------------------------------------------------------------

cat(
  "\n============================================\n",
  "2016 PFPR RASTER - STUDY AREA\n",
  "============================================\n"
)

print(
  pfpr_2016_mask
)


cat(
  "\n============================================\n",
  "2016 PFPR STUDY-AREA VALUE SUMMARY\n",
  "============================================\n"
)

pfpr_2016_study_summary <- global(
  pfpr_2016_mask,
  fun = c(
    "min",
    "max",
    "mean"
  ),
  na.rm = TRUE
)

print(
  pfpr_2016_study_summary
)


# ------------------------------------------------------------
# 15. QUICK MAP CHECK
# ------------------------------------------------------------

plot(
  pfpr_2016_mask,
  main = "MAP PfPR 2016 - 12 Study Counties"
)

plot(
  study_counties_shape,
  add = TRUE
)

# ------------------------------------------------------------
# 16. EXTRACT 2016 PFPR VALUES BY COUNTY
#
# First extraction only.
# We inspect the county-level results before processing
# all years.
# ------------------------------------------------------------

pfpr_2016_county <- terra::extract(
  pfpr_2016_data,
  study_counties_shape,
  fun = mean,
  na.rm = TRUE
)


# ------------------------------------------------------------
# 17. ADD COUNTY NAMES
# ------------------------------------------------------------

pfpr_2016_county$county <-
  study_counties_shape$adm1_name


pfpr_2016_county$year <- 2016


# ------------------------------------------------------------
# 18. RENAME PREVALENCE VARIABLE
# ------------------------------------------------------------

names(
  pfpr_2016_county
)[
  names(
    pfpr_2016_county
  ) == "Data"
] <- "malaria_prevalence"


# ------------------------------------------------------------
# 19. CREATE PERCENT VERSION FOR INTERPRETATION
# ------------------------------------------------------------

pfpr_2016_county$malaria_prevalence_percent <-
  pfpr_2016_county$malaria_prevalence * 100


# ------------------------------------------------------------
# 20. DISPLAY 2016 COUNTY PREVALENCE
# ------------------------------------------------------------

pfpr_2016_county <- pfpr_2016_county[
  ,
  c(
    "county",
    "year",
    "malaria_prevalence",
    "malaria_prevalence_percent"
  )
]


pfpr_2016_county <- pfpr_2016_county[
  order(
    pfpr_2016_county$county
  ),
]


print(
  pfpr_2016_county
)



# ------------------------------------------------------------
# 21. DEFINE WORLDPOP RASTER FOLDER
# ------------------------------------------------------------

worldpop_raster_dir <-
  "01_raw_data/population/worldpop_rasters"


# ------------------------------------------------------------
# 22. READ WORLDPOP POPULATION RASTER: 2016
# ------------------------------------------------------------

population_2016 <- rast(
  file.path(
    worldpop_raster_dir,
    "ken_pop_2016_UC_100m_R2024B_v1.tif"
  )
)


# ------------------------------------------------------------
# 23. INSPECT WORLDPOP 2016 RASTER
# ------------------------------------------------------------

cat(
  "\n============================================\n",
  "WORLDPOP 2016 RASTER\n",
  "============================================\n"
)

print(
  population_2016
)


cat(
  "\n============================================\n",
  "WORLDPOP 2016 CRS\n",
  "============================================\n"
)

print(
  crs(
    population_2016
  )
)


cat(
  "\n============================================\n",
  "WORLDPOP 2016 EXTENT\n",
  "============================================\n"
)

print(
  ext(
    population_2016
  )
)


cat(
  "\n============================================\n",
  "WORLDPOP 2016 RESOLUTION\n",
  "============================================\n"
)

print(
  res(
    population_2016
  )
)


cat(
  "\n============================================\n",
  "WORLDPOP 2016 VALUE SUMMARY\n",
  "============================================\n"
)

population_2016_summary <- global(
  population_2016,
  fun = c(
    "min",
    "max",
    "mean"
  ),
  na.rm = TRUE
)

print(
  population_2016_summary
)



# ------------------------------------------------------------
# 24. CROP WORLDPOP 2016 TO STUDY AREA
# ------------------------------------------------------------

population_2016_crop <- crop(
  population_2016,
  ext(
    pfpr_2016_crop
  )
)


# ------------------------------------------------------------
# 25. AGGREGATE WORLDPOP TO APPROXIMATELY MATCH PFPR RESOLUTION
#
# WorldPop resolution = 0.0008333333 degrees
# PfPR resolution     = 0.04166667 degrees
#
# 0.04166667 / 0.0008333333 ≈ 50
#
# Therefore, 50 x 50 WorldPop cells correspond approximately
# to one PfPR cell.
#
# We SUM population counts, because we want the total
# population living inside each coarser PfPR-sized cell.
# ------------------------------------------------------------

population_2016_agg <- aggregate(
  population_2016_crop,
  fact = 50,
  fun = sum,
  na.rm = TRUE
)


# ------------------------------------------------------------
# 26. INSPECT AGGREGATED POPULATION RASTER
# ------------------------------------------------------------

cat(
  "\n============================================\n",
  "WORLDPOP 2016 AGGREGATED TO PFPR RESOLUTION\n",
  "============================================\n"
)

print(
  population_2016_agg
)


cat(
  "\n============================================\n",
  "AGGREGATED WORLDPOP RESOLUTION\n",
  "============================================\n"
)

print(
  res(
    population_2016_agg
  )
)


# ------------------------------------------------------------
# 27. CHECK WHETHER PFPR AND POPULATION GRIDS ALIGN
# ------------------------------------------------------------

compareGeom(
  pfpr_2016_crop,
  population_2016_agg,
  stopOnError = FALSE
)



# ------------------------------------------------------------
# 28. ALIGN WORLDPOP 2016 DIRECTLY TO THE PFPR GRID
#
# Because WorldPop contains population COUNTS, we use
# method = "sum" when moving from the fine 100 m grid
# to the coarser PfPR grid.
#
# This preserves population counts much better than
# bilinear interpolation.
# ------------------------------------------------------------

population_2016_aligned <- terra::resample(
  population_2016_crop,
  pfpr_2016_crop,
  method = "sum"
)


# ------------------------------------------------------------
# 29. CHECK THAT THE GRIDS NOW MATCH
# ------------------------------------------------------------

alignment_check_2016 <- compareGeom(
  pfpr_2016_crop,
  population_2016_aligned,
  stopOnError = FALSE
)

cat(
  "\n============================================\n",
  "PFPR-WORLDPOP GRID ALIGNMENT CHECK\n",
  "============================================\n"
)

print(
  alignment_check_2016
)


# ------------------------------------------------------------
# 30. INSPECT ALIGNED POPULATION RASTER
# ------------------------------------------------------------

print(
  population_2016_aligned
)

print(
  res(
    population_2016_aligned
  )
)

print(
  ext(
    population_2016_aligned
  )
)


# ------------------------------------------------------------
# 31. CALCULATE POPULATION-WEIGHTED PFPR NUMERATOR
#
# For each raster cell:
# PfPR x population
# ------------------------------------------------------------

pfpr_population_product_2016 <-
  pfpr_2016_crop * population_2016_aligned


# ------------------------------------------------------------
# 32. EXTRACT COUNTY-LEVEL NUMERATOR
#
# Sum of:
# PfPR x population
# within each county
# ------------------------------------------------------------

pfpr_weighted_numerator_2016 <- terra::extract(
  pfpr_population_product_2016,
  study_counties_shape,
  fun = sum,
  na.rm = TRUE
)


# ------------------------------------------------------------
# 33. EXTRACT COUNTY-LEVEL POPULATION DENOMINATOR
#
# Sum of aligned WorldPop population
# within each county
# ------------------------------------------------------------

population_denominator_2016 <- terra::extract(
  population_2016_aligned,
  study_counties_shape,
  fun = sum,
  na.rm = TRUE
)


# ------------------------------------------------------------
# 34. COMBINE NUMERATOR AND DENOMINATOR
# ------------------------------------------------------------

pfpr_weighted_2016 <- data.frame(
  
  county = study_counties_shape$adm1_name,
  
  year = 2016,
  
  weighted_numerator =
    pfpr_weighted_numerator_2016[[2]],
  
  population_weight =
    population_denominator_2016[[2]]
)


# ------------------------------------------------------------
# 35. CALCULATE POPULATION-WEIGHTED PFPR
# ------------------------------------------------------------

pfpr_weighted_2016$malaria_prevalence <-
  pfpr_weighted_2016$weighted_numerator /
  pfpr_weighted_2016$population_weight


pfpr_weighted_2016$malaria_prevalence_percent <-
  pfpr_weighted_2016$malaria_prevalence * 100


# ------------------------------------------------------------
# 36. SORT AND DISPLAY RESULTS
# ------------------------------------------------------------

pfpr_weighted_2016 <- pfpr_weighted_2016[
  order(
    pfpr_weighted_2016$county
  ),
]


print(
  pfpr_weighted_2016
)


# ------------------------------------------------------------
# 37. FUNCTION TO CALCULATE POPULATION-WEIGHTED PFPR
#     FOR ONE YEAR
# ------------------------------------------------------------

calculate_weighted_pfpr <- function(year) {
  
  cat(
    "\n============================================\n",
    "PROCESSING YEAR:", year, "\n",
    "============================================\n"
  )
  
  
  # ----------------------------------------------------------
  # Read MAP PfPR raster
  # ----------------------------------------------------------
  
  pfpr_file <- file.path(
    pfpr_raster_dir,
    paste0(
      "2025_GBD2024_Global_PfPR_",
      year,
      ".tif"
    )
  )
  
  
  pfpr_raster <- rast(
    pfpr_file
  )
  
  
  # Use main PfPR estimate only
  pfpr_data <- pfpr_raster[["Data"]]
  
  
  # Crop PfPR raster to study area
  pfpr_crop <- crop(
    pfpr_data,
    study_counties_shape
  )
  
  
  # ----------------------------------------------------------
  # Read matching WorldPop raster
  # ----------------------------------------------------------
  
  population_file <- file.path(
    worldpop_raster_dir,
    paste0(
      "ken_pop_",
      year,
      "_UC_100m_R2024B_v1.tif"
    )
  )
  
  
  population_raster <- rast(
    population_file
  )
  
  
  # Crop WorldPop roughly to same study area
  population_crop <- crop(
    population_raster,
    ext(
      pfpr_crop
    )
  )
  
  
  # ----------------------------------------------------------
  # Align WorldPop population counts to MAP PfPR grid
  #
  # method = "sum" preserves population counts while
  # aggregating the fine WorldPop grid to the coarser
  # PfPR grid.
  # ----------------------------------------------------------
  
  population_aligned <- terra::resample(
    population_crop,
    pfpr_crop,
    method = "sum"
  )
  
  
  # ----------------------------------------------------------
  # Confirm exact grid alignment
  # ----------------------------------------------------------
  
  alignment_ok <- compareGeom(
    pfpr_crop,
    population_aligned,
    stopOnError = FALSE
  )
  
  
  if (!alignment_ok) {
    
    stop(
      paste0(
        "ERROR: PfPR and WorldPop grids did not align for year ",
        year
      )
    )
  }
  
  
  # ----------------------------------------------------------
  # Calculate PfPR x population for each cell
  # ----------------------------------------------------------
  
  pfpr_population_product <-
    pfpr_crop * population_aligned
  
  
  # ----------------------------------------------------------
  # Sum weighted numerator within each county
  # ----------------------------------------------------------
  
  weighted_numerator <- terra::extract(
    pfpr_population_product,
    study_counties_shape,
    fun = sum,
    na.rm = TRUE
  )
  
  
  # ----------------------------------------------------------
  # Sum population denominator within each county
  # ----------------------------------------------------------
  
  population_denominator <- terra::extract(
    population_aligned,
    study_counties_shape,
    fun = sum,
    na.rm = TRUE
  )
  
  
  # ----------------------------------------------------------
  # Create county-year result
  # ----------------------------------------------------------
  
  result <- data.frame(
    
    county =
      study_counties_shape$adm1_name,
    
    year =
      year,
    
    weighted_numerator =
      weighted_numerator[[2]],
    
    population_weight =
      population_denominator[[2]]
  )
  
  
  # ----------------------------------------------------------
  # Calculate population-weighted PfPR
  # ----------------------------------------------------------
  
  result$malaria_prevalence <-
    result$weighted_numerator /
    result$population_weight
  
  
  result$malaria_prevalence_percent <-
    result$malaria_prevalence * 100
  
  
  return(
    result
  )
}


# ------------------------------------------------------------
# 38. PROCESS ALL AVAILABLE PFPR YEARS
# ------------------------------------------------------------

pfpr_years <- 2016:2024


pfpr_weighted_all <- lapply(
  pfpr_years,
  calculate_weighted_pfpr
)


# ------------------------------------------------------------
# 39. COMBINE ALL YEARS
# ------------------------------------------------------------

pfpr_weighted_all <- do.call(
  rbind,
  pfpr_weighted_all
)


pfpr_weighted_all <- pfpr_weighted_all[
  order(
    pfpr_weighted_all$county,
    pfpr_weighted_all$year
  ),
]


# ------------------------------------------------------------
# 40. DISPLAY FINAL 2016-2024 RESULTS
# ------------------------------------------------------------

print(
  pfpr_weighted_all
)


# ------------------------------------------------------------
# 41. VALIDATE EXPECTED NUMBER OF ROWS
#
# 12 counties x 9 years = 108 rows
# ------------------------------------------------------------

cat(
  "\n============================================\n",
  "FINAL PFPR DATA CHECK\n",
  "============================================\n"
)

cat(
  "Rows:",
  nrow(
    pfpr_weighted_all
  ),
  "\n"
)

cat(
  "Counties:",
  length(
    unique(
      pfpr_weighted_all$county
    )
  ),
  "\n"
)

cat(
  "Years:",
  paste(
    sort(
      unique(
        pfpr_weighted_all$year
      )
    ),
    collapse = ", "
  ),
  "\n"
)


if (
  nrow(
    pfpr_weighted_all
  ) != 108
) {
  
  stop(
    paste0(
      "ERROR: Expected 108 county-year rows, found ",
      nrow(
        pfpr_weighted_all
      )
    )
  )
}


# ------------------------------------------------------------
# 42. CHECK FOR MISSING OR INVALID PREVALENCE VALUES
# ------------------------------------------------------------

if (
  any(
    is.na(
      pfpr_weighted_all$malaria_prevalence
    )
  )
) {
  
  stop(
    "ERROR: Missing malaria prevalence values detected."
  )
}


if (
  any(
    pfpr_weighted_all$malaria_prevalence < 0 |
    pfpr_weighted_all$malaria_prevalence > 1
  )
) {
  
  stop(
    "ERROR: Malaria prevalence values outside 0-1 detected."
  )
}


cat(
  "\nAll 2016-2024 weighted PfPR checks passed.\n"
)


# ------------------------------------------------------------
# 43. KEEP FINAL VARIABLES
# ------------------------------------------------------------

pfpr_final_2016_2024 <- pfpr_weighted_all |>
  dplyr::select(
    county,
    year,
    malaria_prevalence,
    malaria_prevalence_percent
  )


# ------------------------------------------------------------
# 44. SAVE FINAL POPULATION-WEIGHTED PFPR DATASET
# ------------------------------------------------------------

write.csv(
  pfpr_final_2016_2024,
  "02_clean_data/malaria_prevalence/county_malaria_prevalence_2016_2024.csv",
  row.names = FALSE
)


cat(
  "\nSaved:",
  "02_clean_data/malaria_prevalence/county_malaria_prevalence_2016_2024.csv",
  "\n"
)

dim(pfpr_final_2016_2024)

table(pfpr_final_2016_2024$year)

head(pfpr_final_2016_2024)


# ------------------------------------------------------------
# 45. CREATE 2025 PFPR VALUES
#
# MAP PfPR raster data are available only through 2024.
# To retain the full 2016–2025 study period, the 2024
# population-weighted county PfPR estimate is carried
# forward to 2025.
#
# This assumption will later be checked in sensitivity
# analysis by excluding 2025 observations.
# ------------------------------------------------------------

pfpr_2025 <- pfpr_final_2016_2024 %>%
  filter(
    year == 2024
  ) %>%
  mutate(
    year = 2025
  )


# ------------------------------------------------------------
# 46. COMBINE 2016–2025 PFPR DATA
# ------------------------------------------------------------

pfpr_final_2016_2025 <- bind_rows(
  pfpr_final_2016_2024,
  pfpr_2025
) %>%
  arrange(
    county,
    year
  )


# ------------------------------------------------------------
# 47. VALIDATE FINAL DATASET
#
# 12 counties x 10 years = 120 rows
# ------------------------------------------------------------

cat(
  "\n============================================\n",
  "FINAL 2016-2025 PFPR CHECK\n",
  "============================================\n"
)

cat(
  "Rows:",
  nrow(pfpr_final_2016_2025),
  "\n"
)

cat(
  "Counties:",
  n_distinct(pfpr_final_2016_2025$county),
  "\n"
)

cat(
  "Years:",
  paste(
    sort(unique(pfpr_final_2016_2025$year)),
    collapse = ", "
  ),
  "\n"
)

table(
  pfpr_final_2016_2025$year
)