# ============================================================
# OBJECTIVE 3
# Spatio-temporal modelling of malaria incidence using
# environmental and entomological data, 2016–2025
# ============================================================


# ============================================================
# PART A: PROJECT SETUP
# ============================================================

project_root <- path.expand("~/Malaria_Project")

.libPaths(
  unique(
    c(
      path.expand("~/R/library"),
      .libPaths()
    )
  )
)

required_packages <- c(
  "tidyverse",
  "sf",
  "spdep"
)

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

library(tidyverse)
library(sf)
library(spdep)

set.seed(2026)


# ============================================================
# DEFINE INPUT AND RESULTS FOLDERS
# ============================================================

objective2_vector_folder <- file.path(
  project_root,
  "04_results",
  "objective2_revised",
  "06_vector_models"
)

objective3_results_folder <- file.path(
  project_root,
  "04_results",
  "objective3_spatiotemporal"
)

data_checks_folder <- file.path(
  objective3_results_folder,
  "01_data_checks"
)

spatial_structure_folder <- file.path(
  objective3_results_folder,
  "02_spatial_structure"
)

model_folder <- file.path(
  objective3_results_folder,
  "03_models"
)

plots_folder <- file.path(
  objective3_results_folder,
  "04_plots"
)

objective3_folders <- c(
  data_checks_folder,
  spatial_structure_folder,
  model_folder,
  plots_folder
)

invisible(
  lapply(
    objective3_folders,
    dir.create,
    recursive = TRUE,
    showWarnings = FALSE
  )
)


# ============================================================
# PART B: LOAD THE COMPLETED QUARTERLY PANEL
# ============================================================

objective3_data <- readr::read_csv(
  file.path(
    objective2_vector_folder,
    "female_anopheles_completed_quarterly_panel.csv"
  ),
  show_col_types = FALSE
)


# ============================================================
# PART C: PREPARE THE ANALYTICAL DATASET
# ============================================================

objective3_data <- objective3_data %>%
  dplyr::filter(
    has_case_data == TRUE,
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
  ) %>%
  dplyr::mutate(
    county = factor(county),
    
    quarter = factor(
      quarter,
      levels = c(1, 2, 3, 4)
    ),
    
    dominant_landcover = stats::relevel(
      factor(dominant_landcover),
      ref = "Grassland"
    )
  ) %>%
  dplyr::arrange(
    county,
    year,
    quarter
  )


# ============================================================
# CREATE OBJECTIVE 3 INDICES
# ============================================================

county_index <- objective3_data %>%
  dplyr::distinct(county) %>%
  dplyr::arrange(county) %>%
  dplyr::mutate(
    county_id = dplyr::row_number()
  )

objective3_data <- objective3_data %>%
  dplyr::left_join(
    county_index,
    by = "county"
  ) %>%
  dplyr::mutate(
    time_id = as.integer(time_index)
    
  )


# ============================================================
# CHECK THE FINAL DATA STRUCTURE
# ============================================================

objective3_data_check <- objective3_data %>%
  dplyr::summarise(
    rows = dplyr::n(),
    counties = dplyr::n_distinct(county),
    minimum_year = min(year, na.rm = TRUE),
    maximum_year = max(year, na.rm = TRUE),
    minimum_time_id = min(time_id, na.rm = TRUE),
    maximum_time_id = max(time_id, na.rm = TRUE),
    observed_vector_rows = sum(
      female_anopheles_source == "Observed"
    ),
    predicted_vector_rows = sum(
      female_anopheles_source == "Model-predicted mean"
    ),
    missing_cases = sum(is.na(malaria_cases)),
    missing_offset = sum(is.na(log_population_seeking_care))
  )

print(
  objective3_data_check,
  width = Inf
)


# ============================================================
# CHECK OBSERVATIONS PER COUNTY
# ============================================================

objective3_county_check <- objective3_data %>%
  dplyr::count(
    county,
    name = "usable_quarters"
  )

print(
  objective3_county_check,
  n = Inf
)


# ============================================================
# CHECK DUPLICATE COUNTY-QUARTERS
# ============================================================

objective3_duplicates <- objective3_data %>%
  dplyr::count(
    county,
    year,
    quarter,
    name = "records"
  ) %>%
  dplyr::filter(
    records > 1
  )

print(
  objective3_duplicates,
  n = Inf
)


# ============================================================
# SAVE PREPARED DATA AND CHECKS
# ============================================================

readr::write_csv(
  objective3_data,
  file.path(
    data_checks_folder,
    "objective3_quarterly_analytical_data.csv"
  )
)

readr::write_csv(
  objective3_data_check,
  file.path(
    data_checks_folder,
    "objective3_data_structure_check.csv"
  )
)

readr::write_csv(
  objective3_county_check,
  file.path(
    data_checks_folder,
    "objective3_quarters_per_county.csv"
  )
)

readr::write_csv(
  objective3_duplicates,
  file.path(
    data_checks_folder,
    "objective3_duplicate_check.csv"
  )
)



# ============================================================
# VERIFY DOMINANT LAND-COVER ASSIGNMENT
# ============================================================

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

landcover_verification <- objective3_data %>%
  dplyr::rowwise() %>%
  dplyr::mutate(
    recalculated_dominant_landcover =
      landcover_labels[
        which.max(
          dplyr::c_across(
            dplyr::all_of(landcover_columns)
          )
        )
      ],
    
    landcover_matches =
      as.character(dominant_landcover) ==
      recalculated_dominant_landcover
  ) %>%
  dplyr::ungroup()

landcover_check_summary <- landcover_verification %>%
  dplyr::summarise(
    rows_checked = dplyr::n(),
    matching_rows = sum(landcover_matches),
    mismatched_rows = sum(!landcover_matches)
  )

print(
  landcover_check_summary,
  width = Inf
)

if (
  landcover_check_summary$mismatched_rows > 0
) {
  stop(
    "Some dominant_landcover values do not match the largest land-cover proportion."
  )
}


# ============================================================
# PART D: LOAD AND PREPARE COUNTY BOUNDARIES
# ============================================================

county_shapefile_path <- file.path(
  project_root,
  "01_raw_data",
  "shapefiles",
  "kenya_counties",
  "ken_admin1.shp"
)

kenya_counties <- sf::st_read(
  county_shapefile_path,
  quiet = TRUE
)


# ============================================================
# CHECK SHAPEFILE
# ============================================================

cat("\nNumber of counties in shapefile:\n")
print(nrow(kenya_counties))

cat("\nShapefile variables:\n")
print(names(kenya_counties))

cat("\nCoordinate reference system:\n")
print(sf::st_crs(kenya_counties))

cat("\nInvalid geometries before correction:\n")
print(
  sum(
    !sf::st_is_valid(kenya_counties)
  )
)


# ============================================================
# CORRECT INVALID GEOMETRIES IF NECESSARY
# ============================================================

kenya_counties <- sf::st_make_valid(
  kenya_counties
)

cat("\nInvalid geometries after correction:\n")
print(
  sum(
    !sf::st_is_valid(kenya_counties)
  )
)


# ============================================================
# PREPARE COUNTY NAMES
# ============================================================

kenya_counties <- kenya_counties %>%
  dplyr::mutate(
    county = stringr::str_squish(
      as.character(adm1_name)
    )
  )


# ============================================================
# LIST THE 12 STUDY COUNTIES
# ============================================================

study_county_names <- objective3_data %>%
  dplyr::distinct(county) %>%
  dplyr::mutate(
    county = as.character(county)
  ) %>%
  dplyr::arrange(county)


print(
  study_county_names,
  n = Inf
)


# ============================================================
# CHECK COUNTY-NAME MATCHING
# ============================================================

unmatched_objective3_counties <- study_county_names %>%
  dplyr::anti_join(
    kenya_counties %>%
      sf::st_drop_geometry() %>%
      dplyr::distinct(county),
    by = "county"
  )

cat("\nObjective 3 counties not found in shapefile:\n")

print(
  unmatched_objective3_counties,
  n = Inf
)


matched_shapefile_names <- kenya_counties %>%
  sf::st_drop_geometry() %>%
  dplyr::distinct(county) %>%
  dplyr::semi_join(
    study_county_names,
    by = "county"
  )

# ============================================================
# DISPLAY MATCHED STUDY COUNTIES
# ============================================================

cat("\nMatched study counties in shapefile:\n")

print(
  tibble::as_tibble(
    matched_shapefile_names
  ),
  n = Inf
)


# ============================================================
# STOP IF ANY STUDY COUNTY IS UNMATCHED
# ============================================================

if (nrow(unmatched_objective3_counties) > 0) {
  stop(
    "Some Objective 3 county names do not match the shapefile."
  )
}


# ============================================================
# RETAIN ONLY THE 12 STUDY COUNTIES
# ============================================================

objective3_counties_sf <- kenya_counties %>%
  dplyr::filter(
    county %in% study_county_names$county
  ) %>%
  dplyr::arrange(county)


# ============================================================
# CONFIRM THE SPATIAL DATASET
# ============================================================

objective3_spatial_check <- tibble::tibble(
  spatial_features = nrow(objective3_counties_sf),
  
  unique_counties = dplyr::n_distinct(
    objective3_counties_sf$county
  ),
  
  invalid_geometries = sum(
    !sf::st_is_valid(objective3_counties_sf)
  )
)

print(
  objective3_spatial_check,
  width = Inf
)


if (nrow(objective3_counties_sf) != 12) {
  stop(
    "The spatial dataset does not contain exactly 12 study counties."
  )
}


# ============================================================
# PART E: CREATE SHARED-BOUNDARY ADJACENCY
# ============================================================

# Queen contiguity:
# Counties are neighbours if they share a boundary point or edge.

queen_neighbours <- spdep::poly2nb(
  objective3_counties_sf,
  queen = TRUE,
  row.names = objective3_counties_sf$county
)


# ============================================================
# NUMBER OF NEIGHBOURS PER COUNTY
# ============================================================

queen_neighbour_summary <- tibble::tibble(
  county = objective3_counties_sf$county,
  
  number_of_selected_neighbours = spdep::card(
    queen_neighbours
  ),
  
  selected_neighbours = vapply(
    seq_along(queen_neighbours),
    
    function(i) {
      
      neighbour_ids <- queen_neighbours[[i]]
      
      if (
        length(neighbour_ids) == 0 ||
        identical(neighbour_ids, 0L)
      ) {
        
        return("None")
        
      }
      
      paste(
        objective3_counties_sf$county[
          neighbour_ids
        ],
        collapse = "; "
      )
    },
    
    FUN.VALUE = character(1)
  )
)

print(
  queen_neighbour_summary,
  n = Inf,
  width = Inf
)


# ============================================================
# IDENTIFY ISOLATED COUNTIES
# ============================================================

isolated_counties <- queen_neighbour_summary %>%
  dplyr::filter(
    number_of_selected_neighbours == 0
  )

cat("\nCounties with no shared-boundary neighbour:\n")

print(
  isolated_counties,
  n = Inf,
  width = Inf
)


# ============================================================
# IDENTIFY CONNECTED COMPONENTS
# ============================================================

queen_components <- spdep::n.comp.nb(
  queen_neighbours
)

cat("\nNumber of connected spatial components:\n")
print(queen_components$nc)


queen_component_summary <- tibble::tibble(
  county = objective3_counties_sf$county,
  spatial_component = queen_components$comp.id,
  number_of_selected_neighbours = spdep::card(
    queen_neighbours
  )
)

print(
  queen_component_summary,
  n = Inf
)


# ============================================================
# CREATE A SIMPLE ADJACENCY MAP
# ============================================================

objective3_centroids <- sf::st_point_on_surface(
  objective3_counties_sf
)

centroid_coordinates <- sf::st_coordinates(
  objective3_centroids
)


adjacency_links <- purrr::map_dfr(
  seq_along(queen_neighbours),
  
  function(i) {
    
    neighbour_ids <- queen_neighbours[[i]]
    
    if (
      length(neighbour_ids) == 0 ||
      identical(neighbour_ids, 0L)
    ) {
      return(tibble::tibble())
    }
    
    neighbour_ids <- neighbour_ids[
      neighbour_ids > i
    ]
    
    if (length(neighbour_ids) == 0) {
      return(tibble::tibble())
    }
    
    tibble::tibble(
      x = centroid_coordinates[i, 1],
      y = centroid_coordinates[i, 2],
      xend = centroid_coordinates[
        neighbour_ids,
        1
      ],
      yend = centroid_coordinates[
        neighbour_ids,
        2
      ]
    )
  }
)


queen_adjacency_plot <- ggplot2::ggplot() +
  
  ggplot2::geom_sf(
    data = objective3_counties_sf,
    fill = "white",
    linewidth = 0.4
  ) +
  
  ggplot2::geom_segment(
    data = adjacency_links,
    ggplot2::aes(
      x = x,
      y = y,
      xend = xend,
      yend = yend
    ),
    linewidth = 0.5
  ) +
  
  ggplot2::geom_sf(
    data = objective3_centroids,
    size = 1.8
  ) +
  
  ggplot2::geom_sf_text(
    data = objective3_centroids,
    ggplot2::aes(
      label = county
    ),
    size = 2.7,
    nudge_y = 0.10
  ) +
  
  ggplot2::labs(
    title = "Shared-boundary adjacency among Objective 3 counties",
    subtitle = "Queen contiguity using only the 12 selected counties"
  ) +
  
  ggplot2::theme_minimal()


print(
  queen_adjacency_plot
)


# ============================================================
# SAVE SPATIAL CHECKS
# ============================================================

readr::write_csv(
  objective3_spatial_check,
  file.path(
    spatial_structure_folder,
    "objective3_spatial_data_check.csv"
  )
)

readr::write_csv(
  queen_neighbour_summary,
  file.path(
    spatial_structure_folder,
    "queen_neighbour_summary.csv"
  )
)

readr::write_csv(
  queen_component_summary,
  file.path(
    spatial_structure_folder,
    "queen_connected_components.csv"
  )
)

readr::write_csv(
  isolated_counties,
  file.path(
    spatial_structure_folder,
    "queen_isolated_counties.csv"
  )
)

ggplot2::ggsave(
  filename = file.path(
    spatial_structure_folder,
    "queen_adjacency_map.png"
  ),
  plot = queen_adjacency_plot,
  width = 10,
  height = 8,
  dpi = 300
)

saveRDS(
  objective3_counties_sf,
  file.path(
    spatial_structure_folder,
    "objective3_counties_sf.rds"
  )
)

saveRDS(
  queen_neighbours,
  file.path(
    spatial_structure_folder,
    "queen_neighbours.rds"
  )
)


# ============================================================
# PART F: PREPARE MODEL-READY DATA FOR INLA
# ============================================================

# The original data contain 40 calendar quarters from 2016–2025.
# After creating lagged rainfall, temperature and humidity,
# the first quarter is unavailable for each county.
#
# Therefore:
# 40 original quarters
# 39 usable quarters
# 12 counties
# 39 × 12 = 468 county-quarter rows
#
# The 468 rows contain:
# 153 observed female Anopheles values
# 315 model-predicted female Anopheles means


# ============================================================
# CREATE CONSECUTIVE TEMPORAL INDEX
# ============================================================

objective3_data <- objective3_data %>%
  dplyr::mutate(
    
    # Original time_id runs from 2 to 40.
    # temporal_id renumbers these usable periods from 1 to 39
    # for the INLA RW2 temporal effect.
    
    temporal_id = match(
      time_id,
      sort(unique(time_id))
    ),
    
    # Ensure county_id is stored as an integer index.
    
    county_id = as.integer(
      county_id
    ),
    
    # Retain quarter as a categorical seasonal variable.
    
    quarter = factor(
      quarter,
      levels = c("1", "2", "3", "4")
    ),
    
    # Retain Grassland as the reference land-cover category.
    
    dominant_landcover = stats::relevel(
      factor(dominant_landcover),
      ref = "Grassland"
    )
  ) %>%
  dplyr::arrange(
    county_id,
    temporal_id
  )


# ============================================================
# CHECK COUNTY AND TEMPORAL INDICES
# ============================================================

objective3_index_check <- objective3_data %>%
  dplyr::summarise(
    
    rows = dplyr::n(),
    
    counties = dplyr::n_distinct(
      county_id
    ),
    
    temporal_periods = dplyr::n_distinct(
      temporal_id
    ),
    
    minimum_county_id = min(
      county_id,
      na.rm = TRUE
    ),
    
    maximum_county_id = max(
      county_id,
      na.rm = TRUE
    ),
    
    minimum_temporal_id = min(
      temporal_id,
      na.rm = TRUE
    ),
    
    maximum_temporal_id = max(
      temporal_id,
      na.rm = TRUE
    ),
    
    missing_county_id = sum(
      is.na(county_id)
    ),
    
    missing_temporal_id = sum(
      is.na(temporal_id)
    )
  )

cat("\nObjective 3 model index check:\n")

print(
  objective3_index_check,
  width = Inf
)


# ============================================================
# CHECK THAT EACH USABLE QUARTER HAS ALL 12 COUNTIES
# ============================================================

objective3_temporal_balance <- objective3_data %>%
  dplyr::count(
    temporal_id,
    name = "number_of_counties"
  )

cat("\nNumber of counties in each usable quarter:\n")

print(
  objective3_temporal_balance,
  n = Inf
)


if (
  any(
    objective3_temporal_balance$number_of_counties != 12
  )
) {
  stop(
    "Some temporal periods do not contain all 12 counties."
  )
}


# ============================================================
# CHECK OBSERVED AND MODEL-PREDICTED VECTOR VALUES
# ============================================================

objective3_vector_source_check <- objective3_data %>%
  dplyr::count(
    female_anopheles_source,
    name = "rows"
  )

cat("\nFemale Anopheles source in Objective 3 data:\n")

print(
  objective3_vector_source_check,
  n = Inf
)


# ============================================================
# CREATE NATURAL-SPLINE BASIS VARIABLES
# ============================================================

# Objective 2 found nonlinear effects for:
# rainfall_lag1
# temperature_lag1
# ndvi
#
# Each nonlinear effect is represented by three spline columns.
# These columns must be interpreted together as one curved effect.

rainfall_basis <- splines::ns(
  objective3_data$rainfall_lag1,
  df = 3
)

temperature_basis <- splines::ns(
  objective3_data$temperature_lag1,
  df = 3
)

ndvi_basis <- splines::ns(
  objective3_data$ndvi,
  df = 3
)


objective3_data <- objective3_data %>%
  dplyr::mutate(
    
    rainfall_ns1 = rainfall_basis[, 1],
    rainfall_ns2 = rainfall_basis[, 2],
    rainfall_ns3 = rainfall_basis[, 3],
    
    temperature_ns1 = temperature_basis[, 1],
    temperature_ns2 = temperature_basis[, 2],
    temperature_ns3 = temperature_basis[, 3],
    
    ndvi_ns1 = ndvi_basis[, 1],
    ndvi_ns2 = ndvi_basis[, 2],
    ndvi_ns3 = ndvi_basis[, 3]
  )


# ============================================================
# DEFINE VARIABLES REQUIRED FOR THE INLA MODEL
# ============================================================

objective3_model_variables <- c(
  "malaria_cases",
  "log_population_seeking_care",
  "rainfall_ns1",
  "rainfall_ns2",
  "rainfall_ns3",
  "temperature_ns1",
  "temperature_ns2",
  "temperature_ns3",
  "humidity_lag1",
  "ndvi_ns1",
  "ndvi_ns2",
  "ndvi_ns3",
  "dominant_landcover",
  "log1p_female_anopheles_completed",
  "quarter",
  "county_id",
  "temporal_id"
)


# ============================================================
# CHECK MISSING VALUES IN ALL MODEL VARIABLES
# ============================================================

objective3_model_missingness <- objective3_data %>%
  dplyr::summarise(
    dplyr::across(
      dplyr::all_of(
        objective3_model_variables
      ),
      ~ sum(is.na(.x))
    )
  ) %>%
  tidyr::pivot_longer(
    cols = dplyr::everything(),
    names_to = "variable",
    values_to = "missing_values"
  )

cat("\nMissing values in Objective 3 model variables:\n")

print(
  objective3_model_missingness,
  n = Inf
)


if (
  any(
    objective3_model_missingness$missing_values > 0
  )
) {
  stop(
    "At least one required Objective 3 model variable contains missing values."
  )
}


# ============================================================
# FINAL MODEL-READY DATA CHECK
# ============================================================

objective3_model_ready_check <- objective3_data %>%
  dplyr::summarise(
    
    rows = dplyr::n(),
    
    counties = dplyr::n_distinct(
      county
    ),
    
    usable_quarters = dplyr::n_distinct(
      temporal_id
    ),
    
    observed_vector_rows = sum(
      female_anopheles_source == "Observed"
    ),
    
    predicted_vector_rows = sum(
      female_anopheles_source ==
        "Model-predicted mean"
    ),
    
    missing_model_values = sum(
      is.na(
        dplyr::select(
          objective3_data,
          dplyr::all_of(
            objective3_model_variables
          )
        )
      )
    )
  )

cat("\nFinal Objective 3 model-ready data check:\n")

print(
  objective3_model_ready_check,
  width = Inf
)


# ============================================================
# SAVE MODEL-READY DATA AND CHECKS
# ============================================================

readr::write_csv(
  objective3_data,
  file.path(
    data_checks_folder,
    "objective3_model_ready_data.csv"
  )
)

readr::write_csv(
  objective3_index_check,
  file.path(
    data_checks_folder,
    "objective3_model_index_check.csv"
  )
)

readr::write_csv(
  objective3_temporal_balance,
  file.path(
    data_checks_folder,
    "objective3_temporal_balance_check.csv"
  )
)

readr::write_csv(
  objective3_vector_source_check,
  file.path(
    data_checks_folder,
    "objective3_vector_source_check.csv"
  )
)

readr::write_csv(
  objective3_model_missingness,
  file.path(
    data_checks_folder,
    "objective3_model_variable_missingness.csv"
  )
)

readr::write_csv(
  objective3_model_ready_check,
  file.path(
    data_checks_folder,
    "objective3_model_ready_check.csv"
  )
)


# ============================================================
# PART G: FIT BAYESIAN NEGATIVE BINOMIAL INLA MODELS
# ============================================================


# ============================================================
# LOAD INLA
# ============================================================

if (!requireNamespace("INLA", quietly = TRUE)) {
  stop(
    paste(
      "INLA is not installed.",
      "Install it before continuing."
    )
  )
}

library(INLA)


# ============================================================
# DEFINE THE COMMON FIXED-EFFECT TERMS
# ============================================================

# These terms were selected in Objective 2:
#
# Nonlinear:
# rainfall_lag1
# temperature_lag1
# ndvi
#
# Linear:
# humidity_lag1
#
# Additional terms:
# dominant land cover
# completed female Anopheles abundance
# quarter seasonality
# population offset

fixed_effect_formula <- paste(
  "rainfall_ns1 + rainfall_ns2 + rainfall_ns3",
  "temperature_ns1 + temperature_ns2 + temperature_ns3",
  "humidity_lag1",
  "ndvi_ns1 + ndvi_ns2 + ndvi_ns3",
  "dominant_landcover",
  "log1p_female_anopheles_completed",
  "quarter",
  sep = " + "
)


# ============================================================
# COMMON INLA CONTROL SETTINGS
# ============================================================

objective3_control_compute <- list(
  dic = TRUE,
  waic = TRUE,
  cpo = TRUE,
  config = TRUE
)

objective3_control_predictor <- list(
  compute = TRUE,
  link = 1
)

objective3_control_fixed <- list(
  mean = 0,
  prec = 0.001
)


# ============================================================
# MODEL 1: FIXED EFFECTS ONLY
# ============================================================

formula_fixed <- stats::as.formula(
  paste0(
    "malaria_cases ~ 1 + ",
    fixed_effect_formula,
    " + offset(log_population_seeking_care)"
  )
)


model_fixed <- INLA::inla(
  formula = formula_fixed,
  
  family = "nbinomial",
  
  data = objective3_data,
  
  control.compute =
    objective3_control_compute,
  
  control.predictor =
    objective3_control_predictor,
  
  control.fixed =
    objective3_control_fixed,
  
  verbose = FALSE
)


# ============================================================
# MODEL 2: FIXED EFFECTS + RW2 TEMPORAL EFFECT
# ============================================================

formula_rw2 <- stats::as.formula(
  paste0(
    "malaria_cases ~ 1 + ",
    fixed_effect_formula,
    
    " + f(",
    "temporal_id, ",
    'model = "rw2", ',
    "constr = TRUE, ",
    "scale.model = TRUE",
    ")",
    
    " + offset(log_population_seeking_care)"
  )
)


model_rw2 <- INLA::inla(
  formula = formula_rw2,
  
  family = "nbinomial",
  
  data = objective3_data,
  
  control.compute =
    objective3_control_compute,
  
  control.predictor =
    objective3_control_predictor,
  
  control.fixed =
    objective3_control_fixed,
  
  verbose = FALSE
)


# ============================================================
# MODEL 3: FIXED EFFECTS + IID COUNTY EFFECT
# ============================================================

# This model determines whether persistent county differences
# improve model fit without including an RW2 temporal effect.

formula_iid <- stats::as.formula(
  paste0(
    "malaria_cases ~ 1 + ",
    fixed_effect_formula,
    
    " + f(",
    "county_id, ",
    'model = "iid"',
    ")",
    
    " + offset(log_population_seeking_care)"
  )
)


model_iid <- INLA::inla(
  formula = formula_iid,
  
  family = "nbinomial",
  
  data = objective3_data,
  
  control.compute =
    objective3_control_compute,
  
  control.predictor =
    objective3_control_predictor,
  
  control.fixed =
    objective3_control_fixed,
  
  verbose = FALSE
)


# ============================================================
# MODEL 4: FIXED EFFECTS + RW2 + IID COUNTY EFFECT
# ============================================================

# This model contains:
# 1. measured environmental and entomological covariates;
# 2. a smooth common temporal effect;
# 3. persistent unstructured county heterogeneity.

formula_rw2_iid <- stats::as.formula(
  paste0(
    "malaria_cases ~ 1 + ",
    fixed_effect_formula,
    
    " + f(",
    "temporal_id, ",
    'model = "rw2", ',
    "constr = TRUE, ",
    "scale.model = TRUE",
    ")",
    
    " + f(",
    "county_id, ",
    'model = "iid"',
    ")",
    
    " + offset(log_population_seeking_care)"
  )
)


model_rw2_iid <- INLA::inla(
  formula = formula_rw2_iid,
  
  family = "nbinomial",
  
  data = objective3_data,
  
  control.compute =
    objective3_control_compute,
  
  control.predictor =
    objective3_control_predictor,
  
  control.fixed =
    objective3_control_fixed,
  
  verbose = FALSE
)


# ============================================================
# CHECK THAT ALL FOUR MODELS FITTED SUCCESSFULLY
# ============================================================

model_status <- tibble::tibble(
  model = c(
    "Fixed effects only",
    "Fixed effects + RW2",
    "Fixed effects + IID county",
    "Fixed effects + RW2 + IID county"
  ),
  
  fitted_successfully = c(
    model_fixed$ok,
    model_rw2$ok,
    model_iid$ok,
    model_rw2_iid$ok
  )
)


cat(
  "\nObjective 3 model fitting status:\n"
)

print(
  model_status,
  n = Inf,
  width = Inf
)


if (
  any(
    model_status$fitted_successfully != TRUE
  )
) {
  stop(
    "At least one Objective 3 INLA model did not fit successfully."
  )
}


# ============================================================
# FUNCTION TO CALCULATE MEAN NEGATIVE LOG-CPO
# ============================================================

safe_mean_negative_log_cpo <- function(model) {
  
  valid_cpo <- model$cpo$cpo[
    is.finite(
      model$cpo$cpo
    ) &
      model$cpo$cpo > 0
  ]
  
  if (
    length(
      valid_cpo
    ) == 0
  ) {
    return(
      NA_real_
    )
  }
  
  mean(
    -log(
      valid_cpo
    )
  )
}


# ============================================================
# FUNCTION TO COUNT FAILED CPO VALUES
# ============================================================

count_failed_cpo <- function(model) {
  
  sum(
    model$cpo$failure > 0,
    na.rm = TRUE
  )
}


# ============================================================
# COMPARE ALL FOUR MODELS
# ============================================================

objective3_model_comparison <- tibble::tibble(
  model = c(
    "Fixed effects only",
    "Fixed effects + RW2",
    "Fixed effects + IID county",
    "Fixed effects + RW2 + IID county"
  ),
  
  temporal_structure = c(
    "None",
    "RW2",
    "None",
    "RW2"
  ),
  
  county_structure = c(
    "None",
    "None",
    "IID county",
    "IID county"
  ),
  
  DIC = c(
    model_fixed$dic$dic,
    model_rw2$dic$dic,
    model_iid$dic$dic,
    model_rw2_iid$dic$dic
  ),
  
  effective_parameters_DIC = c(
    model_fixed$dic$p.eff,
    model_rw2$dic$p.eff,
    model_iid$dic$p.eff,
    model_rw2_iid$dic$p.eff
  ),
  
  WAIC = c(
    model_fixed$waic$waic,
    model_rw2$waic$waic,
    model_iid$waic$waic,
    model_rw2_iid$waic$waic
  ),
  
  effective_parameters_WAIC = c(
    model_fixed$waic$p.eff,
    model_rw2$waic$p.eff,
    model_iid$waic$p.eff,
    model_rw2_iid$waic$p.eff
  ),
  
  mean_negative_log_CPO = c(
    safe_mean_negative_log_cpo(
      model_fixed
    ),
    
    safe_mean_negative_log_cpo(
      model_rw2
    ),
    
    safe_mean_negative_log_cpo(
      model_iid
    ),
    
    safe_mean_negative_log_cpo(
      model_rw2_iid
    )
  ),
  
  failed_CPO_values = c(
    count_failed_cpo(
      model_fixed
    ),
    
    count_failed_cpo(
      model_rw2
    ),
    
    count_failed_cpo(
      model_iid
    ),
    
    count_failed_cpo(
      model_rw2_iid
    )
  )
) %>%
  
  dplyr::mutate(
    delta_DIC =
      DIC -
      min(
        DIC,
        na.rm = TRUE
      ),
    
    delta_WAIC =
      WAIC -
      min(
        WAIC,
        na.rm = TRUE
      )
  ) %>%
  
  dplyr::arrange(
    WAIC
  )


cat(
  "\nComparison of all four Objective 3 INLA models:\n"
)

print(
  objective3_model_comparison,
  n = Inf,
  width = Inf
)


# ============================================================
# FOCUSED COMPARISON:
# DOES RW2 IMPROVE THE IID COUNTY MODEL?
# ============================================================

objective3_iid_rw2_comparison <- tibble::tibble(
  model = c(
    "Fixed effects + IID county",
    "Fixed effects + RW2 + IID county"
  ),
  
  DIC = c(
    model_iid$dic$dic,
    model_rw2_iid$dic$dic
  ),
  
  effective_parameters_DIC = c(
    model_iid$dic$p.eff,
    model_rw2_iid$dic$p.eff
  ),
  
  WAIC = c(
    model_iid$waic$waic,
    model_rw2_iid$waic$waic
  ),
  
  effective_parameters_WAIC = c(
    model_iid$waic$p.eff,
    model_rw2_iid$waic$p.eff
  ),
  
  mean_negative_log_CPO = c(
    safe_mean_negative_log_cpo(
      model_iid
    ),
    
    safe_mean_negative_log_cpo(
      model_rw2_iid
    )
  ),
  
  failed_CPO_values = c(
    count_failed_cpo(
      model_iid
    ),
    
    count_failed_cpo(
      model_rw2_iid
    )
  )
) %>%
  
  dplyr::mutate(
    delta_DIC =
      DIC -
      min(
        DIC,
        na.rm = TRUE
      ),
    
    delta_WAIC =
      WAIC -
      min(
        WAIC,
        na.rm = TRUE
      )
  ) %>%
  
  dplyr::arrange(
    WAIC
  )


cat(
  "\nFocused comparison of IID county models with and without RW2:\n"
)

print(
  objective3_iid_rw2_comparison,
  n = Inf,
  width = Inf
)


# ============================================================
# SUMMARISE THE CONTRIBUTION OF EACH RANDOM EFFECT
# ============================================================

objective3_component_improvement <- tibble::tibble(
  comparison = c(
    "Add RW2 to fixed-effects model",
    "Add IID county to fixed-effects model",
    "Add IID county to RW2 model",
    "Add RW2 to IID county model"
  ),
  
  change_in_DIC = c(
    model_fixed$dic$dic -
      model_rw2$dic$dic,
    
    model_fixed$dic$dic -
      model_iid$dic$dic,
    
    model_rw2$dic$dic -
      model_rw2_iid$dic$dic,
    
    model_iid$dic$dic -
      model_rw2_iid$dic$dic
  ),
  
  change_in_WAIC = c(
    model_fixed$waic$waic -
      model_rw2$waic$waic,
    
    model_fixed$waic$waic -
      model_iid$waic$waic,
    
    model_rw2$waic$waic -
      model_rw2_iid$waic$waic,
    
    model_iid$waic$waic -
      model_rw2_iid$waic$waic
  ),
  
  change_in_mean_negative_log_CPO = c(
    safe_mean_negative_log_cpo(
      model_fixed
    ) -
      safe_mean_negative_log_cpo(
        model_rw2
      ),
    
    safe_mean_negative_log_cpo(
      model_fixed
    ) -
      safe_mean_negative_log_cpo(
        model_iid
      ),
    
    safe_mean_negative_log_cpo(
      model_rw2
    ) -
      safe_mean_negative_log_cpo(
        model_rw2_iid
      ),
    
    safe_mean_negative_log_cpo(
      model_iid
    ) -
      safe_mean_negative_log_cpo(
        model_rw2_iid
      )
  )
)


cat(
  "\nImprovement after adding temporal and county components:\n"
)

print(
  objective3_component_improvement,
  n = Inf,
  width = Inf
)


# ============================================================
# DISPLAY RESULTS FROM THE MOST COMPLETE MODEL
# ============================================================

cat(
  "\nFixed effects from the RW2 + IID county model:\n"
)

print(
  model_rw2_iid$summary.fixed,
  row.names = TRUE
)


cat(
  "\nHyperparameters from the RW2 + IID county model:\n"
)

print(
  model_rw2_iid$summary.hyperpar,
  row.names = TRUE
)


# ============================================================
# DISPLAY HYPERPARAMETERS FROM THE IID-ONLY MODEL
# ============================================================

cat(
  "\nHyperparameters from the IID county model without RW2:\n"
)

print(
  model_iid$summary.hyperpar,
  row.names = TRUE
)


# ============================================================
# SAVE THE FOUR FITTED MODELS
# ============================================================

saveRDS(
  model_fixed,
  file.path(
    model_folder,
    "objective3_model1_fixed_effects.rds"
  )
)


saveRDS(
  model_rw2,
  file.path(
    model_folder,
    "objective3_model2_rw2.rds"
  )
)


saveRDS(
  model_iid,
  file.path(
    model_folder,
    "objective3_model3_iid_county.rds"
  )
)


saveRDS(
  model_rw2_iid,
  file.path(
    model_folder,
    "objective3_model4_rw2_iid_county.rds"
  )
)


# ============================================================
# SAVE MODEL COMPARISON TABLES
# ============================================================

readr::write_csv(
  model_status,
  file.path(
    model_folder,
    "objective3_model_fitting_status.csv"
  )
)


readr::write_csv(
  objective3_model_comparison,
  file.path(
    model_folder,
    "objective3_four_model_comparison.csv"
  )
)


readr::write_csv(
  objective3_iid_rw2_comparison,
  file.path(
    model_folder,
    "objective3_iid_vs_rw2_iid_comparison.csv"
  )
)


readr::write_csv(
  objective3_component_improvement,
  file.path(
    model_folder,
    "objective3_random_effect_component_improvement.csv"
  )
)


# ============================================================
# SAVE IID-ONLY MODEL RESULTS
# ============================================================

readr::write_csv(
  tibble::rownames_to_column(
    as.data.frame(
      model_iid$summary.fixed
    ),
    var = "parameter"
  ),
  file.path(
    model_folder,
    "objective3_iid_county_fixed_effects.csv"
  )
)


readr::write_csv(
  tibble::rownames_to_column(
    as.data.frame(
      model_iid$summary.hyperpar
    ),
    var = "parameter"
  ),
  file.path(
    model_folder,
    "objective3_iid_county_hyperparameters.csv"
  )
)


# ============================================================
# SAVE RW2 + IID MODEL RESULTS
# ============================================================

readr::write_csv(
  tibble::rownames_to_column(
    as.data.frame(
      model_rw2_iid$summary.fixed
    ),
    var = "parameter"
  ),
  file.path(
    model_folder,
    "objective3_rw2_iid_fixed_effects.csv"
  )
)


readr::write_csv(
  tibble::rownames_to_column(
    as.data.frame(
      model_rw2_iid$summary.hyperpar
    ),
    var = "parameter"
  ),
  file.path(
    model_folder,
    "objective3_rw2_iid_hyperparameters.csv"
  )
)



# ============================================================
# PART H: EXTRACT AND PLOT TEMPORAL AND COUNTY RANDOM EFFECTS
# ============================================================


# ============================================================
# CREATE LOOKUP TABLE FOR THE 39 USABLE QUARTERS
# ============================================================

temporal_lookup <- objective3_data %>%
  dplyr::distinct(
    temporal_id,
    time_id,
    year,
    quarter
  ) %>%
  dplyr::arrange(
    temporal_id
  ) %>%
  dplyr::mutate(
    quarter_number = as.integer(
      as.character(quarter)
    ),
    
    period_label = paste0(
      year,
      " Q",
      quarter_number
    )
  )


# ============================================================
# EXTRACT RW2 TEMPORAL EFFECT
# ============================================================

rw2_temporal_effect <- model_rw2_iid$summary.random$temporal_id %>%
  as.data.frame() %>%
  tibble::as_tibble() %>%
  dplyr::rename(
    temporal_id = ID,
    temporal_mean = mean,
    temporal_sd = sd,
    temporal_lower = `0.025quant`,
    temporal_median = `0.5quant`,
    temporal_upper = `0.975quant`,
    temporal_mode = mode
  ) %>%
  dplyr::left_join(
    temporal_lookup,
    by = "temporal_id"
  ) %>%
  dplyr::arrange(
    temporal_id
  )


cat("\nRW2 temporal effect:\n")

print(
  rw2_temporal_effect,
  n = Inf,
  width = Inf
)


# ============================================================
# CHECK WHETHER TEMPORAL CREDIBLE INTERVALS EXCLUDE ZERO
# ============================================================

rw2_temporal_summary <- rw2_temporal_effect %>%
  dplyr::mutate(
    temporal_signal = dplyr::case_when(
      temporal_lower > 0 ~ "Above average",
      temporal_upper < 0 ~ "Below average",
      TRUE ~ "Credible interval includes zero"
    )
  ) %>%
  dplyr::count(
    temporal_signal,
    name = "number_of_quarters"
  )


cat("\nSummary of RW2 temporal intervals:\n")

print(
  rw2_temporal_summary,
  n = Inf
)


# ============================================================
# PLOT RW2 TEMPORAL EFFECT
# ============================================================

rw2_temporal_plot <- ggplot2::ggplot(
  rw2_temporal_effect,
  ggplot2::aes(
    x = temporal_id,
    y = temporal_mean
  )
) +
  
  ggplot2::geom_ribbon(
    ggplot2::aes(
      ymin = temporal_lower,
      ymax = temporal_upper
    ),
    alpha = 0.25
  ) +
  
  ggplot2::geom_line(
    linewidth = 0.8
  ) +
  
  ggplot2::geom_point(
    size = 1.4
  ) +
  
  ggplot2::geom_hline(
    yintercept = 0,
    linetype = "dashed",
    linewidth = 0.5
  ) +
  
  ggplot2::scale_x_continuous(
    breaks = rw2_temporal_effect$temporal_id[
      rw2_temporal_effect$quarter_number == 1
    ],
    
    labels = rw2_temporal_effect$year[
      rw2_temporal_effect$quarter_number == 1
    ]
  ) +
  
  ggplot2::labs(
    title = "Posterior RW2 temporal effect on malaria incidence",
    subtitle = "Adjusted for environmental, entomological and county-level effects",
    x = "Year",
    y = "Temporal effect on log-risk scale"
  ) +
  
  ggplot2::theme_minimal()


print(
  rw2_temporal_plot
)


# ============================================================
# CREATE COUNTY LOOKUP TABLE
# ============================================================

county_lookup <- objective3_data %>%
  dplyr::distinct(
    county_id,
    county
  ) %>%
  dplyr::mutate(
    county = as.character(county)
  ) %>%
  dplyr::arrange(
    county_id
  )


# ============================================================
# EXTRACT IID COUNTY RANDOM EFFECT
# ============================================================

iid_county_effect <- model_rw2_iid$summary.random$county_id %>%
  as.data.frame() %>%
  tibble::as_tibble() %>%
  dplyr::rename(
    county_id = ID,
    county_effect_mean = mean,
    county_effect_sd = sd,
    county_effect_lower = `0.025quant`,
    county_effect_median = `0.5quant`,
    county_effect_upper = `0.975quant`,
    county_effect_mode = mode
  ) %>%
  dplyr::left_join(
    county_lookup,
    by = "county_id"
  ) %>%
  dplyr::mutate(
    county_relative_risk = exp(
      county_effect_mean
    ),
    
    county_rr_lower = exp(
      county_effect_lower
    ),
    
    county_rr_upper = exp(
      county_effect_upper
    ),
    
    county_risk_group = dplyr::case_when(
      county_rr_lower > 1 ~ "Above average",
      county_rr_upper < 1 ~ "Below average",
      TRUE ~ "Credible interval includes 1"
    )
  ) %>%
  dplyr::arrange(
    county_relative_risk
  )


cat("\nIID county effects and posterior relative risks:\n")

print(
  iid_county_effect %>%
    dplyr::select(
      county,
      county_effect_mean,
      county_effect_lower,
      county_effect_upper,
      county_relative_risk,
      county_rr_lower,
      county_rr_upper,
      county_risk_group
    ),
  n = Inf,
  width = Inf
)


# ============================================================
# SUMMARISE COUNTY RISK GROUPS
# ============================================================

iid_county_risk_summary <- iid_county_effect %>%
  dplyr::count(
    county_risk_group,
    name = "number_of_counties"
  )


cat("\nSummary of county posterior risk groups:\n")

print(
  iid_county_risk_summary,
  n = Inf
)


# ============================================================
# PLOT IID COUNTY RELATIVE RISKS
# ============================================================

iid_county_plot <- ggplot2::ggplot(
  iid_county_effect,
  ggplot2::aes(
    x = stats::reorder(
      county,
      county_relative_risk
    ),
    y = county_relative_risk
  )
) +
  
  ggplot2::geom_errorbar(
    ggplot2::aes(
      ymin = county_rr_lower,
      ymax = county_rr_upper
    ),
    width = 0.2
  ) +
  
  ggplot2::geom_point(
    size = 2.3
  ) +
  
  ggplot2::geom_hline(
    yintercept = 1,
    linetype = "dashed",
    linewidth = 0.5
  ) +
  
  ggplot2::coord_flip() +
  
  ggplot2::labs(
    title = "Posterior county-level relative risks",
    subtitle = "IID county effects from the RW2 Bayesian negative binomial model",
    x = "County",
    y = "Posterior relative risk"
  ) +
  
  ggplot2::theme_minimal()


print(
  iid_county_plot
)


# ============================================================
# SAVE RANDOM-EFFECT RESULTS
# ============================================================

readr::write_csv(
  rw2_temporal_effect,
  file.path(
    model_folder,
    "objective3_rw2_temporal_effect.csv"
  )
)

readr::write_csv(
  rw2_temporal_summary,
  file.path(
    model_folder,
    "objective3_rw2_temporal_interval_summary.csv"
  )
)

readr::write_csv(
  iid_county_effect,
  file.path(
    model_folder,
    "objective3_iid_county_effects.csv"
  )
)

readr::write_csv(
  iid_county_risk_summary,
  file.path(
    model_folder,
    "objective3_iid_county_risk_summary.csv"
  )
)


# ============================================================
# SAVE RANDOM-EFFECT PLOTS
# ============================================================

ggplot2::ggsave(
  filename = file.path(
    plots_folder,
    "objective3_rw2_temporal_effect.png"
  ),
  plot = rw2_temporal_plot,
  width = 10,
  height = 6,
  dpi = 300
)

ggplot2::ggsave(
  filename = file.path(
    plots_folder,
    "objective3_iid_county_relative_risks.png"
  ),
  plot = iid_county_plot,
  width = 9,
  height = 7,
  dpi = 300
)


# ============================================================
# PART I: EVALUATE A 3-NEAREST-NEIGHBOUR BYM2 SPATIAL MODEL
# ============================================================

# This spatial model uses the same general neighbourhood
# definition used in the previous Moran's I analyses:
# each county is connected to its three geographically
# nearest selected counties.


# ============================================================
# ALIGN SPATIAL POLYGONS WITH THE MODEL COUNTY INDEX
# ============================================================

spatial_county_lookup <- objective3_data %>%
  dplyr::distinct(
    county_id,
    county
  ) %>%
  dplyr::mutate(
    county = as.character(county)
  ) %>%
  dplyr::arrange(
    county_id
  )


objective3_counties_model_order <- objective3_counties_sf %>%
  dplyr::left_join(
    spatial_county_lookup,
    by = "county"
  ) %>%
  dplyr::arrange(
    county_id
  )


if (
  any(
    is.na(
      objective3_counties_model_order$county_id
    )
  )
) {
  stop(
    "At least one spatial county could not be matched to county_id."
  )
}


if (
  !identical(
    objective3_counties_model_order$county,
    spatial_county_lookup$county
  )
) {
  stop(
    "The order of counties in the spatial data does not match the model county index."
  )
}


# ============================================================
# PROJECT COUNTY POLYGONS BEFORE CALCULATING DISTANCES
# ============================================================

# EPSG 3857 is used here only to calculate approximate
# distances between county representative points.

objective3_counties_projected <- sf::st_transform(
  objective3_counties_model_order,
  crs = 3857
)


county_points_projected <- sf::st_point_on_surface(
  objective3_counties_projected
)


county_coordinates <- sf::st_coordinates(
  county_points_projected
)


# ============================================================
# CREATE THE 3-NEAREST-NEIGHBOUR NETWORK
# ============================================================

knn3_object <- spdep::knearneigh(
  county_coordinates,
  k = 3
)


knn3_neighbours_directed <- spdep::knn2nb(
  knn3_object,
  row.names =
    objective3_counties_model_order$county
)


# Make the network symmetric.
# If county A selects county B as a neighbour,
# county B is also connected to county A.

knn3_neighbours <- spdep::make.sym.nb(
  knn3_neighbours_directed
)


# ============================================================
# CHECK THE 3-NN NEIGHBOUR NETWORK
# ============================================================

knn3_neighbour_summary <- tibble::tibble(
  county =
    objective3_counties_model_order$county,
  
  number_of_neighbours =
    spdep::card(
      knn3_neighbours
    ),
  
  neighbours = vapply(
    seq_along(
      knn3_neighbours
    ),
    
    function(i) {
      
      neighbour_ids <-
        knn3_neighbours[[i]]
      
      paste(
        objective3_counties_model_order$county[
          neighbour_ids
        ],
        collapse = "; "
      )
    },
    
    FUN.VALUE = character(1)
  )
)


cat("\nSymmetric 3-nearest-neighbour structure:\n")

print(
  knn3_neighbour_summary,
  n = Inf,
  width = Inf
)


# ============================================================
# CHECK ISOLATED COUNTIES AND CONNECTED COMPONENTS
# ============================================================

knn3_isolated_counties <- knn3_neighbour_summary %>%
  dplyr::filter(
    number_of_neighbours == 0
  )


knn3_components <- spdep::n.comp.nb(
  knn3_neighbours
)


cat("\nNumber of isolated counties in the 3-NN graph:\n")

print(
  nrow(
    knn3_isolated_counties
  )
)


cat("\nNumber of connected components in the 3-NN graph:\n")

print(
  knn3_components$nc
)


if (
  nrow(
    knn3_isolated_counties
  ) > 0
) {
  stop(
    "The 3-NN graph contains isolated counties."
  )
}


if (
  knn3_components$nc != 1
) {
  stop(
    "The 3-NN graph is not fully connected."
  )
}


# ============================================================
# CREATE SPATIAL INDEX FOR THE BYM2 MODEL
# ============================================================

# spatial_id must use the same county ordering as the INLA graph.

objective3_data <- objective3_data %>%
  dplyr::mutate(
    spatial_id = as.integer(
      county_id
    )
  )


# ============================================================
# WRITE THE 3-NN NETWORK AS AN INLA GRAPH FILE
# ============================================================

knn3_graph_file <- file.path(
  spatial_structure_folder,
  "objective3_knn3_inla_graph.adj"
)


spdep::nb2INLA(
  file = knn3_graph_file,
  nb = knn3_neighbours
)


# Read the graph back into INLA and check it.

knn3_inla_graph <- INLA::inla.read.graph(
  knn3_graph_file
)


cat("\nNumber of areas in the INLA spatial graph:\n")

print(
  knn3_inla_graph$n
)


if (
  knn3_inla_graph$n != 12
) {
  stop(
    "The INLA graph does not contain exactly 12 counties."
  )
}


# ============================================================
# FIT RW2 + BYM2 BAYESIAN NEGATIVE BINOMIAL MODEL
# ============================================================

formula_rw2_bym2_knn3 <- stats::as.formula(
  paste0(
    "malaria_cases ~ 1 + ",
    fixed_effect_formula,
    
    " + f(",
    "temporal_id, ",
    'model = "rw2", ',
    "constr = TRUE, ",
    "scale.model = TRUE",
    ")",
    
    " + f(",
    "spatial_id, ",
    'model = "bym2", ',
    "graph = knn3_graph_file, ",
    "constr = TRUE, ",
    "scale.model = TRUE",
    ")",
    
    " + offset(log_population_seeking_care)"
  )
)


model_rw2_bym2_knn3 <- INLA::inla(
  formula =
    formula_rw2_bym2_knn3,
  
  family = "nbinomial",
  
  data = objective3_data,
  
  control.compute = list(
    dic = TRUE,
    waic = TRUE,
    cpo = TRUE,
    config = TRUE
  ),
  
  control.predictor = list(
    compute = TRUE,
    link = 1
  ),
  
  control.fixed = list(
    mean = 0,
    prec = 0.001
  ),
  
  verbose = FALSE
)


# ============================================================
# CHECK WHETHER THE BYM2 MODEL FITTED
# ============================================================

cat("\nRW2 + 3-NN BYM2 model fitting status:\n")

print(
  model_rw2_bym2_knn3$ok
)


if (
  !isTRUE(
    model_rw2_bym2_knn3$ok
  )
) {
  stop(
    "The RW2 + 3-NN BYM2 model did not fit successfully."
  )
}


# ============================================================
# COMPARE IID COUNTY AND 3-NN BYM2 MODELS
# ============================================================

spatial_model_comparison <- tibble::tibble(
  model = c(
    "RW2 + IID county",
    "RW2 + 3-NN BYM2"
  ),
  
  county_structure = c(
    "Unstructured county effect",
    "Structured and unstructured spatial effect"
  ),
  
  DIC = c(
    model_rw2_iid$dic$dic,
    model_rw2_bym2_knn3$dic$dic
  ),
  
  effective_parameters_DIC = c(
    model_rw2_iid$dic$p.eff,
    model_rw2_bym2_knn3$dic$p.eff
  ),
  
  WAIC = c(
    model_rw2_iid$waic$waic,
    model_rw2_bym2_knn3$waic$waic
  ),
  
  effective_parameters_WAIC = c(
    model_rw2_iid$waic$p.eff,
    model_rw2_bym2_knn3$waic$p.eff
  ),
  
  mean_negative_log_CPO = c(
    safe_mean_negative_log_cpo(
      model_rw2_iid
    ),
    
    safe_mean_negative_log_cpo(
      model_rw2_bym2_knn3
    )
  ),
  
  failed_CPO_values = c(
    sum(
      model_rw2_iid$cpo$failure > 0,
      na.rm = TRUE
    ),
    
    sum(
      model_rw2_bym2_knn3$cpo$failure > 0,
      na.rm = TRUE
    )
  )
) %>%
  dplyr::arrange(
    WAIC
  )


cat("\nComparison of IID and 3-NN BYM2 models:\n")

print(
  spatial_model_comparison,
  n = Inf,
  width = Inf
)


# ============================================================
# DISPLAY BYM2 HYPERPARAMETERS
# ============================================================

cat("\nHyperparameters from the RW2 + 3-NN BYM2 model:\n")

print(
  model_rw2_bym2_knn3$summary.hyperpar,
  row.names = TRUE
)


# ============================================================
# CREATE A 3-NN ADJACENCY MAP
# ============================================================

knn3_links <- purrr::map_dfr(
  seq_along(
    knn3_neighbours
  ),
  
  function(i) {
    
    neighbour_ids <-
      knn3_neighbours[[i]]
    
    neighbour_ids <-
      neighbour_ids[
        neighbour_ids > i
      ]
    
    if (
      length(
        neighbour_ids
      ) == 0
    ) {
      return(
        tibble::tibble()
      )
    }
    
    tibble::tibble(
      x =
        county_coordinates[i, 1],
      
      y =
        county_coordinates[i, 2],
      
      xend =
        county_coordinates[
          neighbour_ids,
          1
        ],
      
      yend =
        county_coordinates[
          neighbour_ids,
          2
        ]
    )
  }
)


knn3_adjacency_plot <- ggplot2::ggplot() +
  
  ggplot2::geom_sf(
    data =
      objective3_counties_projected,
    fill = "white",
    linewidth = 0.4
  ) +
  
  ggplot2::geom_segment(
    data = knn3_links,
    ggplot2::aes(
      x = x,
      y = y,
      xend = xend,
      yend = yend
    ),
    linewidth = 0.5
  ) +
  
  ggplot2::geom_sf(
    data =
      county_points_projected,
    size = 1.8
  ) +
  
  ggplot2::geom_sf_text(
    data =
      county_points_projected,
    ggplot2::aes(
      label = county
    ),
    size = 2.7
  ) +
  
  ggplot2::labs(
    title =
      "Symmetric 3-nearest-neighbour network",
    
    subtitle =
      "Spatial graph used for the Objective 3 BYM2 sensitivity model"
  ) +
  
  ggplot2::theme_minimal()


print(
  knn3_adjacency_plot
)


# ============================================================
# SAVE 3-NN SPATIAL MODEL RESULTS
# ============================================================

readr::write_csv(
  knn3_neighbour_summary,
  file.path(
    spatial_structure_folder,
    "knn3_neighbour_summary.csv"
  )
)

readr::write_csv(
  spatial_model_comparison,
  file.path(
    model_folder,
    "objective3_iid_vs_knn3_bym2_comparison.csv"
  )
)

readr::write_csv(
  tibble::rownames_to_column(
    as.data.frame(
      model_rw2_bym2_knn3$summary.hyperpar
    ),
    var = "parameter"
  ),
  file.path(
    model_folder,
    "objective3_knn3_bym2_hyperparameters.csv"
  )
)

saveRDS(
  knn3_neighbours,
  file.path(
    spatial_structure_folder,
    "objective3_knn3_neighbours.rds"
  )
)

saveRDS(
  model_rw2_bym2_knn3,
  file.path(
    model_folder,
    "objective3_rw2_knn3_bym2_model.rds"
  )
)

ggplot2::ggsave(
  filename = file.path(
    spatial_structure_folder,
    "objective3_knn3_adjacency_map.png"
  ),
  plot = knn3_adjacency_plot,
  width = 10,
  height = 8,
  dpi = 300
)


# ============================================================
# PART J: EVALUATE TYPE I COUNTY-TIME INTERACTION
# ============================================================

# A Type I space-time interaction is an independent random
# effect for every county-quarter combination.
#
# It captures unusual malaria risk in a particular county
# during a particular quarter that is not explained by:
# environmental and entomological covariates,
# the overall RW2 temporal trend,
# or the persistent IID county effect.


# ============================================================
# CREATE COUNTY-TIME INTERACTION INDEX
# ============================================================

objective3_data <- objective3_data %>%
  dplyr::mutate(
    interaction_id = as.integer(
      interaction(
        county_id,
        temporal_id,
        drop = TRUE
      )
    )
  )


# ============================================================
# CHECK THE INTERACTION INDEX
# ============================================================

objective3_interaction_check <- objective3_data %>%
  dplyr::summarise(
    rows = dplyr::n(),
    
    unique_interactions = dplyr::n_distinct(
      interaction_id
    ),
    
    minimum_interaction_id = min(
      interaction_id,
      na.rm = TRUE
    ),
    
    maximum_interaction_id = max(
      interaction_id,
      na.rm = TRUE
    ),
    
    missing_interaction_id = sum(
      is.na(interaction_id)
    )
  )


cat("\nCounty-time interaction index check:\n")

print(
  objective3_interaction_check,
  width = Inf
)


if (
  objective3_interaction_check$unique_interactions !=
  nrow(objective3_data)
) {
  stop(
    "The county-time interaction index is not unique for every row."
  )
}


# ============================================================
# FIT RW2 + IID COUNTY + TYPE I INTERACTION MODEL
# ============================================================

formula_rw2_iid_interaction <- stats::as.formula(
  paste0(
    "malaria_cases ~ 1 + ",
    fixed_effect_formula,
    
    " + f(",
    "temporal_id, ",
    'model = "rw2", ',
    "constr = TRUE, ",
    "scale.model = TRUE",
    ")",
    
    " + f(",
    "county_id, ",
    'model = "iid"',
    ")",
    
    " + f(",
    "interaction_id, ",
    'model = "iid"',
    ")",
    
    " + offset(log_population_seeking_care)"
  )
)


model_rw2_iid_interaction <- INLA::inla(
  formula = formula_rw2_iid_interaction,
  
  family = "nbinomial",
  
  data = objective3_data,
  
  control.compute = list(
    dic = TRUE,
    waic = TRUE,
    cpo = TRUE,
    config = TRUE
  ),
  
  control.predictor = list(
    compute = TRUE,
    link = 1
  ),
  
  control.fixed = list(
    mean = 0,
    prec = 0.001
  ),
  
  verbose = FALSE
)


# ============================================================
# CHECK WHETHER THE INTERACTION MODEL FITTED
# ============================================================

cat("\nRW2 + IID county + Type I interaction status:\n")

print(
  model_rw2_iid_interaction$ok
)


if (
  !isTRUE(
    model_rw2_iid_interaction$ok
  )
) {
  stop(
    "The Type I interaction model did not fit successfully."
  )
}


# ============================================================
# COMPARE FINAL CANDIDATE MODELS
# ============================================================

objective3_final_model_comparison <- tibble::tibble(
  model = c(
    "RW2 + IID county",
    "RW2 + 3-NN BYM2",
    "RW2 + IID county + Type I interaction"
  ),
  
  DIC = c(
    model_rw2_iid$dic$dic,
    model_rw2_bym2_knn3$dic$dic,
    model_rw2_iid_interaction$dic$dic
  ),
  
  effective_parameters_DIC = c(
    model_rw2_iid$dic$p.eff,
    model_rw2_bym2_knn3$dic$p.eff,
    model_rw2_iid_interaction$dic$p.eff
  ),
  
  WAIC = c(
    model_rw2_iid$waic$waic,
    model_rw2_bym2_knn3$waic$waic,
    model_rw2_iid_interaction$waic$waic
  ),
  
  effective_parameters_WAIC = c(
    model_rw2_iid$waic$p.eff,
    model_rw2_bym2_knn3$waic$p.eff,
    model_rw2_iid_interaction$waic$p.eff
  ),
  
  mean_negative_log_CPO = c(
    safe_mean_negative_log_cpo(
      model_rw2_iid
    ),
    
    safe_mean_negative_log_cpo(
      model_rw2_bym2_knn3
    ),
    
    safe_mean_negative_log_cpo(
      model_rw2_iid_interaction
    )
  ),
  
  failed_CPO_values = c(
    sum(
      model_rw2_iid$cpo$failure > 0,
      na.rm = TRUE
    ),
    
    sum(
      model_rw2_bym2_knn3$cpo$failure > 0,
      na.rm = TRUE
    ),
    
    sum(
      model_rw2_iid_interaction$cpo$failure > 0,
      na.rm = TRUE
    )
  )
) %>%
  dplyr::arrange(
    WAIC
  )


cat("\nFinal Objective 3 model comparison:\n")

print(
  objective3_final_model_comparison,
  n = Inf,
  width = Inf
)


# ============================================================
# DISPLAY INTERACTION-MODEL HYPERPARAMETERS
# ============================================================

cat("\nHyperparameters from the Type I interaction model:\n")

print(
  model_rw2_iid_interaction$summary.hyperpar,
  row.names = TRUE
)


# ============================================================
# SAVE INTERACTION MODEL AND COMPARISON
# ============================================================

saveRDS(
  model_rw2_iid_interaction,
  file.path(
    model_folder,
    "objective3_rw2_iid_type1_interaction_model.rds"
  )
)

readr::write_csv(
  objective3_interaction_check,
  file.path(
    data_checks_folder,
    "objective3_interaction_index_check.csv"
  )
)

readr::write_csv(
  objective3_final_model_comparison,
  file.path(
    model_folder,
    "objective3_final_candidate_model_comparison.csv"
  )
)

readr::write_csv(
  tibble::rownames_to_column(
    as.data.frame(
      model_rw2_iid_interaction$summary.hyperpar
    ),
    var = "parameter"
  ),
  file.path(
    model_folder,
    "objective3_type1_interaction_hyperparameters.csv"
  )
)



# ============================================================
# RECORD FINAL OBJECTIVE 3 MODEL DECISION
# ============================================================

objective3_model_decision <- tibble::tibble(
  selected_model =
    "Bayesian negative binomial model with RW2 time and IID county effects",
  
  selected_object =
    "model_rw2_iid",
  
  reason = paste(
    "The model showed substantially better fit than fixed-effects",
    "and RW2-only alternatives. The 3-NN BYM2 model produced no",
    "material improvement in DIC, WAIC or CPO, while the Type I",
    "interaction model had approximately 374 effective parameters",
    "and poorer mean negative log-CPO, indicating overfitting."
  ),
  
  spatial_conclusion =
    "Structured spatial dependence did not improve the model beyond IID county heterogeneity.",
  
  interaction_conclusion =
    "The Type I county-quarter interaction was not retained because of over-parameterisation and poorer predictive performance."
)

print(
  objective3_model_decision,
  width = Inf
)

readr::write_csv(
  objective3_model_decision,
  file.path(
    model_folder,
    "objective3_final_model_decision.csv"
  )
)


# ============================================================
# PART K: POSTERIOR RELATIVE RISKS FROM THE SELECTED MODEL
# ============================================================

# Define the final selected Objective 3 model

selected_objective3_model <- model_rw2_iid


# ============================================================
# 1. CONFIRM THAT THE SELECTED MODEL IS AVAILABLE
# ============================================================

if (
  !isTRUE(
    selected_objective3_model$ok
  )
) {
  stop(
    "The selected Objective 3 model did not fit successfully."
  )
}


# ============================================================
# 2. EXTRACT POSTERIOR FIXED-EFFECT SUMMARIES
# ============================================================

objective3_fixed_posterior <-
  selected_objective3_model$summary.fixed %>%
  as.data.frame() %>%
  tibble::rownames_to_column(
    var = "term"
  )


# ============================================================
# 3. KEEP ONLY DIRECTLY INTERPRETABLE PREDICTORS
# ============================================================

objective3_forest_data <-
  objective3_fixed_posterior %>%
  
  dplyr::filter(
    term %in% c(
      "humidity_lag1",
      "dominant_landcoverCropland",
      "dominant_landcoverShrub/Savanna",
      "log1p_female_anopheles_completed"
    )
  ) %>%
  
  dplyr::mutate(
    
    # Posterior median relative risk
    
    posterior_RR =
      exp(`0.5quant`),
    
    # 95% posterior credible interval
    
    posterior_RR_lower =
      exp(`0.025quant`),
    
    posterior_RR_upper =
      exp(`0.975quant`),
    
    # Short labels for clean thesis figure
    
    predictor =
      dplyr::case_when(
        
        term == "humidity_lag1" ~
          "Relative humidity",
        
        term == "dominant_landcoverCropland" ~
          "Cropland vs grassland",
        
        term == "dominant_landcoverShrub/Savanna" ~
          "Shrub/savanna vs grassland",
        
        term ==
          "log1p_female_anopheles_completed" ~
          "Female Anopheles abundance",
        
        TRUE ~ term
      )
  )


# ============================================================
# 4. CHECK AND SET ORDER OF PREDICTORS
# ============================================================

if (
  nrow(objective3_forest_data) != 4
) {
  stop(
    paste(
      "Expected 4 predictors in the posterior forest plot,",
      "but found",
      nrow(objective3_forest_data)
    )
  )
}


objective3_forest_data <-
  objective3_forest_data %>%
  
  dplyr::mutate(
    
    predictor =
      factor(
        predictor,
        
        levels =
          rev(
            c(
              "Relative humidity",
              "Cropland vs grassland",
              "Shrub/savanna vs grassland",
              "Female Anopheles abundance"
            )
          )
      )
  )


# ============================================================
# 5. DISPLAY THE FOREST-PLOT VALUES
# ============================================================

cat(
  "\n============================================================\n"
)

cat(
  "POSTERIOR RELATIVE RISKS FROM SELECTED OBJECTIVE 3 MODEL\n"
)

cat(
  "============================================================\n"
)


objective3_forest_results <-
  objective3_forest_data %>%
  dplyr::select(
    predictor,
    posterior_RR,
    posterior_RR_lower,
    posterior_RR_upper
  )


print(
  objective3_forest_results
)


# ============================================================
# 6. CREATE FOREST PLOT
# ============================================================

objective3_posterior_forest_plot <-
  ggplot2::ggplot(
    objective3_forest_data,
    
    ggplot2::aes(
      x = posterior_RR,
      y = predictor
    )
  ) +
  
  # 95% credible intervals with end-caps
  
  ggplot2::geom_errorbar(
    ggplot2::aes(
      xmin = posterior_RR_lower,
      xmax = posterior_RR_upper
    ),
    orientation = "y",
    width = 0.18,
    linewidth = 0.8
  ) +
  
  # Posterior median relative-risk estimates
  
  ggplot2::geom_point(
    size = 3
  ) +
  
  # Reference line corresponding to RR = 1
  
  ggplot2::geom_vline(
    xintercept = 1,
    linetype = "dashed",
    linewidth = 0.6
  ) +
  
  ggplot2::labs(
    x = "Posterior relative risk (95% credible interval)",
    y = NULL
  ) +
  
  ggplot2::theme_minimal(
    base_size = 12
  ) +
  
  ggplot2::theme(
    
    panel.grid.major.y =
      ggplot2::element_blank(),
    
    panel.grid.minor =
      ggplot2::element_blank(),
    
    axis.text.y =
      ggplot2::element_text(
        size = 11
      ),
    
    axis.text.x =
      ggplot2::element_text(
        size = 10
      ),
    
    axis.title.x =
      ggplot2::element_text(
        size = 11
      ),
    
    plot.margin =
      ggplot2::margin(
        t = 10,
        r = 15,
        b = 10,
        l = 10
      )
  )


# ============================================================
# 7. DISPLAY FOREST PLOT
# ============================================================

print(
  objective3_posterior_forest_plot
)


# ============================================================
# 8. SAVE POSTERIOR RELATIVE-RISK DATA
# ============================================================

readr::write_csv(
  
  objective3_forest_data %>%
    
    dplyr::select(
      term,
      predictor,
      `0.5quant`,
      `0.025quant`,
      `0.975quant`,
      posterior_RR,
      posterior_RR_lower,
      posterior_RR_upper
    ),
  
  file.path(
    model_folder,
    "objective3_selected_model_posterior_relative_risks.csv"
  )
)


# ============================================================
# 9. SAVE FOREST PLOT
# ============================================================

ggplot2::ggsave(
  
  filename =
    file.path(
      plots_folder,
      "objective3_posterior_relative_risks_forest_plot.png"
    ),
  
  plot =
    objective3_posterior_forest_plot,
  
  width = 8,
  height = 4.8,
  dpi = 300
)


# ============================================================
# 10. CONFIRM SAVED OUTPUTS
# ============================================================

cat(
  "\nPosterior RR table saved:",
  
  file.exists(
    file.path(
      model_folder,
      "objective3_selected_model_posterior_relative_risks.csv"
    )
  ),
  
  "\n"
)


cat(
  "Posterior forest plot saved:",
  
  file.exists(
    file.path(
      plots_folder,
      "objective3_posterior_relative_risks_forest_plot.png"
    )
  ),
  
  "\n"
)





# ============================================================
# PART Ki: DIAGNOSTICS FOR THE SELECTED OBJECTIVE 3 MODEL
# ============================================================

# Selected final model:
# Bayesian Negative Binomial model with:
# - environmental and entomological covariates
# - RW2 temporal effect
# - IID county effect

selected_objective3_model <- model_rw2_iid


# ============================================================
# CONFIRM THAT THE SELECTED MODEL FITTED SUCCESSFULLY
# ============================================================

cat("\nSelected Objective 3 model fitting status:\n")

print(
  selected_objective3_model$ok
)


if (
  !isTRUE(
    selected_objective3_model$ok
  )
) {
  stop(
    "The selected Objective 3 model did not fit successfully."
  )
}


# ============================================================
# EXTRACT FITTED VALUES
# ============================================================

selected_model_fitted <- selected_objective3_model$summary.fitted.values %>%
  as.data.frame() %>%
  tibble::as_tibble() %>%
  dplyr::transmute(
    fitted_mean = mean,
    fitted_sd = sd,
    fitted_lower = `0.025quant`,
    fitted_median = `0.5quant`,
    fitted_upper = `0.975quant`
  )


if (
  nrow(selected_model_fitted) !=
  nrow(objective3_data)
) {
  stop(
    "The number of fitted values does not match the model dataset."
  )
}


# ============================================================
# CREATE DIAGNOSTIC DATASET
# ============================================================

objective3_diagnostics <- objective3_data %>%
  dplyr::select(
    county,
    year,
    quarter,
    temporal_id,
    malaria_cases,
    population_seeking_care,
    log_population_seeking_care
  ) %>%
  
  dplyr::bind_cols(
    selected_model_fitted
  ) %>%
  
  dplyr::mutate(
    raw_residual =
      malaria_cases - fitted_mean,
    
    absolute_error =
      abs(raw_residual),
    
    squared_error =
      raw_residual^2,
    
    fitted_incidence_per_1000 =
      fitted_mean / population_seeking_care * 1000,
    
    observed_incidence_per_1000 =
      malaria_cases / population_seeking_care * 1000
  )


# ============================================================
# ADD CPO AND PIT VALUES
# ============================================================

objective3_diagnostics <- objective3_diagnostics %>%
  dplyr::mutate(
    CPO =
      selected_objective3_model$cpo$cpo,
    
    PIT =
      selected_objective3_model$cpo$pit,
    
    CPO_failure =
      selected_objective3_model$cpo$failure,
    
    negative_log_CPO =
      dplyr::if_else(
        is.finite(CPO) & CPO > 0,
        -log(CPO),
        NA_real_
      )
  )


# ============================================================
# CALCULATE OVERALL PREDICTION METRICS
# ============================================================

objective3_prediction_metrics <- objective3_diagnostics %>%
  dplyr::summarise(
    observations =
      dplyr::n(),
    
    observed_total_cases =
      sum(
        malaria_cases,
        na.rm = TRUE
      ),
    
    fitted_total_cases =
      sum(
        fitted_mean,
        na.rm = TRUE
      ),
    
    mean_observed_cases =
      mean(
        malaria_cases,
        na.rm = TRUE
      ),
    
    mean_fitted_cases =
      mean(
        fitted_mean,
        na.rm = TRUE
      ),
    
    MAE =
      mean(
        absolute_error,
        na.rm = TRUE
      ),
    
    RMSE =
      sqrt(
        mean(
          squared_error,
          na.rm = TRUE
        )
      ),
    
    mean_negative_log_CPO =
      mean(
        negative_log_CPO,
        na.rm = TRUE
      ),
    
    failed_CPO_values =
      sum(
        CPO_failure > 0,
        na.rm = TRUE
      ),
    
    missing_CPO_values =
      sum(
        is.na(CPO)
      ),
    
    missing_PIT_values =
      sum(
        is.na(PIT)
      )
  )


cat("\nSelected model prediction metrics:\n")

print(
  objective3_prediction_metrics,
  width = Inf
)


# ============================================================
# CALCULATE COUNTY-SPECIFIC PREDICTION METRICS
# ============================================================

objective3_county_prediction_metrics <- objective3_diagnostics %>%
  dplyr::group_by(
    county
  ) %>%
  
  dplyr::summarise(
    quarters =
      dplyr::n(),
    
    observed_cases =
      sum(
        malaria_cases,
        na.rm = TRUE
      ),
    
    fitted_cases =
      sum(
        fitted_mean,
        na.rm = TRUE
      ),
    
    MAE =
      mean(
        absolute_error,
        na.rm = TRUE
      ),
    
    RMSE =
      sqrt(
        mean(
          squared_error,
          na.rm = TRUE
        )
      ),
    
    mean_negative_log_CPO =
      mean(
        negative_log_CPO,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  
  dplyr::arrange(
    dplyr::desc(
      RMSE
    )
  )


cat("\nCounty-specific prediction metrics:\n")

print(
  objective3_county_prediction_metrics,
  n = Inf,
  width = Inf
)


# ============================================================
# IDENTIFY OBSERVATIONS WITH THE LARGEST ABSOLUTE ERRORS
# ============================================================

objective3_largest_errors <- objective3_diagnostics %>%
  dplyr::arrange(
    dplyr::desc(
      absolute_error
    )
  ) %>%
  
  dplyr::select(
    county,
    year,
    quarter,
    malaria_cases,
    fitted_mean,
    fitted_lower,
    fitted_upper,
    raw_residual,
    absolute_error,
    CPO,
    PIT
  ) %>%
  
  dplyr::slice_head(
    n = 20
  )


cat("\nTwenty observations with the largest prediction errors:\n")

print(
  objective3_largest_errors,
  n = Inf,
  width = Inf
)


# ============================================================
# CHECK APPROXIMATE 95% FITTED-MEAN INTERVAL COVERAGE
# ============================================================

objective3_interval_coverage <- objective3_diagnostics %>%
  dplyr::mutate(
    within_fitted_interval =
      malaria_cases >= fitted_lower &
      malaria_cases <= fitted_upper
  ) %>%
  
  dplyr::summarise(
    observations =
      dplyr::n(),
    
    observations_within_interval =
      sum(
        within_fitted_interval,
        na.rm = TRUE
      ),
    
    fitted_mean_interval_coverage_percent =
      100 * mean(
        within_fitted_interval,
        na.rm = TRUE
      )
  )


cat("\nApproximate fitted-interval coverage:\n")

print(
  objective3_interval_coverage,
  width = Inf
)


# ============================================================
# PIT SUMMARY
# ============================================================

objective3_pit_summary <- objective3_diagnostics %>%
  dplyr::summarise(
    valid_PIT_values =
      sum(
        is.finite(PIT)
      ),
    
    mean_PIT =
      mean(
        PIT,
        na.rm = TRUE
      ),
    
    median_PIT =
      stats::median(
        PIT,
        na.rm = TRUE
      ),
    
    PIT_below_0_05 =
      sum(
        PIT < 0.05,
        na.rm = TRUE
      ),
    
    PIT_above_0_95 =
      sum(
        PIT > 0.95,
        na.rm = TRUE
      ),
    
    extreme_PIT_values =
      sum(
        PIT < 0.05 |
          PIT > 0.95,
        na.rm = TRUE
      )
  )


cat("\nPIT diagnostic summary:\n")

print(
  objective3_pit_summary,
  width = Inf
)


# ============================================================
# PLOT 1: OBSERVED VERSUS FITTED CASES
# ============================================================

objective3_observed_fitted_plot <- ggplot2::ggplot(
  objective3_diagnostics,
  ggplot2::aes(
    x = fitted_mean,
    y = malaria_cases
  )
) +
  
  ggplot2::geom_point(
    alpha = 0.55,
    size = 1.7
  ) +
  
  ggplot2::geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    linewidth = 0.7
  ) +
  
  ggplot2::labs(
    title = "Observed versus fitted malaria cases",
    subtitle = "Selected RW2 and IID county Bayesian negative binomial model",
    x = "Posterior mean fitted cases",
    y = "Observed malaria cases"
  ) +
  
  ggplot2::theme_minimal()


print(
  objective3_observed_fitted_plot
)


# ============================================================
# PLOT 2: RESIDUALS VERSUS FITTED VALUES
# ============================================================

objective3_residual_plot <- ggplot2::ggplot(
  objective3_diagnostics,
  ggplot2::aes(
    x = fitted_mean,
    y = raw_residual
  )
) +
  
  ggplot2::geom_point(
    alpha = 0.55,
    size = 1.7
  ) +
  
  ggplot2::geom_hline(
    yintercept = 0,
    linetype = "dashed",
    linewidth = 0.7
  ) +
  
  ggplot2::geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = FALSE,
    linewidth = 0.8
  ) +
  
  ggplot2::labs(
    title = "Residuals versus fitted malaria cases",
    subtitle = "Residuals should be distributed around zero without a strong pattern",
    x = "Posterior mean fitted cases",
    y = "Observed minus fitted cases"
  ) +
  
  ggplot2::theme_minimal()


print(
  objective3_residual_plot
)


# ============================================================
# PLOT 3: PIT HISTOGRAM
# ============================================================

objective3_pit_plot <- ggplot2::ggplot(
  objective3_diagnostics %>%
    dplyr::filter(
      is.finite(PIT)
    ),
  ggplot2::aes(
    x = PIT
  )
) +
  
  ggplot2::geom_histogram(
    bins = 10,
    boundary = 0
  ) +
  
  ggplot2::scale_x_continuous(
    limits = c(
      0,
      1
    ),
    breaks = seq(
      0,
      1,
      by = 0.1
    )
  ) +
  
  ggplot2::labs(
    title = "PIT distribution for the selected model",
    subtitle = "A reasonably even distribution supports predictive calibration",
    x = "Probability integral transform",
    y = "Number of county-quarter observations"
  ) +
  
  ggplot2::theme_minimal()


print(
  objective3_pit_plot
)


# ============================================================
# PLOT 4: OBSERVED AND FITTED CASES OVER TIME
# ============================================================

objective3_time_prediction_data <- objective3_diagnostics %>%
  dplyr::group_by(
    temporal_id,
    year,
    quarter
  ) %>%
  
  dplyr::summarise(
    observed_cases =
      sum(
        malaria_cases,
        na.rm = TRUE
      ),
    
    fitted_cases =
      sum(
        fitted_mean,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  
  tidyr::pivot_longer(
    cols = c(
      observed_cases,
      fitted_cases
    ),
    
    names_to = "series",
    values_to = "cases"
  ) %>%
  
  dplyr::mutate(
    series = dplyr::recode(
      series,
      observed_cases = "Observed",
      fitted_cases = "Fitted"
    )
  )


objective3_time_prediction_plot <- ggplot2::ggplot(
  objective3_time_prediction_data,
  ggplot2::aes(
    x = temporal_id,
    y = cases,
    linetype = series
  )
) +
  
  ggplot2::geom_line(
    linewidth = 0.9
  ) +
  
  ggplot2::geom_point(
    size = 1.3
  ) +
  
  ggplot2::scale_x_continuous(
    breaks =
      rw2_temporal_effect$temporal_id[
        rw2_temporal_effect$quarter_number == 1
      ],
    
    labels =
      rw2_temporal_effect$year[
        rw2_temporal_effect$quarter_number == 1
      ]
  ) +
  
  ggplot2::labs(
    title = "Observed and fitted malaria cases over time",
    subtitle = "Cases summed across the 12 study counties",
    x = "Year",
    y = "Quarterly malaria cases",
    linetype = NULL
  ) +
  
  ggplot2::theme_minimal()


print(
  objective3_time_prediction_plot
)


# ============================================================
# SAVE DIAGNOSTIC TABLES
# ============================================================

readr::write_csv(
  objective3_diagnostics,
  file.path(
    model_folder,
    "objective3_selected_model_diagnostics.csv"
  )
)

readr::write_csv(
  objective3_prediction_metrics,
  file.path(
    model_folder,
    "objective3_selected_model_prediction_metrics.csv"
  )
)

readr::write_csv(
  objective3_county_prediction_metrics,
  file.path(
    model_folder,
    "objective3_selected_model_county_metrics.csv"
  )
)

readr::write_csv(
  objective3_largest_errors,
  file.path(
    model_folder,
    "objective3_selected_model_largest_errors.csv"
  )
)

readr::write_csv(
  objective3_interval_coverage,
  file.path(
    model_folder,
    "objective3_selected_model_interval_coverage.csv"
  )
)

readr::write_csv(
  objective3_pit_summary,
  file.path(
    model_folder,
    "objective3_selected_model_pit_summary.csv"
  )
)


# ============================================================
# SAVE DIAGNOSTIC PLOTS
# ============================================================

ggplot2::ggsave(
  filename = file.path(
    plots_folder,
    "objective3_observed_vs_fitted_cases.png"
  ),
  plot = objective3_observed_fitted_plot,
  width = 8,
  height = 6,
  dpi = 300
)

ggplot2::ggsave(
  filename = file.path(
    plots_folder,
    "objective3_residuals_vs_fitted.png"
  ),
  plot = objective3_residual_plot,
  width = 8,
  height = 6,
  dpi = 300
)

ggplot2::ggsave(
  filename = file.path(
    plots_folder,
    "objective3_pit_histogram.png"
  ),
  plot = objective3_pit_plot,
  width = 8,
  height = 6,
  dpi = 300
)

ggplot2::ggsave(
  filename = file.path(
    plots_folder,
    "objective3_observed_and_fitted_over_time.png"
  ),
  plot = objective3_time_prediction_plot,
  width = 10,
  height = 6,
  dpi = 300
)


# ============================================================
# PART L: FINAL MODEL DECISION AND RESIDUAL
# SPATIAL AUTOCORRELATION
# ============================================================


# ============================================================
# 1. FORMALLY RECORD THE FINAL MODEL DECISION
# ============================================================

# The RW2 + IID county model was selected because:
#
# 1. It had the lowest WAIC and DIC among the four progressive
#    models fitted in Part G.
#
# 2. Adding RW2 to the IID county model reduced:
#       DIC by approximately 32.2
#       WAIC by approximately 30.9
#
# 3. Mean negative log-CPO improved from approximately:
#       9.75 to 9.72
#
# 4. The BYM2 model did not materially improve model fit.
#
# 5. The Type I interaction model had excessive complexity
#    and poorer CPO predictive performance.


selected_objective3_model <-
  model_rw2_iid


objective3_final_model_decision <-
  tibble::tibble(
    selected_model =
      "Bayesian negative binomial model with RW2 time and IID county effects",
    
    selected_model_object =
      "model_rw2_iid",
    
    observations =
      nrow(
        objective3_data
      ),
    
    counties =
      dplyr::n_distinct(
        objective3_data$county
      ),
    
    usable_quarters =
      dplyr::n_distinct(
        objective3_data$temporal_id
      ),
    
    DIC =
      selected_objective3_model$
      dic$
      dic,
    
    WAIC =
      selected_objective3_model$
      waic$
      waic,
    
    effective_parameters_WAIC =
      selected_objective3_model$
      waic$
      p.eff,
    
    mean_negative_log_CPO =
      safe_mean_negative_log_cpo(
        selected_objective3_model
      ),
    
    failed_CPO_values =
      count_failed_cpo(
        selected_objective3_model
      ),
    
    selection_reason =
      paste(
        "The combined RW2 and IID county model had the lowest",
        "DIC and WAIC among the four progressive models.",
        "Adding RW2 to the IID county model reduced WAIC by",
        "approximately 30.9 and improved mean negative log-CPO.",
        "The BYM2 model provided no material improvement, while",
        "the Type I interaction model was over-parameterised and",
        "had poorer predictive performance."
      )
  )


cat(
  "\nFinal Objective 3 model decision:\n"
)

print(
  objective3_final_model_decision,
  width = Inf
)


readr::write_csv(
  objective3_final_model_decision,
  file.path(
    model_folder,
    "objective3_final_model_decision.csv"
  )
)


# ============================================================
# 2. CREATE PEARSON-TYPE RESIDUALS
# ============================================================

# The selected model uses the Negative Binomial distribution.
#
# For the INLA nbinomial parameterisation used here:
#
# Variance =
# fitted mean + fitted mean^2 / size
#
# Pearson-type residual =
# observed minus fitted
# divided by the square root of the fitted variance.


# Robustly identify the Negative Binomial size parameter.
# This avoids depending on one exact INLA row-name wording.

negative_binomial_size_row <- grep(
  pattern = "size.*nbinomial",
  x = rownames(
    selected_objective3_model$
      summary.hyperpar
  ),
  ignore.case = TRUE,
  value = TRUE
)


if (
  length(negative_binomial_size_row) != 1
) {
  
  stop(
    paste(
      "Expected exactly one Negative Binomial size parameter,",
      "but found",
      length(negative_binomial_size_row)
    )
  )
}


negative_binomial_size <-
  selected_objective3_model$
  summary.hyperpar[
    negative_binomial_size_row,
    "mean"
  ]


cat(
  "\nNegative Binomial hyperparameter row identified:\n"
)

print(
  negative_binomial_size_row
)


cat(
  "\nPosterior mean Negative Binomial size parameter:\n"
)

print(
  negative_binomial_size
)


if (
  !is.finite(negative_binomial_size) ||
  negative_binomial_size <= 0
) {
  
  stop(
    "The extracted Negative Binomial size parameter must be positive and finite."
  )
}


objective3_diagnostics <-
  objective3_diagnostics %>%
  dplyr::mutate(
    fitted_variance =
      fitted_mean +
      (
        fitted_mean^2 /
          negative_binomial_size
      ),
    
    pearson_residual =
      (
        malaria_cases -
          fitted_mean
      ) /
      sqrt(
        fitted_variance
      ),
    
    PIT_centered_residual =
      PIT - 0.5
  )

# ============================================================
# 3. SUMMARISE RESIDUALS BY COUNTY
# ============================================================

objective3_county_residuals <-
  objective3_diagnostics %>%
  dplyr::group_by(
    county
  ) %>%
  dplyr::summarise(
    observations =
      dplyr::n(),
    
    mean_raw_residual =
      mean(
        raw_residual,
        na.rm = TRUE
      ),
    
    mean_pearson_residual =
      mean(
        pearson_residual,
        na.rm = TRUE
      ),
    
    mean_PIT_centered_residual =
      mean(
        PIT_centered_residual,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )


cat(
  "\nCounty-level residual summary:\n"
)

print(
  objective3_county_residuals,
  n = Inf,
  width = Inf
)


# ============================================================
# 4. ALIGN COUNTY RESIDUALS WITH THE 3-NN GRAPH
# ============================================================

objective3_county_residuals_aligned <-
  spatial_county_lookup %>%
  dplyr::left_join(
    objective3_county_residuals,
    by = "county"
  ) %>%
  dplyr::arrange(
    county_id
  )


if (
  nrow(
    objective3_county_residuals_aligned
  ) != 12
) {
  stop(
    "The residual table does not contain all 12 counties."
  )
}


if (
  any(
    is.na(
      objective3_county_residuals_aligned$
      mean_pearson_residual
    )
  )
) {
  stop(
    "At least one county has a missing mean Pearson residual."
  )
}


if (
  !identical(
    objective3_county_residuals_aligned$county,
    spatial_county_lookup$county
  )
) {
  stop(
    "The county residual order does not match the spatial graph order."
  )
}


# ============================================================
# 5. CREATE ROW-STANDARDISED 3-NN SPATIAL WEIGHTS
# ============================================================

objective3_knn3_weights <-
  spdep::nb2listw(
    knn3_neighbours,
    style = "W",
    zero.policy = TRUE
  )


# ============================================================
# 6. ANALYTICAL MORAN'S I TEST
# ============================================================

objective3_residual_moran_test <-
  spdep::moran.test(
    objective3_county_residuals_aligned$
      mean_pearson_residual,
    
    listw =
      objective3_knn3_weights,
    
    alternative =
      "two.sided",
    
    zero.policy =
      TRUE
  )


cat(
  "\n============================================================\n"
)

cat(
  "ANALYTICAL MORAN'S I TEST FOR OBJECTIVE 3 RESIDUALS\n"
)

cat(
  "============================================================\n"
)

print(
  objective3_residual_moran_test
)


# ============================================================
# 7. PERMUTATION MORAN'S I TEST
# ============================================================

set.seed(
  2026
)


objective3_residual_moran_permutation <-
  spdep::moran.mc(
    objective3_county_residuals_aligned$
      mean_pearson_residual,
    
    listw =
      objective3_knn3_weights,
    
    nsim =
      999,
    
    alternative =
      "two.sided",
    
    zero.policy =
      TRUE
  )


cat(
  "\n============================================================\n"
)

cat(
  "PERMUTATION MORAN'S I TEST FOR OBJECTIVE 3 RESIDUALS\n"
)

cat(
  "============================================================\n"
)

print(
  objective3_residual_moran_permutation
)


# ============================================================
# 8. CREATE MORAN'S I SUMMARY TABLE
# ============================================================

objective3_residual_moran_summary <-
  tibble::tibble(
    selected_model =
      "RW2 plus IID county Bayesian negative binomial model",
    
    residual_type =
      "County mean Pearson-type residual",
    
    spatial_weights =
      "Symmetric 3-nearest-neighbour network",
    
    counties =
      nrow(
        objective3_county_residuals_aligned
      ),
    
    morans_I =
      unname(
        objective3_residual_moran_test$
          estimate[
            "Moran I statistic"
          ]
      ),
    
    expected_I =
      unname(
        objective3_residual_moran_test$
          estimate[
            "Expectation"
          ]
      ),
    
    analytical_p_value =
      objective3_residual_moran_test$
      p.value,
    
    permutation_p_value =
      objective3_residual_moran_permutation$
      p.value
  ) %>%
  
  dplyr::mutate(
    conclusion =
      dplyr::case_when(
        permutation_p_value < 0.05 &
          morans_I > 0 ~
          paste(
            "Significant positive residual",
            "spatial autocorrelation"
          ),
        
        permutation_p_value < 0.05 &
          morans_I < 0 ~
          paste(
            "Significant negative residual",
            "spatial autocorrelation"
          ),
        
        permutation_p_value >= 0.05 ~
          paste(
            "No significant residual",
            "spatial autocorrelation"
          ),
        
        TRUE ~
          NA_character_
      )
  )


cat(
  "\n============================================================\n"
)

cat(
  "OBJECTIVE 3 RESIDUAL SPATIAL AUTOCORRELATION SUMMARY\n"
)

cat(
  "============================================================\n"
)

print(
  objective3_residual_moran_summary,
  width = Inf
)


# ============================================================
# 9. JOIN COUNTY RESIDUALS TO THE SPATIAL POLYGONS
# ============================================================

objective3_residual_map_data <-
  objective3_counties_model_order %>%
  dplyr::left_join(
    objective3_county_residuals_aligned %>%
      dplyr::select(
        county,
        mean_pearson_residual
      ),
    by = "county"
  )


if (
  any(
    is.na(
      objective3_residual_map_data$
      mean_pearson_residual
    )
  )
) {
  stop(
    "At least one county is missing from the residual map."
  )
}


# ============================================================
# 10. CREATE RESIDUAL MAP
# ============================================================

objective3_residual_map <-
  ggplot2::ggplot(
    objective3_residual_map_data
  ) +
  
  ggplot2::geom_sf(
    ggplot2::aes(
      fill =
        mean_pearson_residual
    ),
    linewidth = 0.4
  ) +
  
  ggplot2::geom_sf_text(
    ggplot2::aes(
      label =
        county
    ),
    size = 2.7
  ) +
  
  ggplot2::labs(
    title =
      "County-level residuals from the selected Objective 3 model",
    
    subtitle =
      "Mean Pearson-type residual across 39 usable quarters",
    
    fill =
      "Mean Pearson\nresidual"
  ) +
  
  ggplot2::theme_minimal()


print(
  objective3_residual_map
)


# ============================================================
# 11. SAVE RESIDUAL SPATIAL RESULTS
# ============================================================

readr::write_csv(
  objective3_diagnostics,
  file.path(
    model_folder,
    "objective3_selected_model_diagnostics_with_pearson_residuals.csv"
  )
)


readr::write_csv(
  objective3_county_residuals_aligned,
  file.path(
    model_folder,
    "objective3_selected_model_county_residuals.csv"
  )
)


readr::write_csv(
  objective3_residual_moran_summary,
  file.path(
    model_folder,
    "objective3_selected_model_residual_morans_I.csv"
  )
)


saveRDS(
  objective3_residual_map_data,
  file.path(
    spatial_structure_folder,
    "objective3_selected_model_residual_map_data.rds"
  )
)


ggplot2::ggsave(
  filename =
    file.path(
      plots_folder,
      "objective3_selected_model_residual_map.png"
    ),
  
  plot =
    objective3_residual_map,
  
  width = 9,
  height = 7,
  dpi = 300
)


# ============================================================
# 12. CONFIRM OUTPUT FILES WERE SAVED
# ============================================================

cat(
  "\nResidual Moran's I summary saved:",
  file.exists(
    file.path(
      model_folder,
      "objective3_selected_model_residual_morans_I.csv"
    )
  ),
  "\n"
)


cat(
  "County residual table saved:",
  file.exists(
    file.path(
      model_folder,
      "objective3_selected_model_county_residuals.csv"
    )
  ),
  "\n"
)


cat(
  "Residual map saved:",
  file.exists(
    file.path(
      plots_folder,
      "objective3_selected_model_residual_map.png"
    )
  ),
  "\n"
)







# ============================================================
# PART M: RECONSTRUCT NONLINEAR ENVIRONMENTAL EFFECTS
# USING POSTERIOR SAMPLES FROM THE SELECTED MODEL
# ============================================================

# PURPOSE
#
# Rainfall, temperature and NDVI were represented in the final
# model using three natural-spline coefficients each.
#
# The individual spline coefficients cannot be interpreted
# separately. This section combines them to reconstruct:
#
# 1. Rainfall relative-risk curve
# 2. Temperature relative-risk curve
# 3. NDVI relative-risk curve
#
# The curves are centred at the median observed value of each
# predictor. Therefore:
#
# log relative risk = 0
# relative risk     = 1
#
# This section does not refit the selected model.


# ============================================================
# 1. REMOVE OLD PART M OBJECTS
# ============================================================

old_part_m_objects <- c(
  "rainfall_limits",
  "temperature_limits",
  "ndvi_limits",
  "rainfall_reference",
  "temperature_reference",
  "ndvi_reference",
  "rainfall_grid",
  "temperature_grid",
  "ndvi_grid",
  "rainfall_grid_basis",
  "temperature_grid_basis",
  "ndvi_grid_basis",
  "rainfall_reference_basis",
  "temperature_reference_basis",
  "ndvi_reference_basis",
  "rainfall_contrast_matrix",
  "temperature_contrast_matrix",
  "ndvi_contrast_matrix",
  "objective3_posterior_samples",
  "rainfall_coefficient_samples",
  "temperature_coefficient_samples",
  "ndvi_coefficient_samples",
  "rainfall_log_rr_samples",
  "temperature_log_rr_samples",
  "ndvi_log_rr_samples",
  "rainfall_rr_samples",
  "temperature_rr_samples",
  "ndvi_rr_samples",
  "rainfall_effect",
  "temperature_effect",
  "ndvi_effect",
  "rainfall_effect_plot",
  "temperature_effect_plot",
  "ndvi_effect_plot"
)


existing_old_part_m_objects <- old_part_m_objects[
  vapply(
    old_part_m_objects,
    exists,
    FUN.VALUE = logical(1),
    inherits = TRUE
  )
]


if (
  length(existing_old_part_m_objects) > 0
) {
  
  rm(
    list = existing_old_part_m_objects,
    envir = .GlobalEnv
  )
}


cat(
  "\nOld Part M objects removed.\n"
)


# ============================================================
# 2. CONFIRM REQUIRED OBJECTS
# ============================================================

required_part_m_objects <- c(
  "selected_objective3_model",
  "objective3_data",
  "rainfall_basis",
  "temperature_basis",
  "ndvi_basis",
  "model_folder",
  "plots_folder"
)


missing_part_m_objects <- required_part_m_objects[
  !vapply(
    required_part_m_objects,
    exists,
    FUN.VALUE = logical(1),
    inherits = TRUE
  )
]


if (
  length(missing_part_m_objects) > 0
) {
  
  stop(
    paste(
      "Part M cannot continue because these objects are missing:",
      paste(
        missing_part_m_objects,
        collapse = ", "
      )
    )
  )
}


if (
  !isTRUE(selected_objective3_model$ok)
) {
  
  stop(
    "The selected Objective 3 model did not fit successfully."
  )
}


if (
  is.null(selected_objective3_model$misc$configs)
) {
  
  stop(
    paste(
      "Posterior configurations are unavailable.",
      "The selected model must be fitted using",
      "control.compute = list(config = TRUE)."
    )
  )
}


cat(
  "All required Part M objects are available.\n"
)

cat(
  "The selected Objective 3 model is valid.\n"
)


# ============================================================
# 3. DEFINE PLOTTING LIMITS
# ============================================================

# Curves are restricted to the central 95% of observed values.
# This reduces unstable interpretation at sparse extremes.

rainfall_limits <- stats::quantile(
  objective3_data$rainfall_lag1,
  probs = c(0.025, 0.975),
  na.rm = TRUE,
  names = FALSE
)


temperature_limits <- stats::quantile(
  objective3_data$temperature_lag1,
  probs = c(0.025, 0.975),
  na.rm = TRUE,
  names = FALSE
)


ndvi_limits <- stats::quantile(
  objective3_data$ndvi,
  probs = c(0.025, 0.975),
  na.rm = TRUE,
  names = FALSE
)


# ============================================================
# 4. DEFINE MEDIAN REFERENCE VALUES
# ============================================================

rainfall_reference <- stats::median(
  objective3_data$rainfall_lag1,
  na.rm = TRUE
)


temperature_reference <- stats::median(
  objective3_data$temperature_lag1,
  na.rm = TRUE
)


ndvi_reference <- stats::median(
  objective3_data$ndvi,
  na.rm = TRUE
)


objective3_environmental_reference_values <- tibble::tibble(
  variable = c(
    "Previous-quarter rainfall",
    "Previous-quarter temperature",
    "NDVI"
  ),
  
  reference_value = c(
    rainfall_reference,
    temperature_reference,
    ndvi_reference
  ),
  
  lower_plot_limit = c(
    rainfall_limits[1],
    temperature_limits[1],
    ndvi_limits[1]
  ),
  
  upper_plot_limit = c(
    rainfall_limits[2],
    temperature_limits[2],
    ndvi_limits[2]
  ),
  
  reference_inside_limits = c(
    rainfall_reference > rainfall_limits[1] &&
      rainfall_reference < rainfall_limits[2],
    
    temperature_reference > temperature_limits[1] &&
      temperature_reference < temperature_limits[2],
    
    ndvi_reference > ndvi_limits[1] &&
      ndvi_reference < ndvi_limits[2]
  )
)


cat(
  "\nEnvironmental plotting ranges and references:\n"
)


print(
  objective3_environmental_reference_values,
  n = Inf,
  width = Inf
)


if (
  any(
    objective3_environmental_reference_values$
    reference_inside_limits != TRUE
  )
) {
  
  stop(
    "At least one median reference is outside its plotting limits."
  )
}


# ============================================================
# 5. FUNCTION TO CREATE A GRID WITH THE EXACT REFERENCE
# ============================================================

create_grid_with_reference <- function(
    lower_limit,
    upper_limit,
    reference_value,
    number_of_points = 100L
) {
  
  if (
    reference_value <= lower_limit ||
    reference_value >= upper_limit
  ) {
    
    stop(
      "The reference value must lie inside the plotting limits."
    )
  }
  
  
  number_below <- floor(
    (number_of_points - 1L) / 2L
  )
  
  
  number_above <-
    number_of_points -
    number_below -
    1L
  
  
  lower_values <- seq(
    from = lower_limit,
    to = reference_value,
    length.out = number_below + 1L
  )
  
  
  upper_values <- seq(
    from = reference_value,
    to = upper_limit,
    length.out = number_above + 1L
  )
  
  
  grid <- c(
    lower_values[-length(lower_values)],
    reference_value,
    upper_values[-1]
  )
  
  
  if (
    length(grid) != number_of_points
  ) {
    
    stop(
      "The environmental grid has the wrong number of values."
    )
  }
  
  
  if (
    sum(
      abs(grid - reference_value) < 1e-12
    ) != 1
  ) {
    
    stop(
      "The environmental grid must contain exactly one reference value."
    )
  }
  
  
  grid
}


number_of_grid_points <- 100L


rainfall_grid <- create_grid_with_reference(
  lower_limit = rainfall_limits[1],
  upper_limit = rainfall_limits[2],
  reference_value = rainfall_reference,
  number_of_points = number_of_grid_points
)


temperature_grid <- create_grid_with_reference(
  lower_limit = temperature_limits[1],
  upper_limit = temperature_limits[2],
  reference_value = temperature_reference,
  number_of_points = number_of_grid_points
)


ndvi_grid <- create_grid_with_reference(
  lower_limit = ndvi_limits[1],
  upper_limit = ndvi_limits[2],
  reference_value = ndvi_reference,
  number_of_points = number_of_grid_points
)


objective3_environmental_grid_check <- tibble::tibble(
  variable = c(
    "Rainfall",
    "Temperature",
    "NDVI"
  ),
  
  grid_rows = c(
    length(rainfall_grid),
    length(temperature_grid),
    length(ndvi_grid)
  ),
  
  reference_rows = c(
    sum(
      abs(rainfall_grid - rainfall_reference) < 1e-12
    ),
    
    sum(
      abs(temperature_grid - temperature_reference) < 1e-12
    ),
    
    sum(
      abs(ndvi_grid - ndvi_reference) < 1e-12
    )
  )
)


cat(
  "\nEnvironmental grid check:\n"
)


print(
  objective3_environmental_grid_check,
  n = Inf,
  width = Inf
)


if (
  any(
    objective3_environmental_grid_check$
    grid_rows != number_of_grid_points
  )
) {
  
  stop(
    "At least one environmental grid does not contain 100 values."
  )
}


if (
  any(
    objective3_environmental_grid_check$
    reference_rows != 1
  )
) {
  
  stop(
    "Each environmental grid must contain exactly one reference value."
  )
}


# ============================================================
# 6. RECONSTRUCT THE ORIGINAL NATURAL-SPLINE BASES
# ============================================================

rainfall_grid_basis <- as.matrix(
  stats::predict(
    rainfall_basis,
    newx = rainfall_grid
  )
)


temperature_grid_basis <- as.matrix(
  stats::predict(
    temperature_basis,
    newx = temperature_grid
  )
)


ndvi_grid_basis <- as.matrix(
  stats::predict(
    ndvi_basis,
    newx = ndvi_grid
  )
)


rainfall_reference_basis <- as.numeric(
  stats::predict(
    rainfall_basis,
    newx = rainfall_reference
  )
)


temperature_reference_basis <- as.numeric(
  stats::predict(
    temperature_basis,
    newx = temperature_reference
  )
)


ndvi_reference_basis <- as.numeric(
  stats::predict(
    ndvi_basis,
    newx = ndvi_reference
  )
)


objective3_spline_dimension_check <- tibble::tibble(
  variable = c(
    "Rainfall",
    "Temperature",
    "NDVI"
  ),
  
  grid_rows = c(
    nrow(rainfall_grid_basis),
    nrow(temperature_grid_basis),
    nrow(ndvi_grid_basis)
  ),
  
  spline_columns = c(
    ncol(rainfall_grid_basis),
    ncol(temperature_grid_basis),
    ncol(ndvi_grid_basis)
  )
)


cat(
  "\nSpline-basis dimension check:\n"
)


print(
  objective3_spline_dimension_check,
  n = Inf,
  width = Inf
)


if (
  any(
    objective3_spline_dimension_check$
    grid_rows != number_of_grid_points
  )
) {
  
  stop(
    "At least one spline basis has an incorrect number of rows."
  )
}


if (
  any(
    objective3_spline_dimension_check$
    spline_columns != 3L
  )
) {
  
  stop(
    "Each environmental spline must have three basis columns."
  )
}


# ============================================================
# 7. CREATE CENTRED SPLINE-CONTRAST MATRICES
# ============================================================

rainfall_contrast_matrix <- sweep(
  rainfall_grid_basis,
  MARGIN = 2,
  STATS = rainfall_reference_basis,
  FUN = "-"
)


temperature_contrast_matrix <- sweep(
  temperature_grid_basis,
  MARGIN = 2,
  STATS = temperature_reference_basis,
  FUN = "-"
)


ndvi_contrast_matrix <- sweep(
  ndvi_grid_basis,
  MARGIN = 2,
  STATS = ndvi_reference_basis,
  FUN = "-"
)


objective3_contrast_check <- tibble::tibble(
  variable = c(
    "Rainfall",
    "Temperature",
    "NDVI"
  ),
  
  maximum_absolute_contrast = c(
    max(abs(rainfall_contrast_matrix)),
    max(abs(temperature_contrast_matrix)),
    max(abs(ndvi_contrast_matrix))
  ),
  
  zero_reference_rows = c(
    sum(
      rowSums(abs(rainfall_contrast_matrix)) < 1e-12
    ),
    
    sum(
      rowSums(abs(temperature_contrast_matrix)) < 1e-12
    ),
    
    sum(
      rowSums(abs(ndvi_contrast_matrix)) < 1e-12
    )
  )
)


cat(
  "\nCentred spline-contrast check:\n"
)


print(
  objective3_contrast_check,
  n = Inf,
  width = Inf
)


if (
  any(
    objective3_contrast_check$
    zero_reference_rows != 1
  )
) {
  
  stop(
    "Each environmental contrast matrix must contain one reference row."
  )
}


# ============================================================
# 8. DRAW POSTERIOR SAMPLES
# ============================================================

set.seed(2026)


number_of_posterior_samples <- 1000L


objective3_posterior_samples <- INLA::inla.posterior.sample(
  n = number_of_posterior_samples,
  result = selected_objective3_model
)


if (
  length(objective3_posterior_samples) !=
  number_of_posterior_samples
) {
  
  stop(
    "INLA did not return the requested number of posterior samples."
  )
}


cat(
  "\nPosterior samples drawn:\n"
)


print(
  length(objective3_posterior_samples)
)


# ============================================================
# 9. INSPECT AND VERIFY LATENT-FIELD NAMES
# ============================================================

first_sample_latent <- objective3_posterior_samples[[1]]$latent


if (
  is.null(first_sample_latent)
) {
  
  stop(
    "The first posterior sample does not contain a latent field."
  )
}


first_sample_latent_names <- rownames(
  first_sample_latent
)


if (
  is.null(first_sample_latent_names)
) {
  
  stop(
    "Posterior latent-field names are unavailable."
  )
}


cat(
  "\nFirst posterior latent-field names:\n"
)


print(
  head(
    first_sample_latent_names,
    30
  )
)


# ============================================================
# 9A. CHECK LATENT-FIELD ORDER ACROSS POSTERIOR SAMPLES
# ============================================================

posterior_samples_to_check <- unique(
  c(
    1L,
    ceiling(
      number_of_posterior_samples / 2
    ),
    number_of_posterior_samples
  )
)


latent_field_order_check <- vapply(
  posterior_samples_to_check,
  
  function(sample_number) {
    
    current_sample_latent <-
      objective3_posterior_samples[[sample_number]]$latent
    
    
    if (
      is.null(current_sample_latent)
    ) {
      
      return(FALSE)
    }
    
    
    identical(
      rownames(current_sample_latent),
      first_sample_latent_names
    )
  },
  
  FUN.VALUE = logical(1)
)


objective3_latent_field_order_check <-
  tibble::tibble(
    posterior_sample =
      posterior_samples_to_check,
    
    identical_latent_order =
      latent_field_order_check
  )


cat(
  "\nPosterior latent-field order check:\n"
)


print(
  objective3_latent_field_order_check,
  n = Inf,
  width = Inf
)


if (
  any(
    objective3_latent_field_order_check$
    identical_latent_order != TRUE
  )
) {
  
  stop(
    paste(
      "The latent-field row names or their ordering",
      "differ across the checked posterior samples."
    )
  )
}


cat(
  "\nLatent-field ordering is consistent across the checked posterior samples.\n"
)


# ============================================================
# 10. FUNCTION TO LOCATE A FIXED-EFFECT COEFFICIENT
# ============================================================

find_fixed_effect_row <- function(
    latent_names,
    parameter_name
) {
  
  # Remove the suffix after the colon.
  #
  # For example:
  # "rainfall_ns1:1" becomes "rainfall_ns1".
  #
  # Predictor names such as "Predictor:1" become "Predictor",
  # so they will not accidentally match a fixed-effect name.
  
  cleaned_names <- sub(
    pattern = ":.*$",
    replacement = "",
    x = latent_names
  )
  
  
  matching_rows <- which(
    cleaned_names == parameter_name
  )
  
  
  if (
    length(matching_rows) != 1
  ) {
    
    stop(
      paste(
        "Expected exactly one posterior latent-field row for",
        parameter_name,
        "but found",
        length(matching_rows),
        "matching rows."
      )
    )
  }
  
  
  matching_rows
}

# ============================================================
# 11. LOCATE THE NINE SPLINE COEFFICIENTS
# ============================================================

rainfall_coefficient_rows <- c(
  find_fixed_effect_row(
    first_sample_latent_names,
    "rainfall_ns1"
  ),
  
  find_fixed_effect_row(
    first_sample_latent_names,
    "rainfall_ns2"
  ),
  
  find_fixed_effect_row(
    first_sample_latent_names,
    "rainfall_ns3"
  )
)


temperature_coefficient_rows <- c(
  find_fixed_effect_row(
    first_sample_latent_names,
    "temperature_ns1"
  ),
  
  find_fixed_effect_row(
    first_sample_latent_names,
    "temperature_ns2"
  ),
  
  find_fixed_effect_row(
    first_sample_latent_names,
    "temperature_ns3"
  )
)


ndvi_coefficient_rows <- c(
  find_fixed_effect_row(
    first_sample_latent_names,
    "ndvi_ns1"
  ),
  
  find_fixed_effect_row(
    first_sample_latent_names,
    "ndvi_ns2"
  ),
  
  find_fixed_effect_row(
    first_sample_latent_names,
    "ndvi_ns3"
  )
)


objective3_spline_parameter_check <- tibble::tibble(
  parameter = c(
    "rainfall_ns1",
    "rainfall_ns2",
    "rainfall_ns3",
    "temperature_ns1",
    "temperature_ns2",
    "temperature_ns3",
    "ndvi_ns1",
    "ndvi_ns2",
    "ndvi_ns3"
  ),
  
  posterior_row = c(
    rainfall_coefficient_rows,
    temperature_coefficient_rows,
    ndvi_coefficient_rows
  )
)


cat(
  "\nSpline coefficient posterior-row check:\n"
)


print(
  objective3_spline_parameter_check,
  n = Inf,
  width = Inf
)


# ============================================================
# 12. EXTRACT COEFFICIENTS FROM EACH POSTERIOR SAMPLE
# ============================================================

extract_sample_coefficients <- function(
    posterior_sample,
    coefficient_rows
) {
  
  latent_values <- posterior_sample$latent
  
  
  if (
    is.null(latent_values)
  ) {
    
    stop(
      "A posterior sample does not contain latent values."
    )
  }
  
  
  as.numeric(
    latent_values[
      coefficient_rows,
      1,
      drop = TRUE
    ]
  )
}


rainfall_coefficient_samples <- vapply(
  objective3_posterior_samples,
  extract_sample_coefficients,
  coefficient_rows = rainfall_coefficient_rows,
  FUN.VALUE = numeric(3)
)


temperature_coefficient_samples <- vapply(
  objective3_posterior_samples,
  extract_sample_coefficients,
  coefficient_rows = temperature_coefficient_rows,
  FUN.VALUE = numeric(3)
)


ndvi_coefficient_samples <- vapply(
  objective3_posterior_samples,
  extract_sample_coefficients,
  coefficient_rows = ndvi_coefficient_rows,
  FUN.VALUE = numeric(3)
)


# ============================================================
# 13. CHECK POSTERIOR COEFFICIENT MATRIX DIMENSIONS
# ============================================================

objective3_coefficient_dimension_check <- tibble::tibble(
  variable = c(
    "Rainfall",
    "Temperature",
    "NDVI"
  ),
  
  coefficient_rows = c(
    nrow(rainfall_coefficient_samples),
    nrow(temperature_coefficient_samples),
    nrow(ndvi_coefficient_samples)
  ),
  
  posterior_samples = c(
    ncol(rainfall_coefficient_samples),
    ncol(temperature_coefficient_samples),
    ncol(ndvi_coefficient_samples)
  )
)


cat(
  "\nPosterior coefficient matrix dimension check:\n"
)


print(
  objective3_coefficient_dimension_check,
  n = Inf,
  width = Inf
)


if (
  any(
    objective3_coefficient_dimension_check$
    coefficient_rows != 3L
  )
) {
  
  stop(
    "Each environmental coefficient matrix must contain three rows."
  )
}


if (
  any(
    objective3_coefficient_dimension_check$
    posterior_samples != number_of_posterior_samples
  )
) {
  
  stop(
    paste(
      "Each coefficient matrix must contain",
      number_of_posterior_samples,
      "posterior-sample columns."
    )
  )
}


# ============================================================
# 14. CALCULATE POSTERIOR LOG-RELATIVE-RISK CURVES
# ============================================================

# Dimensions:
#
# 100 grid values × 3 spline terms
#
# multiplied by:
#
# 3 spline terms × 1000 posterior samples
#
# gives:
#
# 100 grid values × 1000 posterior log-relative risks.

rainfall_log_rr_samples <-
  rainfall_contrast_matrix %*%
  rainfall_coefficient_samples


temperature_log_rr_samples <-
  temperature_contrast_matrix %*%
  temperature_coefficient_samples


ndvi_log_rr_samples <-
  ndvi_contrast_matrix %*%
  ndvi_coefficient_samples


objective3_log_rr_dimension_check <- tibble::tibble(
  variable = c(
    "Rainfall",
    "Temperature",
    "NDVI"
  ),
  
  grid_rows = c(
    nrow(rainfall_log_rr_samples),
    nrow(temperature_log_rr_samples),
    nrow(ndvi_log_rr_samples)
  ),
  
  posterior_samples = c(
    ncol(rainfall_log_rr_samples),
    ncol(temperature_log_rr_samples),
    ncol(ndvi_log_rr_samples)
  )
)


cat(
  "\nPosterior log-relative-risk dimension check:\n"
)


print(
  objective3_log_rr_dimension_check,
  n = Inf,
  width = Inf
)


if (
  any(
    objective3_log_rr_dimension_check$
    grid_rows != number_of_grid_points
  )
) {
  
  stop(
    "At least one log-relative-risk matrix has an incorrect number of rows."
  )
}


if (
  any(
    objective3_log_rr_dimension_check$
    posterior_samples != number_of_posterior_samples
  )
) {
  
  stop(
    "At least one log-relative-risk matrix has an incorrect number of columns."
  )
}


# ============================================================
# 15. TRANSFORM LOG RELATIVE RISKS TO RELATIVE RISKS
# ============================================================

rainfall_rr_samples <- exp(
  rainfall_log_rr_samples
)


temperature_rr_samples <- exp(
  temperature_log_rr_samples
)


ndvi_rr_samples <- exp(
  ndvi_log_rr_samples
)


# ============================================================
# 16. FUNCTION TO SUMMARISE POSTERIOR CURVES
# ============================================================

summarise_posterior_curve <- function(
    predictor_grid,
    relative_risk_samples,
    predictor_name,
    environmental_reference
) {
  
  curve_summary <- tibble::tibble(
    predictor_value =
      predictor_grid,
    
    mean_relative_risk =
      rowMeans(
        relative_risk_samples
      ),
    
    median_relative_risk =
      apply(
        relative_risk_samples,
        MARGIN = 1,
        FUN = stats::median
      ),
    
    lower_relative_risk =
      apply(
        relative_risk_samples,
        MARGIN = 1,
        FUN = stats::quantile,
        probs = 0.025,
        names = FALSE
      ),
    
    upper_relative_risk =
      apply(
        relative_risk_samples,
        MARGIN = 1,
        FUN = stats::quantile,
        probs = 0.975,
        names = FALSE
      ),
    
    probability_rr_above_1 =
      rowMeans(
        relative_risk_samples > 1
      ),
    
    reference_value =
      environmental_reference,
    
    reference_row =
      abs(
        predictor_grid -
          environmental_reference
      ) <
      1e-12
  )
  
  
  names(
    curve_summary
  )[
    names(curve_summary) == "predictor_value"
  ] <- predictor_name
  
  
  curve_summary
}


# ============================================================
# 17. CREATE THE THREE ENVIRONMENTAL EFFECT TABLES
# ============================================================

rainfall_effect <- summarise_posterior_curve(
  predictor_grid = rainfall_grid,
  relative_risk_samples = rainfall_rr_samples,
  predictor_name = "rainfall_lag1",
  environmental_reference = rainfall_reference
)


temperature_effect <- summarise_posterior_curve(
  predictor_grid = temperature_grid,
  relative_risk_samples = temperature_rr_samples,
  predictor_name = "temperature_lag1",
  environmental_reference = temperature_reference
)


ndvi_effect <- summarise_posterior_curve(
  predictor_grid = ndvi_grid,
  relative_risk_samples = ndvi_rr_samples,
  predictor_name = "ndvi",
  environmental_reference = ndvi_reference
)


# ============================================================
# 18. VALIDATE EFFECT TABLES
# ============================================================

objective3_environmental_effect_table_check <- tibble::tibble(
  variable = c(
    "Rainfall",
    "Temperature",
    "NDVI"
  ),
  
  rows = c(
    nrow(rainfall_effect),
    nrow(temperature_effect),
    nrow(ndvi_effect)
  ),
  
  missing_estimates = c(
    sum(
      is.na(rainfall_effect$median_relative_risk)
    ),
    
    sum(
      is.na(temperature_effect$median_relative_risk)
    ),
    
    sum(
      is.na(ndvi_effect$median_relative_risk)
    )
  ),
  
  reference_rows = c(
    sum(rainfall_effect$reference_row),
    sum(temperature_effect$reference_row),
    sum(ndvi_effect$reference_row)
  ),
  
  reference_relative_risk = c(
    rainfall_effect$
      median_relative_risk[
        rainfall_effect$reference_row
      ],
    
    temperature_effect$
      median_relative_risk[
        temperature_effect$reference_row
      ],
    
    ndvi_effect$
      median_relative_risk[
        ndvi_effect$reference_row
      ]
  )
)


cat(
  "\nEnvironmental effect-table check:\n"
)


print(
  objective3_environmental_effect_table_check,
  n = Inf,
  width = Inf
)


if (
  any(
    objective3_environmental_effect_table_check$
    rows != number_of_grid_points
  )
) {
  
  stop(
    "At least one environmental effect table does not contain 100 rows."
  )
}


if (
  any(
    objective3_environmental_effect_table_check$
    missing_estimates > 0
  )
) {
  
  stop(
    "At least one environmental effect table contains missing estimates."
  )
}


if (
  any(
    objective3_environmental_effect_table_check$
    reference_rows != 1
  )
) {
  
  stop(
    "Each environmental effect table must contain one reference row."
  )
}


if (
  any(
    abs(
      objective3_environmental_effect_table_check$
      reference_relative_risk -
      1
    ) >
    1e-8
  )
) {
  
  stop(
    "Relative risk at each reference value should equal one."
  )
}


# ============================================================
# 19. DISPLAY REFERENCE ROWS
# ============================================================

rainfall_reference_check <- rainfall_effect %>%
  dplyr::filter(
    reference_row
  )


temperature_reference_check <- temperature_effect %>%
  dplyr::filter(
    reference_row
  )


ndvi_reference_check <- ndvi_effect %>%
  dplyr::filter(
    reference_row
  )


cat(
  "\nRainfall reference row:\n"
)


print(
  rainfall_reference_check,
  width = Inf
)


cat(
  "\nTemperature reference row:\n"
)


print(
  temperature_reference_check,
  width = Inf
)


cat(
  "\nNDVI reference row:\n"
)


print(
  ndvi_reference_check,
  width = Inf
)


# ============================================================
# 20. CREATE RAINFALL EFFECT PLOT
# ============================================================

rainfall_effect_plot <- ggplot2::ggplot(
  rainfall_effect,
  ggplot2::aes(
    x = rainfall_lag1,
    y = median_relative_risk
  )
) +
  
  ggplot2::geom_ribbon(
    ggplot2::aes(
      ymin = lower_relative_risk,
      ymax = upper_relative_risk
    ),
    alpha = 0.25
  ) +
  
  ggplot2::geom_line(
    linewidth = 0.9
  ) +
  
  ggplot2::geom_hline(
    yintercept = 1,
    linetype = "dashed",
    linewidth = 0.5
  ) +
  
  ggplot2::geom_vline(
    xintercept = rainfall_reference,
    linetype = "dotted",
    linewidth = 0.5
  ) +
  
  ggplot2::geom_rug(
    data = objective3_data,
    mapping = ggplot2::aes(
      x = rainfall_lag1
    ),
    inherit.aes = FALSE,
    sides = "b",
    alpha = 0.15
  ) +
  
  ggplot2::labs(
    title =
      "Nonlinear effect of previous-quarter rainfall",
    
    subtitle =
      paste0(
        "Reference: median rainfall = ",
        round(rainfall_reference, 1),
        " mm"
      ),
    
    x =
      "Previous-quarter rainfall (mm)",
    
    y =
      "Posterior median relative risk"
  ) +
  
  ggplot2::theme_minimal()


# ============================================================
# 21. CREATE TEMPERATURE EFFECT PLOT
# ============================================================

temperature_effect_plot <- ggplot2::ggplot(
  temperature_effect,
  ggplot2::aes(
    x = temperature_lag1,
    y = median_relative_risk
  )
) +
  
  ggplot2::geom_ribbon(
    ggplot2::aes(
      ymin = lower_relative_risk,
      ymax = upper_relative_risk
    ),
    alpha = 0.25
  ) +
  
  ggplot2::geom_line(
    linewidth = 0.9
  ) +
  
  ggplot2::geom_hline(
    yintercept = 1,
    linetype = "dashed",
    linewidth = 0.5
  ) +
  
  ggplot2::geom_vline(
    xintercept = temperature_reference,
    linetype = "dotted",
    linewidth = 0.5
  ) +
  
  ggplot2::geom_rug(
    data = objective3_data,
    mapping = ggplot2::aes(
      x = temperature_lag1
    ),
    inherit.aes = FALSE,
    sides = "b",
    alpha = 0.15
  ) +
  
  ggplot2::labs(
    title =
      "Nonlinear effect of previous-quarter temperature",
    
    subtitle =
      paste0(
        "Reference: median temperature = ",
        round(temperature_reference, 1),
        "°C"
      ),
    
    x =
      "Previous-quarter temperature (°C)",
    
    y =
      "Posterior median relative risk"
  ) +
  
  ggplot2::theme_minimal()


# ============================================================
# 22. CREATE NDVI EFFECT PLOT
# ============================================================

ndvi_effect_plot <- ggplot2::ggplot(
  ndvi_effect,
  ggplot2::aes(
    x = ndvi,
    y = median_relative_risk
  )
) +
  
  ggplot2::geom_ribbon(
    ggplot2::aes(
      ymin = lower_relative_risk,
      ymax = upper_relative_risk
    ),
    alpha = 0.25
  ) +
  
  ggplot2::geom_line(
    linewidth = 0.9
  ) +
  
  ggplot2::geom_hline(
    yintercept = 1,
    linetype = "dashed",
    linewidth = 0.5
  ) +
  
  ggplot2::geom_vline(
    xintercept = ndvi_reference,
    linetype = "dotted",
    linewidth = 0.5
  ) +
  
  ggplot2::geom_rug(
    data = objective3_data,
    mapping = ggplot2::aes(
      x = ndvi
    ),
    inherit.aes = FALSE,
    sides = "b",
    alpha = 0.15
  ) +
  
  ggplot2::labs(
    title =
      "Nonlinear effect of NDVI on malaria incidence",
    
    subtitle =
      paste0(
        "Reference: median NDVI = ",
        round(ndvi_reference, 3)
      ),
    
    x =
      "NDVI",
    
    y =
      "Posterior median relative risk"
  ) +
  
  ggplot2::theme_minimal()


print(
  rainfall_effect_plot
)


print(
  temperature_effect_plot
)


print(
  ndvi_effect_plot
)


# ============================================================
# 23. CREATE NONLINEAR EFFECT SUMMARY
# ============================================================

rainfall_effect_summary <- rainfall_effect %>%
  dplyr::summarise(
    variable =
      "Previous-quarter rainfall",
    
    reference_value =
      dplyr::first(reference_value),
    
    minimum_predictor =
      min(rainfall_lag1),
    
    maximum_predictor =
      max(rainfall_lag1),
    
    minimum_relative_risk =
      min(median_relative_risk),
    
    predictor_at_minimum_risk =
      rainfall_lag1[
        which.min(median_relative_risk)
      ],
    
    maximum_relative_risk =
      max(median_relative_risk),
    
    predictor_at_maximum_risk =
      rainfall_lag1[
        which.max(median_relative_risk)
      ]
  )


temperature_effect_summary <- temperature_effect %>%
  dplyr::summarise(
    variable =
      "Previous-quarter temperature",
    
    reference_value =
      dplyr::first(reference_value),
    
    minimum_predictor =
      min(temperature_lag1),
    
    maximum_predictor =
      max(temperature_lag1),
    
    minimum_relative_risk =
      min(median_relative_risk),
    
    predictor_at_minimum_risk =
      temperature_lag1[
        which.min(median_relative_risk)
      ],
    
    maximum_relative_risk =
      max(median_relative_risk),
    
    predictor_at_maximum_risk =
      temperature_lag1[
        which.max(median_relative_risk)
      ]
  )


ndvi_effect_summary <- ndvi_effect %>%
  dplyr::summarise(
    variable =
      "NDVI",
    
    reference_value =
      dplyr::first(reference_value),
    
    minimum_predictor =
      min(ndvi),
    
    maximum_predictor =
      max(ndvi),
    
    minimum_relative_risk =
      min(median_relative_risk),
    
    predictor_at_minimum_risk =
      ndvi[
        which.min(median_relative_risk)
      ],
    
    maximum_relative_risk =
      max(median_relative_risk),
    
    predictor_at_maximum_risk =
      ndvi[
        which.max(median_relative_risk)
      ]
  )


objective3_nonlinear_effect_summary <- dplyr::bind_rows(
  rainfall_effect_summary,
  temperature_effect_summary,
  ndvi_effect_summary
)


cat(
  "\nSummary of reconstructed nonlinear effects:\n"
)


print(
  objective3_nonlinear_effect_summary,
  n = Inf,
  width = Inf
)


# ============================================================
# 24. SAVE TABLES
# ============================================================

readr::write_csv(
  objective3_environmental_reference_values,
  file.path(
    model_folder,
    "objective3_environmental_reference_values.csv"
  )
)


readr::write_csv(
  objective3_coefficient_dimension_check,
  file.path(
    model_folder,
    "objective3_environmental_coefficient_dimension_check.csv"
  )
)


readr::write_csv(
  objective3_environmental_effect_table_check,
  file.path(
    model_folder,
    "objective3_environmental_effect_table_check.csv"
  )
)


readr::write_csv(
  rainfall_effect,
  file.path(
    model_folder,
    "objective3_rainfall_nonlinear_effect.csv"
  )
)


readr::write_csv(
  temperature_effect,
  file.path(
    model_folder,
    "objective3_temperature_nonlinear_effect.csv"
  )
)


readr::write_csv(
  ndvi_effect,
  file.path(
    model_folder,
    "objective3_ndvi_nonlinear_effect.csv"
  )
)


readr::write_csv(
  objective3_nonlinear_effect_summary,
  file.path(
    model_folder,
    "objective3_nonlinear_environmental_effect_summary.csv"
  )
)


# ============================================================
# 25. SAVE PLOTS
# ============================================================

ggplot2::ggsave(
  filename = file.path(
    plots_folder,
    "objective3_rainfall_nonlinear_effect.png"
  ),
  
  plot = rainfall_effect_plot,
  width = 8,
  height = 6,
  dpi = 300
)


ggplot2::ggsave(
  filename = file.path(
    plots_folder,
    "objective3_temperature_nonlinear_effect.png"
  ),
  
  plot = temperature_effect_plot,
  width = 8,
  height = 6,
  dpi = 300
)


ggplot2::ggsave(
  filename = file.path(
    plots_folder,
    "objective3_ndvi_nonlinear_effect.png"
  ),
  
  plot = ndvi_effect_plot,
  width = 8,
  height = 6,
  dpi = 300
)


# ============================================================
# 26. SAVE POSTERIOR SAMPLES
# ============================================================

saveRDS(
  objective3_posterior_samples,
  file.path(
    model_folder,
    "objective3_environmental_posterior_samples.rds"
  )
)


# ============================================================
# 27. CONFIRM OUTPUT FILES
# ============================================================

part_m_output_check <- tibble::tibble(
  output = c(
    "Rainfall effect table",
    "Temperature effect table",
    "NDVI effect table",
    "Nonlinear effect summary",
    "Rainfall plot",
    "Temperature plot",
    "NDVI plot",
    "Posterior samples"
  ),
  
  saved_successfully = c(
    file.exists(
      file.path(
        model_folder,
        "objective3_rainfall_nonlinear_effect.csv"
      )
    ),
    
    file.exists(
      file.path(
        model_folder,
        "objective3_temperature_nonlinear_effect.csv"
      )
    ),
    
    file.exists(
      file.path(
        model_folder,
        "objective3_ndvi_nonlinear_effect.csv"
      )
    ),
    
    file.exists(
      file.path(
        model_folder,
        "objective3_nonlinear_environmental_effect_summary.csv"
      )
    ),
    
    file.exists(
      file.path(
        plots_folder,
        "objective3_rainfall_nonlinear_effect.png"
      )
    ),
    
    file.exists(
      file.path(
        plots_folder,
        "objective3_temperature_nonlinear_effect.png"
      )
    ),
    
    file.exists(
      file.path(
        plots_folder,
        "objective3_ndvi_nonlinear_effect.png"
      )
    ),
    
    file.exists(
      file.path(
        model_folder,
        "objective3_environmental_posterior_samples.rds"
      )
    )
  )
)


cat(
  "\nPart M output-file check:\n"
)


print(
  part_m_output_check,
  n = Inf,
  width = Inf
)


if (
  any(
    part_m_output_check$
    saved_successfully != TRUE
  )
) {
  
  warning(
    "At least one Part M output file was not saved successfully."
  )
}


# ============================================================
# PART N: COMPARE MODELLED MALARIA INCIDENCE WITH
# MAP P. FALCIPARUM PARASITE PREVALENCE (PfPR)
# ============================================================

# PURPOSE
#
# The selected Objective 3 incidence model does NOT include
# malaria prevalence as a regression covariate.
#
# Instead, MAP PfPR is used here as an external endemicity
# measure to assess whether the spatial and temporal patterns
# of modelled malaria incidence correspond with parasite
# prevalence.
#
# PRIMARY COMPARISON PERIOD:
# 2017–2024
#
# 2016 is excluded because Q1 is unavailable after lagging.
# 2025 is excluded from the primary comparison because no
# true MAP 2025 PfPR raster was available; the 2024 value
# was carried forward to 2025.


# ============================================================
# 1. CONFIRM REQUIRED OBJECTS AND VARIABLES
# ============================================================

required_part_n_objects <- c(
  "selected_objective3_model",
  "objective3_data",
  "objective3_counties_sf",
  "model_folder",
  "plots_folder"
)

missing_part_n_objects <- required_part_n_objects[
  !vapply(
    required_part_n_objects,
    exists,
    FUN.VALUE = logical(1),
    inherits = TRUE
  )
]

if (
  length(missing_part_n_objects) > 0
) {
  stop(
    paste(
      "Part N cannot continue because these objects are missing:",
      paste(
        missing_part_n_objects,
        collapse = ", "
      )
    )
  )
}


required_part_n_variables <- c(
  "county",
  "year",
  "quarter",
  "malaria_cases",
  "population",
  "population_seeking_care",
  "malaria_prevalence"
)

missing_part_n_variables <- setdiff(
  required_part_n_variables,
  names(objective3_data)
)

if (
  length(missing_part_n_variables) > 0
) {
  stop(
    paste(
      "Part N cannot continue because these variables are missing:",
      paste(
        missing_part_n_variables,
        collapse = ", "
      )
    )
  )
}


if (
  !isTRUE(
    selected_objective3_model$ok
  )
) {
  stop(
    "The selected Objective 3 model did not fit successfully."
  )
}


cat(
  "\nAll required Part N objects and variables are available.\n"
)


# ============================================================
# 2. EXTRACT POSTERIOR FITTED MALARIA CASES
# ============================================================

objective3_part_n_fitted <- selected_objective3_model$
  summary.fitted.values %>%
  as.data.frame() %>%
  tibble::as_tibble() %>%
  dplyr::transmute(
    fitted_cases_mean = mean,
    fitted_cases_lower = `0.025quant`,
    fitted_cases_median = `0.5quant`,
    fitted_cases_upper = `0.975quant`
  )


if (
  nrow(objective3_part_n_fitted) !=
  nrow(objective3_data)
) {
  stop(
    paste(
      "The number of fitted values does not match",
      "the Objective 3 analytical dataset."
    )
  )
}


# ============================================================
# 3. COMBINE FITTED VALUES WITH COUNTY-QUARTER DATA
# ============================================================

objective3_prevalence_quarterly <- objective3_data %>%
  dplyr::select(
    county,
    year,
    quarter,
    temporal_id,
    malaria_cases,
    population,
    population_seeking_care,
    malaria_prevalence
  ) %>%
  dplyr::bind_cols(
    objective3_part_n_fitted
  ) %>%
  dplyr::mutate(
    malaria_prevalence_percent =
      100 * malaria_prevalence
  )


# ============================================================
# 4. CHECK THAT PfPR IS CONSTANT WITHIN COUNTY-YEAR
# ============================================================

objective3_pfpr_within_year_check <-
  objective3_prevalence_quarterly %>%
  dplyr::group_by(
    county,
    year
  ) %>%
  dplyr::summarise(
    unique_pfpr_values =
      dplyr::n_distinct(
        malaria_prevalence
      ),
    .groups = "drop"
  )


cat(
  "\nNumber of unique PfPR values within each county-year:\n"
)

print(
  objective3_pfpr_within_year_check,
  n = Inf
)


if (
  any(
    objective3_pfpr_within_year_check$
    unique_pfpr_values != 1
  )
) {
  stop(
    paste(
      "At least one county-year contains more than one",
      "MAP PfPR value."
    )
  )
}


# ============================================================
# 5. AGGREGATE QUARTERLY MODEL OUTPUTS TO COUNTY-YEAR
# ============================================================

# Fitted quarterly malaria cases are summed across the year.
#
# population_seeking_care is an annual county denominator
# repeated across quarters, so the annual value is represented
# by its mean within the county-year rather than being summed.

objective3_prevalence_annual <-
  objective3_prevalence_quarterly %>%
  dplyr::group_by(
    county,
    year
  ) %>%
  dplyr::summarise(
    available_quarters =
      dplyr::n(),
    
    observed_cases =
      sum(
        malaria_cases,
        na.rm = TRUE
      ),
    
    fitted_cases =
      sum(
        fitted_cases_mean,
        na.rm = TRUE
      ),
    
    fitted_cases_lower_sum =
      sum(
        fitted_cases_lower,
        na.rm = TRUE
      ),
    
    fitted_cases_upper_sum =
      sum(
        fitted_cases_upper,
        na.rm = TRUE
      ),
    
    annual_population =
      mean(
        population,
        na.rm = TRUE
      ),
    
    annual_population_seeking_care =
      mean(
        population_seeking_care,
        na.rm = TRUE
      ),
    
    malaria_prevalence =
      dplyr::first(
        malaria_prevalence
      ),
    
    .groups = "drop"
  ) %>%
  
  dplyr::mutate(
    malaria_prevalence_percent =
      malaria_prevalence * 100,
    
    modelled_incidence_per_1000 =
      fitted_cases /
      annual_population_seeking_care *
      1000,
    
    observed_incidence_per_1000 =
      observed_cases /
      annual_population_seeking_care *
      1000,
    
    prevalence_source =
      dplyr::case_when(
        year <= 2024 ~
          "MAP annual PfPR",
        
        year == 2025 ~
          "2024 PfPR carried forward",
        
        TRUE ~
          NA_character_
      )
  )


cat(
  "\nAnnual modelled incidence and PfPR dataset:\n"
)

print(
  objective3_prevalence_annual,
  n = Inf,
  width = Inf
)


# ============================================================
# 6. CHECK NUMBER OF QUARTERS PER COUNTY-YEAR
# ============================================================

objective3_annual_quarter_check <-
  objective3_prevalence_annual %>%
  dplyr::count(
    year,
    available_quarters,
    name = "county_years"
  )


cat(
  "\nAvailable quarters by year:\n"
)

print(
  objective3_annual_quarter_check,
  n = Inf
)


# ============================================================
# 7. CREATE PRIMARY COMPARISON DATASET
# ============================================================

# ============================================================
# 7. CREATE MODEL-PERIOD COMPARISON DATASET
# ============================================================

objective3_prevalence_primary <-
  objective3_prevalence_annual %>%
  dplyr::filter(
    !is.na(
      malaria_prevalence
    ),
    !is.na(
      modelled_incidence_per_1000
    )
  )


objective3_prevalence_primary_check <-
  objective3_prevalence_primary %>%
  dplyr::summarise(
    rows =
      dplyr::n(),
    
    counties =
      dplyr::n_distinct(
        county
      ),
    
    years =
      dplyr::n_distinct(
        year
      ),
    
    minimum_year =
      min(
        year
      ),
    
    maximum_year =
      max(
        year
      ),
    
    minimum_pfpr_percent =
      min(
        malaria_prevalence_percent
      ),
    
    maximum_pfpr_percent =
      max(
        malaria_prevalence_percent
      ),
    
    minimum_modelled_incidence =
      min(
        modelled_incidence_per_1000
      ),
    
    maximum_modelled_incidence =
      max(
        modelled_incidence_per_1000
      )
  )


cat(
  "\nPrimary PfPR comparison dataset check:\n"
)

print(
  objective3_prevalence_primary_check,
  width = Inf
)


# ============================================================
# 8. PEARSON CORRELATION
# ============================================================

objective3_pfpr_pearson <-
  stats::cor.test(
    objective3_prevalence_primary$
      malaria_prevalence_percent,
    
    objective3_prevalence_primary$
      modelled_incidence_per_1000,
    
    method = "pearson"
  )


cat(
  "\n============================================================\n"
)

cat(
  "PEARSON CORRELATION: MAP PfPR VS MODELLED INCIDENCE\n"
)

cat(
  "============================================================\n"
)

print(
  objective3_pfpr_pearson
)


# ============================================================
# 9. SPEARMAN CORRELATION
# ============================================================

objective3_pfpr_spearman <-
  suppressWarnings(
    stats::cor.test(
      objective3_prevalence_primary$
        malaria_prevalence_percent,
      
      objective3_prevalence_primary$
        modelled_incidence_per_1000,
      
      method = "spearman",
      exact = FALSE
    )
  )


cat(
  "\n============================================================\n"
)

cat(
  "SPEARMAN CORRELATION: MAP PfPR VS MODELLED INCIDENCE\n"
)

cat(
  "============================================================\n"
)

print(
  objective3_pfpr_spearman
)


# ============================================================
# 10. CREATE CORRELATION SUMMARY TABLE
# ============================================================

objective3_pfpr_correlation_summary <-
  tibble::tibble(
    comparison =
      "MAP PfPR versus selected-model incidence",
    
    period =
      "2017-2024",
    
    observations =
      nrow(
        objective3_prevalence_primary
      ),
    
    counties =
      dplyr::n_distinct(
        objective3_prevalence_primary$
          county
      ),
    
    pearson_correlation =
      unname(
        objective3_pfpr_pearson$
          estimate
      ),
    
    pearson_p_value =
      objective3_pfpr_pearson$
      p.value,
    
    spearman_correlation =
      unname(
        objective3_pfpr_spearman$
          estimate
      ),
    
    spearman_p_value =
      objective3_pfpr_spearman$
      p.value
  )


cat(
  "\nPfPR and modelled-incidence correlation summary:\n"
)

print(
  objective3_pfpr_correlation_summary,
  width = Inf
)


# ============================================================
# 11. CREATE LONG-TERM COUNTY ENDEMICITY SUMMARY
# ============================================================

# This compares persistent county-level incidence burden
# against persistent MAP PfPR endemicity over 2017–2024.

objective3_county_endemicity_comparison <-
  objective3_prevalence_primary %>%
  dplyr::group_by(
    county
  ) %>%
  dplyr::summarise(
    years =
      dplyr::n(),
    
    mean_modelled_incidence_per_1000 =
      mean(
        modelled_incidence_per_1000,
        na.rm = TRUE
      ),
    
    median_modelled_incidence_per_1000 =
      stats::median(
        modelled_incidence_per_1000,
        na.rm = TRUE
      ),
    
    mean_pfpr_percent =
      mean(
        malaria_prevalence_percent,
        na.rm = TRUE
      ),
    
    median_pfpr_percent =
      stats::median(
        malaria_prevalence_percent,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  
  dplyr::arrange(
    dplyr::desc(
      mean_modelled_incidence_per_1000
    )
  )


cat(
  "\nLong-term county incidence and PfPR comparison:\n"
)

print(
  objective3_county_endemicity_comparison,
  n = Inf,
  width = Inf
)


# ============================================================
# 12. COUNTY-LEVEL CORRELATION OF LONG-TERM ENDEMICITY
# ============================================================

objective3_county_pfpr_spearman <-
  suppressWarnings(
    stats::cor.test(
      objective3_county_endemicity_comparison$
        mean_pfpr_percent,
      
      objective3_county_endemicity_comparison$
        mean_modelled_incidence_per_1000,
      
      method = "spearman",
      exact = FALSE
    )
  )


cat(
  "\n============================================================\n"
)

cat(
  "COUNTY-LEVEL LONG-TERM PfPR VS MODELLED INCIDENCE\n"
)

cat(
  "============================================================\n"
)

print(
  objective3_county_pfpr_spearman
)


# ============================================================
# 13. SCATTER PLOT: COUNTY-YEAR PfPR VS MODELLED INCIDENCE
# ============================================================

objective3_pfpr_incidence_scatter <-
  ggplot2::ggplot(
    objective3_prevalence_primary,
    ggplot2::aes(
      x = malaria_prevalence_percent,
      y = modelled_incidence_per_1000
    )
  ) +
  
  ggplot2::geom_point(
    alpha = 0.6,
    size = 2
  ) +
  
  ggplot2::geom_smooth(
    method = "loess",
    formula = y ~ x,
    se = TRUE
  ) +
  
  ggplot2::labs(
    title =
      "MAP parasite prevalence and modelled malaria incidence",
    
    subtitle =
      "County-year comparison, 2017–2024",
    
    x =
      "MAP P. falciparum parasite prevalence (%)",
    
    y =
      "Modelled malaria incidence per 1,000"
  ) +
  
  ggplot2::theme_minimal()


print(
  objective3_pfpr_incidence_scatter
)


# ============================================================
# 14. LONG-TERM COUNTY COMPARISON PLOT
# ============================================================

objective3_county_pfpr_incidence_plot <-
  ggplot2::ggplot(
    objective3_county_endemicity_comparison,
    ggplot2::aes(
      x = mean_pfpr_percent,
      y = mean_modelled_incidence_per_1000,
      label = county
    )
  ) +
  
  ggplot2::geom_point(
    size = 2.5
  ) +
  
  ggplot2::geom_text(
    nudge_y = 0.5,
    size = 3
  ) +
  
  ggplot2::labs(
    title =
      "Long-term malaria endemicity by county",
    
    subtitle =
      "Mean MAP PfPR versus mean modelled incidence, 2017–2024",
    
    x =
      "Mean MAP PfPR (%)",
    
    y =
      "Mean modelled incidence per 1,000"
  ) +
  
  ggplot2::theme_minimal()


print(
  objective3_county_pfpr_incidence_plot
)


# ============================================================
# 15. PREPARE 2024 DATA FOR SPATIAL COMPARISON
# ============================================================

# 2024 is used because it is the most recent year with a
# genuine MAP PfPR raster in the available dataset.

objective3_2024_endemicity <-
  objective3_prevalence_primary %>%
  dplyr::filter(
    year == 2024
  )


if (
  nrow(
    objective3_2024_endemicity
  ) != 12
) {
  warning(
    paste(
      "The 2024 comparison dataset does not contain",
      "exactly 12 counties."
    )
  )
}


objective3_2024_map_data <-
  objective3_counties_sf %>%
  dplyr::left_join(
    objective3_2024_endemicity %>%
      dplyr::select(
        county,
        modelled_incidence_per_1000,
        malaria_prevalence_percent
      ),
    by = "county"
  )


# ============================================================
# 16. MAP MODELLED MALARIA INCIDENCE FOR 2024
# ============================================================

objective3_2024_incidence_map <-
  ggplot2::ggplot(
    objective3_2024_map_data
  ) +
  
  ggplot2::geom_sf(
    ggplot2::aes(
      fill =
        modelled_incidence_per_1000
    ),
    linewidth = 0.4
  ) +
  
  ggplot2::geom_sf_text(
    ggplot2::aes(
      label = county
    ),
    size = 2.7
  ) +
  
  ggplot2::labs(
    title =
      "Modelled malaria incidence in 2024",
    
    subtitle =
      "Selected Objective 3 Bayesian model",
    
    fill =
      "Incidence\nper 1,000"
  ) +
  
  ggplot2::theme_minimal()


print(
  objective3_2024_incidence_map
)


# ============================================================
# 17. MAP MAP PfPR FOR 2024
# ============================================================

objective3_2024_pfpr_map <-
  ggplot2::ggplot(
    objective3_2024_map_data
  ) +
  
  ggplot2::geom_sf(
    ggplot2::aes(
      fill =
        malaria_prevalence_percent
    ),
    linewidth = 0.4
  ) +
  
  ggplot2::geom_sf_text(
    ggplot2::aes(
      label = county
    ),
    size = 2.7
  ) +
  
  ggplot2::labs(
    title =
      "MAP P. falciparum parasite prevalence in 2024",
    
    subtitle =
      "Population-weighted county PfPR",
    
    fill =
      "PfPR (%)"
  ) +
  
  ggplot2::theme_minimal()


print(
  objective3_2024_pfpr_map
)


# ============================================================
# 18. SAVE PART N TABLES
# ============================================================

readr::write_csv(
  objective3_prevalence_annual,
  file.path(
    model_folder,
    "objective3_annual_modelled_incidence_and_pfpr.csv"
  )
)


readr::write_csv(
  objective3_prevalence_primary,
  file.path(
    model_folder,
    "objective3_primary_pfpr_comparison_2017_2024.csv"
  )
)


readr::write_csv(
  objective3_pfpr_correlation_summary,
  file.path(
    model_folder,
    "objective3_pfpr_incidence_correlation_summary.csv"
  )
)


readr::write_csv(
  objective3_county_endemicity_comparison,
  file.path(
    model_folder,
    "objective3_county_endemicity_comparison.csv"
  )
)


# ============================================================
# 19. SAVE PART N PLOTS
# ============================================================

ggplot2::ggsave(
  filename =
    file.path(
      plots_folder,
      "objective3_pfpr_vs_modelled_incidence_scatter.png"
    ),
  
  plot =
    objective3_pfpr_incidence_scatter,
  
  width = 8,
  height = 6,
  dpi = 300
)


ggplot2::ggsave(
  filename =
    file.path(
      plots_folder,
      "objective3_county_pfpr_vs_incidence.png"
    ),
  
  plot =
    objective3_county_pfpr_incidence_plot,
  
  width = 8,
  height = 6,
  dpi = 300
)


ggplot2::ggsave(
  filename =
    file.path(
      plots_folder,
      "objective3_2024_modelled_incidence_map.png"
    ),
  
  plot =
    objective3_2024_incidence_map,
  
  width = 9,
  height = 7,
  dpi = 300
)


ggplot2::ggsave(
  filename =
    file.path(
      plots_folder,
      "objective3_2024_pfpr_map.png"
    ),
  
  plot =
    objective3_2024_pfpr_map,
  
  width = 9,
  height = 7,
  dpi = 300
)


# ============================================================
# 20. CONFIRM PART N OUTPUTS
# ============================================================

objective3_part_n_output_check <-
  tibble::tibble(
    output = c(
      "Annual incidence and PfPR table",
      "Primary 2017-2024 comparison",
      "Correlation summary",
      "County endemicity comparison",
      "PfPR-incidence scatter plot",
      "County endemicity plot",
      "2024 incidence map",
      "2024 PfPR map"
    ),
    
    saved_successfully = c(
      file.exists(
        file.path(
          model_folder,
          "objective3_annual_modelled_incidence_and_pfpr.csv"
        )
      ),
      
      file.exists(
        file.path(
          model_folder,
          "objective3_primary_pfpr_comparison_2017_2024.csv"
        )
      ),
      
      file.exists(
        file.path(
          model_folder,
          "objective3_pfpr_incidence_correlation_summary.csv"
        )
      ),
      
      file.exists(
        file.path(
          model_folder,
          "objective3_county_endemicity_comparison.csv"
        )
      ),
      
      file.exists(
        file.path(
          plots_folder,
          "objective3_pfpr_vs_modelled_incidence_scatter.png"
        )
      ),
      
      file.exists(
        file.path(
          plots_folder,
          "objective3_county_pfpr_vs_incidence.png"
        )
      ),
      
      file.exists(
        file.path(
          plots_folder,
          "objective3_2024_modelled_incidence_map.png"
        )
      ),
      
      file.exists(
        file.path(
          plots_folder,
          "objective3_2024_pfpr_map.png"
        )
      )
    )
  )


cat(
  "\nPart N output-file check:\n"
)

print(
  objective3_part_n_output_check,
  n = Inf,
  width = Inf
)


if (
  any(
    objective3_part_n_output_check$
    saved_successfully != TRUE
  )
) {
  warning(
    "At least one Part N output file was not saved successfully."
  )
}






