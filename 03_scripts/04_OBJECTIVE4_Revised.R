# ============================================================
# OBJECTIVE 4
# Generate sub-national predictive malaria risk maps
# and identify high-risk counties
# ============================================================


# ============================================================
# 1. LOAD PACKAGES
# ============================================================

library(dplyr)
library(ggplot2)
library(sf)
library(readr)
library(stringr)


# ============================================================
# 2. DEFINE PROJECT PATHS
# ============================================================

project_root <- "/home/guest/Malaria_Project"

objective4_folder <- file.path(
  project_root,
  "04_results",
  "objective4"
)

dir.create(
  objective4_folder,
  recursive = TRUE,
  showWarnings = FALSE
)


# ============================================================
# 3. MAP COLOUR PALETTE
# ============================================================
# These colours are used ONLY for the maps.
# Graphs such as the incidence-vs-PfPR scatterplot
# retain their normal styling.
# ============================================================

map_palette <- c(
  "#99000D",  # very dark red
  "#EF3B2C",  # red
  "#FB6A4A",  # orange-red
  "#F4A582",  # peach
  "#FDDBC7"   # very light peach
)

non_study_colour <- "grey80"


# ============================================================
# 4. CONFIRM OBJECTIVE 3 OUTPUTS ALIGN
# ============================================================

stopifnot(
  nrow(objective3_data) ==
    nrow(selected_model_fitted)
)


# ============================================================
# 5. COMBINE OBJECTIVE 3 DATA WITH FITTED RESULTS
# ============================================================
# selected_model_fitted contains posterior fitted values
# from the final Objective 3 model.
# ============================================================

objective4_data <- objective3_data %>%
  bind_cols(
    selected_model_fitted
  )


# ============================================================
# 6. CALCULATE MODEL-PREDICTED MALARIA INCIDENCE
# ============================================================
#
# population_seeking_care is already available in
# objective3_data and was used in Objective 3.
#
# Therefore, we use it directly.
# ============================================================

objective4_data <- objective4_data %>%
  mutate(
    
    predicted_incidence_per_1000 =
      fitted_mean /
      population_seeking_care * 1000,
    
    lower_incidence_per_1000 =
      fitted_lower /
      population_seeking_care * 1000,
    
    median_incidence_per_1000 =
      fitted_median /
      population_seeking_care * 1000,
    
    upper_incidence_per_1000 =
      fitted_upper /
      population_seeking_care * 1000,
    
    uncertainty_width =
      upper_incidence_per_1000 -
      lower_incidence_per_1000
  )


# ============================================================
# 7. CHECK PREDICTED INCIDENCE
# ============================================================

objective4_data %>%
  summarise(
    
    minimum =
      min(
        predicted_incidence_per_1000,
        na.rm = TRUE
      ),
    
    median =
      median(
        predicted_incidence_per_1000,
        na.rm = TRUE
      ),
    
    mean =
      mean(
        predicted_incidence_per_1000,
        na.rm = TRUE
      ),
    
    maximum =
      max(
        predicted_incidence_per_1000,
        na.rm = TRUE
      )
  ) %>%
  print()


# ============================================================
# 8. SUMMARISE PREDICTED RISK BY COUNTY
# ============================================================

county_risk <- objective4_data %>%
  group_by(county) %>%
  summarise(
    
    number_of_quarters =
      n(),
    
    average_predicted_incidence =
      mean(
        predicted_incidence_per_1000,
        na.rm = TRUE
      ),
    
    median_predicted_incidence =
      median(
        predicted_incidence_per_1000,
        na.rm = TRUE
      ),
    
    average_lower_incidence =
      mean(
        lower_incidence_per_1000,
        na.rm = TRUE
      ),
    
    average_upper_incidence =
      mean(
        upper_incidence_per_1000,
        na.rm = TRUE
      ),
    
    average_uncertainty =
      mean(
        uncertainty_width,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )


# ============================================================
# 9. IDENTIFY HIGH-RISK COUNTIES
# ============================================================
#
# High risk = counties in the highest 25% of
# average predicted incidence among the study counties.
#
# This is a study-relative classification.
# ============================================================

high_risk_cutoff <- quantile(
  county_risk$average_predicted_incidence,
  probs = 0.75,
  na.rm = TRUE
)


county_risk <- county_risk %>%
  mutate(
    
    risk_rank =
      rank(
        -average_predicted_incidence,
        ties.method = "min"
      ),
    
    risk_category =
      if_else(
        average_predicted_incidence >=
          high_risk_cutoff,
        "High risk",
        "Lower risk"
      )
  ) %>%
  arrange(risk_rank)


cat(
  "\nHigh-risk cutoff:",
  round(
    high_risk_cutoff,
    2
  ),
  "cases per 1,000 population seeking care\n"
)


print(
  county_risk,
  n = Inf
)


# ============================================================
# 10. SUMMARISE MAP PfPR BY COUNTY
# ============================================================
#
# PfPR is used as SUPPORTING endemicity evidence.
#
# It does NOT determine:
# - predicted incidence
# - incidence ranking
# - high-risk classification
# ============================================================

county_pfpr <- objective3_county_endemicity_comparison %>%
  dplyr::select(
    county,
    mean_pfpr_percent,
    median_pfpr_percent
  )


# ============================================================
# 11. ADD PfPR TO COUNTY RISK RESULTS
# ============================================================

county_risk <- county_risk %>%
  left_join(
    county_pfpr,
    by = "county"
  ) %>%
  mutate(
    
    pfpr_rank =
      rank(
        -mean_pfpr_percent,
        ties.method = "min"
      )
  )


# ============================================================
# 12. CREATE FINAL COUNTY RISK TABLE
# ============================================================

final_county_risk <- county_risk %>%
  select(
    
    risk_rank,
    
    county,
    
    average_predicted_incidence,
    
    median_predicted_incidence,
    
    average_lower_incidence,
    
    average_upper_incidence,
    
    average_uncertainty,
    
    risk_category,
    
    mean_pfpr_percent,
    
    median_pfpr_percent,
    
    pfpr_rank
  ) %>%
  arrange(
    risk_rank
  )


print(
  final_county_risk,
  n = Inf
)


# ============================================================
# 13. COMPARE PREDICTED INCIDENCE WITH PfPR
# ============================================================
#
# This is a supporting comparison.
# It does not change the risk classification.
# ============================================================

incidence_pfpr_test <- cor.test(
  
  final_county_risk$
    average_predicted_incidence,
  
  final_county_risk$
    mean_pfpr_percent,
  
  method = "spearman",
  
  exact = FALSE
)


print(
  incidence_pfpr_test
)


# ============================================================
# 14. GRAPH: PREDICTED INCIDENCE VS PfPR
# ============================================================
#
# IMPORTANT:
# Map colours are NOT applied to this graph.
# ============================================================

incidence_pfpr_plot <- ggplot(
  final_county_risk,
  aes(
    x = mean_pfpr_percent,
    y = average_predicted_incidence,
    label = county
  )
) +
  
  geom_point(
    size = 3
  ) +
  
  geom_text(
    nudge_y = 8,
    size = 3,
    check_overlap = TRUE
  ) +
  
  labs(
    
    title =
      "Predicted Malaria Incidence and MAP PfPR",
    
    subtitle =
      "MAP PfPR2-10 shown as supporting endemicity evidence",
    
    x =
      "Mean population-weighted MAP PfPR2-10 (%)",
    
    y =
      "Predicted incidence per 1,000 population seeking care"
  ) +
  
  theme_minimal()


print(
  incidence_pfpr_plot
)


# ============================================================
# 15. LOAD THE FULL KENYA COUNTY SHAPEFILE
# ============================================================

kenya_counties <- st_read(
  
  file.path(
    project_root,
    "01_raw_data",
    "shapefiles",
    "kenya_counties",
    "ken_admin1.shp"
  ),
  
  quiet = TRUE
)


# Confirm that all 47 Kenya counties are present

cat(
  "\nNumber of counties in shapefile:",
  nrow(kenya_counties),
  "\n"
)


# ============================================================
# 16. CLEAN COUNTY NAMES
# ============================================================

clean_county_name <- function(x) {
  
  x %>%
    as.character() %>%
    str_to_lower() %>%
    str_replace_all("-", " ") %>%
    str_replace_all("_", " ") %>%
    str_replace_all("&", "and") %>%
    str_squish()
}


# adm1_name has already been confirmed as the
# correct county-name field in ken_admin1.shp.

kenya_counties <- kenya_counties %>%
  mutate(
    
    county_join =
      clean_county_name(
        adm1_name
      )
  )


final_county_risk <- final_county_risk %>%
  mutate(
    
    county_join =
      clean_county_name(
        county
      )
  )


# ============================================================
# 17. CHECK FOR UNMATCHED STUDY COUNTIES
# ============================================================

unmatched_counties <- final_county_risk %>%
  anti_join(
    
    kenya_counties %>%
      st_drop_geometry() %>%
      select(
        county_join
      ),
    
    by =
      "county_join"
  )


cat(
  "\nUnmatched study counties:\n"
)

print(
  unmatched_counties
)


# ============================================================
# 18. JOIN OBJECTIVE 4 RESULTS TO ALL 47 COUNTIES
# ============================================================

risk_map_data <- kenya_counties %>%
  left_join(
    
    final_county_risk,
    
    by =
      "county_join"
  ) %>%
  mutate(
    
    map_risk_category =
      case_when(
        
        is.na(risk_category) ~
          "Not included in study",
        
        risk_category ==
          "High risk" ~
          "High risk",
        
        TRUE ~
          "Lower risk"
      ),
    
    map_risk_category =
      factor(
        
        map_risk_category,
        
        levels = c(
          "High risk",
          "Lower risk",
          "Not included in study"
        )
      )
  )


# ============================================================
# 19. CHECK MAP JOIN
# ============================================================

cat(
  "\nCounty distribution after map join:\n"
)


risk_map_data %>%
  st_drop_geometry() %>%
  count(
    map_risk_category
  ) %>%
  print()


# Study counties should total 12.
# Remaining counties should be classified as
# "Not included in study".


# ============================================================
# 20. MAP 1: PREDICTED MALARIA INCIDENCE
# ============================================================

incidence_map <- ggplot(
  risk_map_data
) +
  
  geom_sf(
    aes(
      fill = average_predicted_incidence
    ),
    colour = "white",
    linewidth = 0.35
  ) +
  
  scale_fill_gradientn(
    colours = rev(map_palette),
    na.value = non_study_colour,
    name = "Predicted incidence\nper 1,000"
  ) +
  
  labs(
    title = "Average Predicted Malaria Incidence",
    subtitle = "Grey counties were not included in the study"
  ) +
  
  theme_void() +
  
  theme(
    legend.position = "right",
    
    plot.background = element_rect(
      fill = "white",
      colour = "white"
    ),
    
    panel.background = element_rect(
      fill = "white",
      colour = "white"
    ),
    
    legend.background = element_rect(
      fill = "white",
      colour = "white"
    ),
    
    legend.key = element_rect(
      fill = "white",
      colour = "white"
    )
  )

print(incidence_map)

# ============================================================
# 21. MAP 2: HIGH-RISK COUNTIES
# ============================================================

high_risk_map <- ggplot(
  risk_map_data
) +
  
  geom_sf(
    aes(
      fill = map_risk_category
    ),
    colour = "white",
    linewidth = 0.35
  ) +
  
  scale_fill_manual(
    values = c(
      "High risk" = "#99000D",
      "Lower risk" = "#F4A582",
      "Not included in study" = non_study_colour
    ),
    name = "Risk category",
    drop = FALSE
  ) +
  
  labs(
    title = "Predicted Malaria Risk Classification",
    subtitle = "High risk = highest quartile among the study counties"
  ) +
  
  theme_void() +
  
  theme(
    legend.position = "right",
    
    plot.background = element_rect(
      fill = "white",
      colour = "white"
    ),
    
    panel.background = element_rect(
      fill = "white",
      colour = "white"
    ),
    
    legend.background = element_rect(
      fill = "white",
      colour = "white"
    ),
    
    legend.key = element_rect(
      fill = "white",
      colour = "white"
    )
  )

print(
  high_risk_map
)

# ============================================================
# 22. MAP 3: PREDICTION UNCERTAINTY
# ============================================================

uncertainty_map <- ggplot(
  risk_map_data
) +
  
  geom_sf(
    aes(
      fill = average_uncertainty
    ),
    colour = "white",
    linewidth = 0.35
  ) +
  
  scale_fill_gradientn(
    colours = rev(map_palette),
    na.value = non_study_colour,
    name = "Mean quarterly\n95% CrI width"
  ) +
  
  labs(
    title = "Uncertainty in Predicted Malaria Incidence"
  ) +
  
  theme_void() +
  
  theme(
    legend.position = "right",
    
    plot.background = element_rect(
      fill = "white",
      colour = "white"
    ),
    
    panel.background = element_rect(
      fill = "white",
      colour = "white"
    ),
    
    legend.background = element_rect(
      fill = "white",
      colour = "white"
    ),
    
    legend.key = element_rect(
      fill = "white",
      colour = "white"
    )
  )

print(
  uncertainty_map
)

# ============================================================
# 23. MAP 4: MAP PfPR
# ============================================================

pfpr_map <- ggplot(
  risk_map_data
) +
  
  geom_sf(
    aes(
      fill = mean_pfpr_percent
    ),
    colour = "white",
    linewidth = 0.35
  ) +
  
  scale_fill_gradientn(
    colours = rev(map_palette),
    na.value = non_study_colour,
    name = "MAP PfPR2-10 (%)"
  ) +
  
  labs(
    title = "Population-Weighted Malaria Parasite Prevalence",
    subtitle = "MAP PfPR2-10 shown as supporting endemicity evidence"
  ) +
  
  theme_void() +
  
  theme(
    legend.position = "right",
    
    plot.background = element_rect(
      fill = "white",
      colour = "white"
    ),
    
    panel.background = element_rect(
      fill = "white",
      colour = "white"
    ),
    
    legend.background = element_rect(
      fill = "white",
      colour = "white"
    ),
    
    legend.key = element_rect(
      fill = "white",
      colour = "white"
    )
  )

print(
  pfpr_map
)


# ============================================================
# 24. SAVE OBJECTIVE 4 TABLES
# ============================================================

write_csv(
  
  objective4_data,
  
  file.path(
    objective4_folder,
    "objective4_county_quarter_predictions.csv"
  )
)


write_csv(
  
  final_county_risk,
  
  file.path(
    objective4_folder,
    "objective4_county_risk_summary.csv"
  )
)


# ============================================================
# 25. SAVE MAP 1
# ============================================================

ggsave(
  
  filename =
    file.path(
      objective4_folder,
      "map_predicted_incidence.png"
    ),
  
  plot =
    incidence_map,
  
  width = 8,
  height = 8,
  dpi = 300,
  bg = "white"
)


# ============================================================
# 26. SAVE MAP 2
# ============================================================

ggsave(
  filename =
    file.path(
      objective4_folder,
      "map_high_risk_counties.png"
    ),
  
  plot = high_risk_map,
  
  width = 8,
  height = 8,
  dpi = 300,
  bg = "white"
)

# ============================================================
# 27. SAVE MAP 3
# ============================================================

ggsave(
  filename =
    file.path(
      objective4_folder,
      "map_prediction_uncertainty.png"
    ),
  
  plot = uncertainty_map,
  
  width = 8,
  height = 8,
  dpi = 300,
  bg = "white"
)


# ============================================================
# 28. SAVE MAP 4
# ============================================================

ggsave(
  filename =
    file.path(
      objective4_folder,
      "map_pfpr.png"
    ),
  
  plot = pfpr_map,
  
  width = 8,
  height = 8,
  dpi = 300,
  bg = "white"
)


# ============================================================
# 29. SAVE INCIDENCE-PfPR GRAPH
# ============================================================
#
# This graph does NOT use the map colour palette.
# ============================================================

ggsave(
  
  filename =
    file.path(
      objective4_folder,
      "plot_incidence_vs_pfpr.png"
    ),
  
  plot =
    incidence_pfpr_plot,
  
  width =
    8,
  
  height =
    6,
  
  dpi =
    300
)


# ============================================================
# 30. FINAL COMPLETION MESSAGE
# ============================================================

cat(
  "\n============================================================\n"
)

cat(
  "OBJECTIVE 4 COMPLETED SUCCESSFULLY\n"
)

cat(
  "============================================================\n"
)

cat(
  "\nHigh-risk cutoff:",
  round(
    high_risk_cutoff,
    2
  ),
  "cases per 1,000 population seeking care.\n"
)

cat(
  "\nOutputs saved in:\n",
  objective4_folder,
  "\n"
)