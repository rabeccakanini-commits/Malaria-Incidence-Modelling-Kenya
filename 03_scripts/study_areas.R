# ============================================================
# STUDY AREA MAP
#
# - 12 study counties displayed and labelled
# - Counties classified using malaria-burden strata
# - Classification based on Kenya Malaria Strategy 2023-2027
# - Adjusted incidence median (IQR) shown in legend
# - Non-study counties shown in grey
# ============================================================

library(sf)
library(dplyr)
library(ggplot2)
library(tibble)
library(grid)

sf::sf_use_s2(FALSE)

setwd("~/Malaria_Project")


# ============================================================
# 1. READ KENYA COUNTY SHAPEFILE
# ============================================================

shapefile_path <-
  "01_raw_data/shapefiles/kenya_counties/ken_admin1.shp"

kenya_counties <- st_read(
  shapefile_path,
  quiet = TRUE
) %>%
  mutate(
    county = as.character(adm1_name)
  )


# ============================================================
# 2. DEFINE STUDY COUNTIES AND MALARIA-BURDEN CLASSES
# Kenya Malaria Strategy 2023-2027, Table 4
# ============================================================

burden_classification <- tribble(
  
  ~county,             ~burden_class,
  
  "Kirinyaga",         "Very low burden",
  
  "Isiolo",            "Low burden",
  "Marsabit",          "Low burden",
  
  "Elgeyo-Marakwet",   "Moderate burden",
  
  "Baringo",           "Moderate to high burden",
  "Kilifi",            "Moderate to high burden",
  "Kisii",             "Moderate to high burden",
  
  "Kwale",             "High burden",
  "Turkana",           "High burden",
  "West Pokot",        "High burden",
  
  "Kisumu",            "Very high burden",
  "Migori",            "Very high burden"
)


# ============================================================
# 3. CHECK COUNTY NAMES
# ============================================================

unmatched_counties <- setdiff(
  burden_classification$county,
  kenya_counties$county
)

if (length(unmatched_counties) > 0) {
  
  warning(
    "The following study counties were not matched: ",
    paste(
      unmatched_counties,
      collapse = ", "
    )
  )
  
} else {
  
  message(
    "All 12 study counties matched successfully."
  )
}


# ============================================================
# 4. JOIN BURDEN CLASSIFICATION TO COUNTY POLYGONS
# ============================================================

map_data <- kenya_counties %>%
  
  left_join(
    burden_classification,
    by = "county"
  ) %>%
  
  mutate(
    
    burden_class = if_else(
      is.na(burden_class),
      "Not study county",
      burden_class
    ),
    
    burden_class = factor(
      burden_class,
      
      levels = c(
        "Not study county",
        "Very low burden",
        "Low burden",
        "Moderate burden",
        "Moderate to high burden",
        "High burden",
        "Very high burden"
      )
    )
  )


# ============================================================
# 5. DEFINE MAP COLOURS
# ============================================================

burden_colours <- c(
  
  "Not study county" =
    "grey85",
  
  "Very low burden" =
    "#fee5d9",
  
  "Low burden" =
    "#fcbba1",
  
  "Moderate burden" =
    "#fc9272",
  
  "Moderate to high burden" =
    "#fb6a4a",
  
  "High burden" =
    "#de2d26",
  
  "Very high burden" =
    "#a50f15"
)


# ============================================================
# 6. DEFINE LEGEND LABELS
# Adjusted incidence values are median (IQR)
# ============================================================

burden_legend_labels <- c(
  
  "Not study county" =
    "Not a study county",
  
  "Very low burden" =
    "Very low: 2.0 (1.0–3.2)",
  
  "Low burden" =
    "Low: 11.0 (9.0–15.5)",
  
  "Moderate burden" =
    "Moderate: 54.0 (30.5–71.0)",
  
  "Moderate to high burden" =
    "Moderate to high: 95.0 (82.0–117.0)",
  
  "High burden" =
    "High: 474.0 (343.0–478.0)",
  
  "Very high burden" =
    "Very high: 748.0 (649.0–850.0)"
)


# ============================================================
# 7. CREATE COUNTY LABEL ANCHOR POINTS
# ============================================================

label_points_sf <- map_data %>%
  
  filter(
    burden_class != "Not study county"
  ) %>%
  
  st_point_on_surface()


anchor_coordinates <- st_coordinates(
  label_points_sf
)


label_points <- label_points_sf %>%
  
  st_drop_geometry() %>%
  
  mutate(
    
    anchor_x =
      anchor_coordinates[, 1],
    
    anchor_y =
      anchor_coordinates[, 2],
    
    label_text = case_when(
      
      county == "Elgeyo-Marakwet" ~
        "Elgeyo-\nMarakwet",
      
      county == "West Pokot" ~
        "West\nPokot",
      
      TRUE ~
        county
    )
  )


# ============================================================
# 8. ADJUST COUNTY LABEL POSITIONS
# ============================================================

label_points <- label_points %>%
  
  mutate(
    
    label_x = case_when(
      
      county == "Kisumu" ~
        anchor_x - 1.00,
      
      county == "Kisii" ~
        anchor_x - 1.05,
      
      county == "Migori" ~
        anchor_x - 1.10,
      
      county == "Elgeyo-Marakwet" ~
        anchor_x - 0.95,
      
      county == "West Pokot" ~
        anchor_x - 0.85,
      
      county == "Baringo" ~
        anchor_x + 0.85,
      
      county == "Kirinyaga" ~
        anchor_x + 0.90,
      
      county == "Isiolo" ~
        anchor_x + 0.80,
      
      county == "Kilifi" ~
        anchor_x + 0.80,
      
      county == "Kwale" ~
        anchor_x + 0.75,
      
      county == "Marsabit" ~
        anchor_x + 0.35,
      
      county == "Turkana" ~
        anchor_x - 0.25,
      
      TRUE ~
        anchor_x
    ),
    
    label_y = case_when(
      
      county == "Kisumu" ~
        anchor_y + 0.35,
      
      county == "Kisii" ~
        anchor_y - 0.05,
      
      county == "Migori" ~
        anchor_y - 0.40,
      
      county == "Elgeyo-Marakwet" ~
        anchor_y + 0.45,
      
      county == "West Pokot" ~
        anchor_y + 0.45,
      
      county == "Baringo" ~
        anchor_y - 0.15,
      
      county == "Kirinyaga" ~
        anchor_y + 0.15,
      
      county == "Isiolo" ~
        anchor_y + 0.15,
      
      county == "Kilifi" ~
        anchor_y + 0.20,
      
      county == "Kwale" ~
        anchor_y - 0.25,
      
      county == "Marsabit" ~
        anchor_y + 0.20,
      
      county == "Turkana" ~
        anchor_y + 0.25,
      
      TRUE ~
        anchor_y
    )
  )


# ============================================================
# 9. GET MAP LIMITS
# ============================================================

map_bbox <- st_bbox(
  map_data
)

x_min <- unname(
  map_bbox["xmin"]
)

x_max <- unname(
  map_bbox["xmax"]
)

y_min <- unname(
  map_bbox["ymin"]
)

y_max <- unname(
  map_bbox["ymax"]
)


# ============================================================
# 10. CREATE STUDY AREA MAP
# ============================================================

study_area_map <- ggplot() +
  
  # Draw all counties
  geom_sf(
    data = map_data,
    aes(
      fill = burden_class
    ),
    colour = "white",
    linewidth = 0.30
  ) +
  
  # Draw arrows from labels to counties
  geom_segment(
    data = label_points,
    
    aes(
      x = label_x,
      y = label_y,
      xend = anchor_x,
      yend = anchor_y
    ),
    
    colour = "black",
    linewidth = 0.25,
    
    arrow = arrow(
      length = unit(
        0.10,
        "cm"
      ),
      type = "closed"
    )
  ) +
  
  # Add county labels
  geom_label(
    data = label_points,
    
    aes(
      x = label_x,
      y = label_y,
      label = label_text
    ),
    
    size = 2.6,
    fontface = "bold",
    colour = "black",
    fill = "white",
    linewidth = 0.20,
    lineheight = 0.90,
    
    label.padding = unit(
      0.12,
      "lines"
    )
  ) +
  
  # Malaria burden colours and legend
  scale_fill_manual(
    
    values =
      burden_colours,
    
    breaks = c(
      "Not study county",
      "Very low burden",
      "Low burden",
      "Moderate burden",
      "Moderate to high burden",
      "High burden",
      "Very high burden"
    ),
    
    labels =
      burden_legend_labels,
    
    name =
      "Malaria burden classification\nAdjusted incidence, median (IQR)",
    
    drop = FALSE
  ) +
  
  # Titles
  labs(
    
    title =
      "Study Area: Selected Counties in Kenya"
    
  ) +
  
  # Map limits
  coord_sf(
    
    xlim = c(
      x_min - 1.20,
      x_max + 3.50
    ),
    
    ylim = c(
      y_min - 0.30,
      y_max + 0.30
    ),
    
    clip = "off",
    expand = FALSE
  ) +
  
  # Legend settings
  guides(
    
    fill = guide_legend(
      
      keyheight = unit(
        0.48,
        "cm"
      ),
      
      keywidth = unit(
        0.48,
        "cm"
      ),
      
      title.position =
        "top",
      
      title.hjust =
        0
    )
  ) +
  
  theme_minimal() +
  
  theme(
    
    axis.title =
      element_blank(),
    
    axis.text =
      element_blank(),
    
    axis.ticks =
      element_blank(),
    
    panel.grid =
      element_line(
        colour = "grey90",
        linewidth = 0.25
      ),
    
    plot.title =
      element_text(
        face = "bold",
        size = 15,
        hjust = 0.5
      ),
    
    plot.subtitle =
      element_text(
        size = 10,
        hjust = 0.5
      ),
    
    plot.caption =
      element_text(
        size = 8,
        hjust = 0
      ),
    
    legend.position =
      "right",
    
    legend.title =
      element_text(
        face = "bold",
        size = 9
      ),
    
    legend.text =
      element_text(
        size = 8
      ),
    
    legend.spacing.y =
      unit(
        0.08,
        "cm"
      ),
    
    plot.margin =
      margin(
        t = 10,
        r = 25,
        b = 10,
        l = 80
      )
  )


# ============================================================
# 11. DISPLAY MAP
# ============================================================

print(
  study_area_map
)


# ============================================================
# 12. CREATE OUTPUT DIRECTORY
# ============================================================

output_directory <-
  "04_outputs/objective1/figures"

if (!dir.exists(
  output_directory
)) {
  
  dir.create(
    output_directory,
    recursive = TRUE
  )
}


# ============================================================
# 13. SAVE MAP
# ============================================================

output_file <- file.path(
  output_directory,
  "study_area_map_malaria_burden_with_incidence_legend.png"
)


ggsave(
  
  filename =
    output_file,
  
  plot =
    study_area_map,
  
  width =
    12,
  
  height =
    7.5,
  
  dpi =
    300,
  
  bg =
    "white"
)


message(
  "Map saved to: ",
  output_file
)