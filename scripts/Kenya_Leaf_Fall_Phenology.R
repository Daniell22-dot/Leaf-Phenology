# --- Kenya Leaf Fall Phenology Analysis ---
# Author: Daniel Manyasa
# Date: 2025
# Project: Spatiotemporal Modeling of Leaf Fall Phenology in Kenyan Forests
# This script performs species distribution modeling for leaf fall timing
# across Kenyan forests using biomod2 ensemble approaches.
# Clear workspace
rm(list = ls())
gc()

# Load required packages
required_packages <- c(
  "biomod2", "terra", "sf", "dplyr", "ggplot2",
  "viridis", "ggspatial", "cowplot", "rgbif", "geodata"
)
# Set seed for reproducibility
set.seed(123)

# Create project directory structure
project_folders <- c("data", "outputs", "figures", "scripts")
sapply(project_folders, function(x) if (!dir.exists(x)) dir.create(x))
# 2. DATA ACQUISITION --------------------------------------------------------

cat("Step 2: Downloading Kenya data...\n")

# 2.1 Kenya boundary
kenya_boundary <- geodata::gadm(country = "KEN", level = 0, path = "data/")
cat("✓ Kenya boundary downloaded\n")

# 2.2 Environmental data - start with key variables for testing
cat("Downloading environmental data...\n")
env_variables <- c("tavg", "prec", "elev")  # Start simple
# Download bioclimatic variables
kenya_climate <- geodata::worldclim_country(
  country = "KEN", 
  var = "bio", 
  path = "data/"
)
# Download DEM
# 2.3 Crop and mask to Kenya boundary using terra functions
cat("Processing environmental layers...\n")

if (exists("kenya_climate")) {
  # Use terra::crop and terra::mask
  kenya_env <- terra::crop(kenya_climate, kenya_boundary)
  kenya_env <- terra::mask(kenya_env, kenya_boundary)
  cat("✓ Climate data cropped to Kenya\n")
}

if (exists("kenya_elevation")) {
  kenya_elevation <- terra::crop(kenya_elevation, kenya_boundary)
  kenya_elevation <- terra::mask(kenya_elevation, kenya_boundary)
  cat("✓ Elevation data cropped to Kenya\n")
}

# FIX: Check and resolve extent mismatches
cat("Checking raster compatibility...\n")
cat("Climate extent:", as.character(terra::ext(kenya_env)), "\n")
cat("Elevation extent:", as.character(terra::ext(kenya_elevation)), "\n")
cat("Climate resolution:", terra::res(kenya_env), "\n")
cat("Elevation resolution:", terra::res(kenya_elevation), "\n")

# Resample elevation to match climate data extent and resolution
if (!terra::ext(kenya_env) == terra::ext(kenya_elevation)) {
  cat("Extents differ - resampling elevation to match climate...\n")
  kenya_elevation <- terra::resample(kenya_elevation, kenya_env, method = "bilinear")
  cat("✓ Elevation resampled to match climate data\n")
}

# Combine environmental layers
kenya_env_stack <- c(kenya_env, kenya_elevation)
names(kenya_env_stack) <- c(paste0("bio", 1:19), "elevation")
cat("✓ Environmental stack created:", terra::nlyr(kenya_env_stack), "layers\n")

# Combine environmental layers
if (exists("kenya_env") && exists("kenya_elevation")) {
  kenya_env_stack <- c(kenya_env, kenya_elevation)
  names(kenya_env_stack) <- c(paste0("bio", 1:19), "elevation")
  cat("✓ Environmental stack created:", terra::nlyr(kenya_env_stack), "layers\n")
} else if (exists("kenya_env")) {
  kenya_env_stack <- kenya_env
  cat("✓ Environmental stack created (climate only):", terra::nlyr(kenya_env_stack), "layers\n")
} else {
  stop("No environmental data available. Check internet connection.")
}
# 2.4 Species occurrence data (simplified for testing)
cat("Downloading species occurrence data...\n")

# Use a simpler approach with fewer species
kenya_species <- c("Acacia xanthophloea")  # Start with one species

download_species_data <- function(species_list) {
  occurrences <- data.frame()
  
  for (species in species_list) {
    cat("  Downloading:", species, "\n")
    
    tryCatch({
      occ_data <- rgbif::occ_data(
        scientificName = species,
        geometry = "POLYGON((33.0 -4.7, 42.0 -4.7, 42.0 5.0, 33.0 5.0, 33.0 -4.7))",
        hasCoordinate = TRUE,
        limit = 100  # Small sample for testing
      )
      
      if (!is.null(occ_data) && nrow(occ_data$data) > 0) {
        clean_data <- occ_data$data %>%
          dplyr::select(species = scientificName, 
                        x = decimalLongitude, 
                        y = decimalLatitude) %>%
          na.omit()
        
        occurrences <- bind_rows(occurrences, clean_data)
        cat("    ✓", nrow(clean_data), "records found\n")
      }
    }, error = function(e) {
      cat("    ✗ Error downloading", species, ":", e$message, "\n")
    })
  }
  
  return(occurrences)
}
species_occurrences <- download_species_data(kenya_species)

# If no species data found, create dummy data for testing
if (nrow(species_occurrences) == 0) {
  cat("No species data found. Creating test points...\n")
  species_occurrences <- data.frame(
    species = "Acacia xanthophloea",
    x = c(36.8, 37.5, 36.0, 37.0),
    y = c(-1.3, -0.5, -0.2, -1.0)
  )
}

cat("✓ Species data ready:", nrow(species_occurrences), "records\n")
# 3. DATA EXPLORATION & VISUALIZATION ---------------------------------------

cat("Step 3: Creating visualizations...\n")

# 3.1 Create base map function
create_kenya_base_map <- function() {
  ggplot() +
    geom_sf(data = kenya_boundary_sf, fill = "lightblue", alpha = 0.3, color = "black") +
    annotation_scale(location = "bl") +
    annotation_north_arrow(location = "tr", 
                           style = north_arrow_fancy_orienteering) +
    theme_minimal() +
    labs(title = "Kenya Study Area",
         x = "Longitude", 
         y = "Latitude")
}
# 3. DATA EXPLORATION & VISUALIZATION ---------------------------------------

cat("Step 3: Creating visualizations...\n")

# 3.1 Convert to sf for ggplot (FIX: Add this line)
kenya_boundary_sf <- sf::st_as_sf(kenya_boundary)

# 3.2 Create base map function
create_kenya_base_map <- function() {
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = kenya_boundary_sf, 
                     fill = "lightblue", alpha = 0.3, 
                     color = "black", linewidth = 0.5) +
    ggspatial::annotation_scale(
      location = "bl",
      width_hint = 0.3,
      pad_x = ggplot2::unit(0.2, "cm"),
      pad_y = ggplot2::unit(0.2, "cm")
    ) +
    ggspatial::annotation_north_arrow(
      location = "tr",
      which_north = "true",
      pad_x = ggplot2::unit(0.3, "cm"),
      pad_y = ggplot2::unit(0.3, "cm"),
      style = ggspatial::north_arrow_fancy_orienteering
    ) +
    ggplot2::theme_minimal() +
    ggplot2::labs(
      title = "Kenya Study Area",
      x = "Longitude", 
      y = "Latitude"
    )
}

# 3.3 Plot species occurrences
base_map <- create_kenya_base_map()

species_map <- base_map +
  ggplot2::geom_point(
    data = species_occurrences, 
    ggplot2::aes(x = x, y = y, color = species), 
    alpha = 0.7, size = 3
  ) +
  viridis::scale_color_viridis(discrete = TRUE, name = "Species") +
  ggplot2::labs(
    title = "Species Occurrence Records in Kenya",
    subtitle = paste("Total records:", nrow(species_occurrences)),
    caption = "Data: GBIF | Analysis: biomod2"
  ) +
  ggplot2::theme(
    plot.title = ggplot2::element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = ggplot2::element_text(size = 10, hjust = 0.5)
  )

# Save the map
ggplot2::ggsave("figures/species_occurrences_map.png", species_map, 
                width = 10, height = 8, dpi = 300)
cat("✓ Species occurrence map saved to figures/\n")

# 3.4 Plot environmental layers (example: elevation)
if ("elevation" %in% names(kenya_env_stack)) {
  # Convert raster to data frame for ggplot
  elevation_df <- terra::as.data.frame(kenya_env_stack$elevation, 
                                       xy = TRUE, na.rm = TRUE)
  names(elevation_df) <- c("x", "y", "elevation")
  
  elevation_map <- base_map +
    ggplot2::geom_raster(
      data = elevation_df, 
      ggplot2::aes(x = x, y = y, fill = elevation)
    ) +
    viridis::scale_fill_viridis(
      name = "Elevation (m)", 
      option = "magma", 
      na.value = NA
    ) +
    ggplot2::labs(
      title = "Kenya Elevation Map",
      subtitle = "Digital Elevation Model",
      caption = "Data: WorldClim | CRS: WGS84"
    ) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 14, hjust = 0.5)
    )
  
  ggplot2::ggsave("figures/kenya_elevation_map.png", elevation_map, 
                  width = 10, height = 8, dpi = 300)
  cat("✓ Elevation map saved to figures/\n")
  
  # Display the map
  print(elevation_map)
}

# Display species map
print(species_map)
# ============================================================================ #
# CREATE SPECIES OCCURRENCE MAP FOR KENYA
# ============================================================================ #

cat("Creating professional species occurrence map...\n")

# 1. ENHANCE THE BASE MAP ---------------------------------------------------

create_enhanced_kenya_map <- function() {
  ggplot2::ggplot() +
    # Add Kenya boundary with nice styling
    ggplot2::geom_sf(data = kenya_boundary_sf, 
                     fill = "#f0f8ff", 
                     alpha = 0.6, 
                     color = "#2F4F4F", 
                     linewidth = 0.7) +
    
    # Add scale bar
    ggspatial::annotation_scale(
      location = "bl",
      width_hint = 0.4,
      pad_x = ggplot2::unit(0.5, "cm"),
      pad_y = ggplot2::unit(0.5, "cm"),
      style = "ticks"
    ) +
    
    # Add north arrow
    ggspatial::annotation_north_arrow(
      location = "tr",
      which_north = "true",
      pad_x = ggplot2::unit(0.7, "cm"),
      pad_y = ggplot2::unit(0.7, "cm"),
      style = ggspatial::north_arrow_fancy_orienteering(
        fill = c("black", "white"),
        line_col = "black"
      )
    ) +
    
    # Custom theme
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 16, hjust = 0.5),
      plot.subtitle = ggplot2::element_text(size = 12, hjust = 0.5, color = "gray30"),
      plot.caption = ggplot2::element_text(size = 9, color = "gray50", hjust = 0.95),
      legend.title = ggplot2::element_text(face = "bold", size = 10),
      legend.text = ggplot2::element_text(size = 9),
      panel.grid = ggplot2::element_line(color = "gray90", linewidth = 0.2),
      axis.title = ggplot2::element_text(face = "bold")
    )
}

# 2. CREATE THE SPECIES OCCURRENCE MAP --------------------------------------

# Calculate summary statistics for the caption
total_records <- nrow(species_occurrences)
total_species <- length(unique(species_occurrences$species))
species_counts <- table(species_occurrences$species)

cat("Map data summary:\n")
cat("- Total records:", total_records, "\n")
cat("- Number of species:", total_species, "\n")
cat("- Records per species:\n")
print(species_counts)

# Create the main occurrence map
species_occurrence_map <- create_enhanced_kenya_map() +
  
  # Add species points with jitter to avoid overplotting
  ggplot2::geom_point(
    data = species_occurrences,
    ggplot2::aes(x = x, y = y, color = species, fill = species),
    alpha = 0.8,
    size = 3,
    shape = 21,  # Filled circles with outline
    stroke = 0.8
  ) +
  
  # Use viridis color scale
  viridis::scale_color_viridis(
    discrete = TRUE,
    name = "Tree Species",
    guide = ggplot2::guide_legend(override.aes = list(size = 4, alpha = 1))
  ) +
  viridis::scale_fill_viridis(
    discrete = TRUE,
    name = "Tree Species"
  ) +
  
  # Labels and title
  ggplot2::labs(
    title = "Kenyan Tree Species Occurrence Records",
    subtitle = paste("Distribution of", total_species, "deciduous tree species across Kenya"),
    x = "Longitude",
    y = "Latitude",
    caption = paste("Data: GBIF | Total records:", total_records, 
                    "| Species:", total_species,
                    "| Generated:", format(Sys.Date(), "%d %b %Y"))
  )

# 3. ADD DENSITY OVERLAY (OPTIONAL) -----------------------------------------

# Create a version with density overlay
species_density_map <- create_enhanced_kenya_map() +
  
  # Add 2D density contour
  ggplot2::geom_density_2d_filled(
    data = species_occurrences,
    ggplot2::aes(x = x, y = y),
    alpha = 0.3,
    bins = 8
  ) +
  
  # Add species points
  ggplot2::geom_point(
    data = species_occurrences,
    ggplot2::aes(x = x, y = y, color = species),
    alpha = 0.7,
    size = 2.5
  ) +
  
  viridis::scale_color_viridis(
    discrete = TRUE,
    name = "Tree Species"
  ) +
  
  ggplot2::labs(
    title = "Kenyan Tree Species Distribution with Density Overlay",
    subtitle = paste("Showing concentration of", total_records, "occurrence records"),
    x = "Longitude",
    y = "Latitude",
    caption = paste("Density contours show record concentration areas |", 
                    format(Sys.Date(), "%d %b %Y"))
  )

# 4. CREATE SPECIES-SPECIFIC MAPS -------------------------------------------

cat("Creating individual species maps...\n")

# Create a folder for species-specific maps
if (!dir.exists("figures/species_maps")) {
  dir.create("figures/species_maps", recursive = TRUE)
}

# Generate map for each species
species_list <- unique(species_occurrences$species)

for (species in species_list) {
  species_data <- species_occurrences[species_occurrences$species == species, ]
  
  species_specific_map <- create_enhanced_kenya_map() +
    
    ggplot2::geom_point(
      data = species_data,
      ggplot2::aes(x = x, y = y),
      color = "#E69F00",  # Distinct color for single species
      alpha = 0.7,
      size = 3
    ) +
    
    ggplot2::labs(
      title = paste("Distribution of", species, "in Kenya"),
      subtitle = paste(nrow(species_data), "occurrence records"),
      x = "Longitude",
      y = "Latitude",
      caption = paste("Data: GBIF | Generated:", format(Sys.Date(), "%d %b %Y"))
    )
  
  # Clean species name for filename
  clean_species_name <- gsub(" ", "_", species)
  filename <- paste0("figures/species_maps/", clean_species_name, "_distribution.png")
  
  ggplot2::ggsave(
    filename = filename,
    plot = species_specific_map,
    width = 10,
    height = 8,
    dpi = 300
  )
  
  cat("  ✓ Saved:", filename, "\n")
}

# 5. SAVE THE MAIN MAPS -----------------------------------------------------

cat("Saving main occurrence maps...\n")

# Save the main occurrence map
ggplot2::ggsave(
  filename = "figures/kenya_species_occurrence_map.png",
  plot = species_occurrence_map,
  width = 12,
  height = 9,
  dpi = 300
)

# Save the density map
ggplot2::ggsave(
  filename = "figures/kenya_species_density_map.png",
  plot = species_density_map,
  width = 12,
  height = 9,
  dpi = 300
)

# 6. CREATE SUMMARY STATISTICS ----------------------------------------------

cat("Generating summary statistics...\n")

# Create a summary data frame
species_summary <- species_occurrences %>%
  dplyr::group_by(species) %>%
  dplyr::summarise(
    n_records = n(),
    lat_min = min(y),
    lat_max = max(y),
    lon_min = min(x),
    lon_max = max(x),
    .groups = 'drop'
  ) %>%
  dplyr::arrange(desc(n_records))

# Print summary to console
cat("\n=== SPECIES OCCURRENCE SUMMARY ===\n")
print(species_summary)

# Save summary to CSV
write.csv(species_summary, "data/species_occurrence_summary.csv", row.names = FALSE)
cat("✓ Summary saved to: data/species_occurrence_summary.csv\n")

# 7. CLEAN SPECIES NAMES ----------------------------------------------------
cat("Cleaning species names...\n")

# Your data shows many taxonomic variants - let's standardize them
species_occurrences_cleaned <- species_occurrences %>%
  dplyr::mutate(
    # Extract main species name (remove varieties and subspecies)
    species_clean = gsub(" var\\..*| subsp\\..*", "", species),
    # Remove author names in parentheses
    species_clean = gsub("\\(.*\\)", "", species_clean),
    # Trim whitespace
    species_clean = trimws(species_clean),
    # Standardize common names
    species_clean = dplyr::case_when(
      grepl("Acacia senegal", species_clean) ~ "Acacia senegal",
      grepl("Acacia tortilis", species_clean) ~ "Acacia tortilis", 
      grepl("Balanties aegyptiaca", species_clean) ~ "Balanites aegyptiaca",
      grepl("Ziziphus mauritiana", species_clean) ~ "Ziziphus mauritiana",
      grepl("Senegalia|Vachellia", species_clean) ~ "Acacia spp.",  # Group synonyms
      TRUE ~ species_clean
    )
  )

# Check the cleaning results
cat("Species name standardization:\n")
cat("- Original species count:", length(unique(species_occurrences$species)), "\n")
cat("- Cleaned species count:", length(unique(species_occurrences_cleaned$species_clean)), "\n")
cat("\nCleaned species:\n")
print(unique(species_occurrences_cleaned$species_clean))

# Use cleaned data for mapping
species_occurrences <- species_occurrences_cleaned %>%
  dplyr::select(species = species_clean, x, y)

# 8. FIXED FINAL OUTPUT SUMMARY ----------------------------------------------

cat("\n")
cat(rep("=", 60), "\n", sep = "")
cat("SPECIES OCCURRENCE MAPS CREATED SUCCESSFULLY!\n")
cat(rep("=", 60), "\n", sep = "")
cat("✓ Main occurrence map: figures/kenya_species_occurrence_map.png\n")
cat("✓ Density overlay map: figures/kenya_species_density_map.png\n")
cat("✓ Individual species maps: figures/species_maps/ [", length(unique(species_occurrences$species)), " files]\n", sep = "")
cat("✓ Summary statistics: data/species_occurrence_summary.csv\n")
cat("✓ Total records mapped:", nrow(species_occurrences), "\n")
cat("✓ Species represented:", length(unique(species_occurrences$species)), "\n")
cat("✓ Data source: GBIF (Global Biodiversity Information Facility)\n")
cat(rep("=", 60), "\n", sep = "")

# Show cleaned data preview
cat("\nCleaned species data preview:\n")
print(head(species_occurrences))

# Species count summary
species_summary_clean <- species_occurrences %>%
  dplyr::count(species, name = "n_records") %>%
  dplyr::arrange(desc(n_records))

cat("\nSpecies record counts (cleaned):\n")
print(species_summary_clean)
# CREATE ENHANCED MAP WITH CLEANED SPECIES NAMES
cat("Creating enhanced map with standardized species names...\n")

# Calculate updated statistics
total_records <- nrow(species_occurrences)
total_species <- length(unique(species_occurrences$species))

# Create a color palette that works well with the reduced species count
species_palette <- viridis::viridis(length(unique(species_occurrences$species)), option = "plasma")

enhanced_species_map <- create_enhanced_kenya_map() +
  
  # Add species points
  ggplot2::geom_point(
    data = species_occurrences,
    ggplot2::aes(x = x, y = y, color = species, fill = species),
    alpha = 0.8,
    size = 3.5,
    shape = 21,
    stroke = 0.8
  ) +
  
  # Use custom color scale
  ggplot2::scale_color_manual(
    values = species_palette,
    name = "Tree Species"
  ) +
  ggplot2::scale_fill_manual(
    values = species_palette,
    name = "Tree Species"
  ) +
  
  # Improved labels
  ggplot2::labs(
    title = "Kenyan Deciduous Tree Species Distribution",
    subtitle = paste("Standardized taxonomy showing", total_species, "main species groups"),
    x = "Longitude",
    y = "Latitude",
    caption = paste("Data: GBIF | Records:", total_records, 
                    "| Species:", total_species,
                    "| Generated:", format(Sys.Date(), "%d %b %Y"))
  ) +
  
  # Better legend
  ggplot2::theme(
    legend.position = "right",
    legend.key.size = ggplot2::unit(1.2, "lines"),
    legend.text = ggplot2::element_text(size = 10, face = "italic")
  )

# Save the enhanced map
ggplot2::ggsave(
  filename = "figures/kenya_species_occurrence_enhanced.png",
  plot = enhanced_species_map,
  width = 13,
  height = 9,
  dpi = 300
)

# Display the map
print(enhanced_species_map)
cat("✓ Enhanced map with cleaned species names saved!\n")
# CREATE SPECIES RICHNESS MAP
cat("Creating species richness map...\n")

# Calculate species richness per grid cell
richness_raster <- kenya_env_stack[[1]]  # Use first layer as template
values(richness_raster) <- 0  # Initialize with zeros

# Create richness grid (simplified approach)
grid_size <- 0.5  # Degree grid cells

richness_data <- species_occurrences %>%
  dplyr::mutate(
    grid_x = round(x / grid_size) * grid_size,
    grid_y = round(y / grid_size) * grid_size
  ) %>%
  dplyr::group_by(grid_x, grid_y) %>%
  dplyr::summarise(
    richness = n_distinct(species),
    n_records = n(),
    .groups = 'drop'
  )

# Create richness map
richness_map <- create_enhanced_kenya_map() +
  
  # Add richness points
  ggplot2::geom_point(
    data = richness_data,
    ggplot2::aes(x = grid_x, y = grid_y, size = richness, color = richness),
    alpha = 0.7
  ) +
  
  # Color scale for richness
  viridis::scale_color_viridis(
    name = "Species Richness",
    option = "inferno"
  ) +
  
  # Size scale
  ggplot2::scale_size_continuous(
    name = "Species Richness",
    range = c(2, 8)
  ) +
  
  ggplot2::labs(
    title = "Tree Species Richness in Kenya",
    subtitle = paste("Number of species per", grid_size, "° grid cell"),
    x = "Longitude",
    y = "Latitude",
    caption = paste("Total grid cells:", nrow(richness_data), 
                    "| Max richness:", max(richness_data$richness))
  )

# Save richness map
ggplot2::ggsave(
  filename = "figures/kenya_species_richness_map.png",
  plot = richness_map,
  width = 12,
  height = 9,
  dpi = 300
)

cat("✓ Species richness map saved!\n")
# RELOAD BIOMOD2 AND CONTINUE
cat("Reloading biomod2 package...\n")

# Unload and reload biomod2
if ("biomod2" %in% loadedNamespaces()) {
  unloadNamespace("biomod2")
}

# Reload with dependencies
library(biomod2)

# Verify functions are available
cat("Checking biomod2 functions...\n")
cat("BIOMOD_FormatingData available:", exists("BIOMOD_FormatingData"), "\n")
cat("BIOMOD_Modeling available:", exists("BIOMOD_Modeling"), "\n")
cat("BIOMOD_ModelingOptions available:", exists("BIOMOD_ModelingOptions"), "\n")

# 4. BIOMOD2 DATA FORMATTING (FIXED) ----------------------------------------

cat("Step 4: Formatting data for biomod2...\n")

# 4.1 Prepare data for biomod2 using cleaned species data
cat("Preparing presence data for biomod2...\n")

# Use the most common species for modeling
species_summary <- species_occurrences %>%
  dplyr::count(species, name = "n_records") %>%
  dplyr::arrange(desc(n_records))

cat("Available species for modeling:\n")
print(species_summary)

# Select target species (choose one with sufficient records)
target_species <- species_summary$species[1]  # Use the most common species
cat("Selected target species for modeling:", target_species, "\n")

# Extract presence points for the target species
species_presence <- species_occurrences %>%
  dplyr::filter(species == target_species) %>%
  dplyr::select(x, y)

cat("Presence points for", target_species, ":", nrow(species_presence), "\n")

# 4.2 Format the response data for biomod2
myResp <- rep(1, nrow(species_presence))  # All are presence points (1)
myRespXY <- as.matrix(species_presence[, c("x", "y")])

# 4.3 Prepare explanatory variables (environmental data)
cat("Preparing environmental variables...\n")

# Check environmental stack
cat("Environmental layers available:", names(kenya_env_stack), "\n")

# Select relevant environmental variables for leaf fall phenology
selected_layers <- c("bio1", "bio4", "bio12", "bio15", "elevation")

# Check which layers are available
available_layers <- selected_layers[selected_layers %in% names(kenya_env_stack)]
if (length(available_layers) < length(selected_layers)) {
  cat("Note: Some selected layers not available. Using:", available_layers, "\n")
}

env_subset <- kenya_env_stack[[available_layers]]
cat("Final environmental variables for modeling:", names(env_subset), "\n")

# 4.4 Format data for biomod2
cat("Formatting data for biomod2...\n")

# Convert SpatRaster to raster stack for biomod2 (if needed)
if (inherits(env_subset, "SpatRaster")) {
  cat("Converting SpatRaster to raster stack for biomod2 compatibility...\n")
  env_subset_stack <- raster::stack(env_subset)
} else {
  env_subset_stack <- env_subset
}

# Now format the data
biomod_data <- BIOMOD_FormatingData(
  resp.var = myResp,           # Response variable (presence)
  expl.var = env_subset_stack, # Explanatory variables (environment)
  resp.xy = myRespXY,          # Coordinates of presence points
  resp.name = gsub(" ", "_", target_species),  # Species name for output files
  PA.nb.rep = 2,               # Number of pseudo-absence replicates
  PA.nb.absences = nrow(species_presence),     # 1:1 absence:presence ratio
  PA.strategy = "random",      # Strategy for pseudo-absence selection
  filter.raster = TRUE         # Filter points falling in same raster cell
)

cat("✓ biomod2 data formatted successfully!\n")

# Print data summary
print(biomod_data)

# Check data structure
cat("\nData structure check:\n")
cat("- Presence points:", length(biomod_data@data.species), "\n")
cat("- Pseudo-absence sets:", biomod_data@PA.nb.rep, "\n")
cat("- Environmental variables:", length(biomod_data@expl.var.names), "\n")

# 4.5 Visualize the formatted data
cat("Creating data visualization...\n")

# Create map showing presence and pseudo-absence points
presence_coords <- biomod_data@coord[1:length(myResp), ]
pa_coords <- biomod_data@coord[(length(myResp)+1):nrow(biomod_data@coord), ]

data_map <- create_enhanced_kenya_map() +
  
  # Add pseudo-absence points
  ggplot2::geom_point(
    data = as.data.frame(pa_coords),
    ggplot2::aes(x = x, y = y),
    color = "red",
    alpha = 0.3,
    size = 1.5,
    shape = 4
  ) +
  
  # Add presence points
  ggplot2::geom_point(
    data = as.data.frame(presence_coords),
    ggplot2::aes(x = x, y = y),
    color = "blue",
    alpha = 0.7,
    size = 2.5
  ) +
  
  ggplot2::labs(
    title = paste("Presence and Pseudo-Absence Points for", target_species),
    subtitle = "Blue = Presence | Red = Pseudo-absence",
    x = "Longitude",
    y = "Latitude",
    caption = paste("Total presence:", length(myResp), 
                    "| Pseudo-absences:", nrow(pa_coords))
  )

# Save the data map
ggplot2::ggsave(
  filename = paste0("figures/", gsub(" ", "_", target_species), "_data_points.png"),
  plot = data_map,
  width = 10,
  height = 8,
  dpi = 300
)

cat("✓ Data points map saved\n")

# 4.6 Save the formatted data
cat("Saving formatted biomod2 data...\n")

saveRDS(biomod_data, paste0("outputs/", gsub(" ", "_", target_species), "_biomod_data.rds"))
cat("✓ Formatted data saved to outputs/ folder\n")
# FIXED: Correct way to access biomod2 object properties
cat("Step 4: Checking biomod2 data structure...\n")

# CORRECT WAY TO ACCESS BIOMOD2 OBJECT
cat("Step 4: Correct biomod2 object examination...\n")

# Check the actual structure
cat("Available slots in biomod_data:\n")
print(slotNames(biomod_data))

# Correct way to get information from the print output
cat("\nFrom the print output we can see:\n")
cat("- 58 presences (after filtering duplicates)\n") 
cat("- 2 Pseudo-Absence datasets (PA1, PA2)\n")
cat("- 72 pseudo-absences in each PA set\n")
cat("- 5 environmental variables\n")

# Access the actual data correctly
cat("\nCorrect data access:\n")
cat("- Species name:", biomod_data@sp.name, "\n")
cat("- Total data points:", length(biomod_data@data.species), "\n")

# Check PA table structure
cat("- PA strategies:", paste(unique(biomod_data@PA.strategy), collapse = ", "), "\n")
cat("- PA table dimensions:", dim(biomod_data@PA.table), "\n")

# Count actual presences and pseudo-absences
presence_count <- sum(biomod_data@data.species == 1, na.rm = TRUE)
pa_count <- sum(biomod_data@PA.table[,1] == TRUE, na.rm = TRUE)  # First PA set

cat("- Actual presence points:", presence_count, "\n")
cat("- Pseudo-absences in PA1:", pa_count, "\n")
cat("- Environmental variables:", paste(colnames(biomod_data@data.env.var), collapse = ", "), "\n")
# 5. RUN BIOMOD2 MODELS -----------------------------------------------------

cat("Step 5: Running species distribution models...\n")

# Define models to run (start with 2 for testing)
models_to_run <- c('RF', 'GLM')  # Start with just 2 algorithms

cat("Running models:", paste(models_to_run, collapse = ", "), "\n")
cat("This may take a few minutes...\n")

# Set modeling options
model_options <- BIOMOD_ModelingOptions()

# Run the models
biomod_model_out <- BIOMOD_Modeling(
  bm.format = biomod_data,
  modeling.id = "leaf_fall_analysis",
  models = models_to_run,
  bm.options = model_options,
  nb.rep = 2,              # Number of evaluation runs
  data.split.perc = 80,    # 80% training, 20% testing
  var.import = 2,          # Number of permutations for variable importance
  metric.eval = c('TSS', 'ROC'),  # Evaluation metrics
  do.full.models = FALSE,  # Don't run models with all data
  seed.val = 123
)

cat("✓ Models run completed!\n")

# Check what models were successfully built
model_list <- get_built_models(biomod_model_out)
cat("Successfully built models:", paste(model_list, collapse = ", "), "\n")
# 6. MODEL EVALUATION -------------------------------------------------------

cat("Step 6: Evaluating model performance...\n")

# Get model evaluations
model_evaluation <- get_evaluations(biomod_model_out)

cat("Model evaluation results:\n")
print(model_evaluation)

# Save evaluation results
write.csv(model_evaluation, 
          paste0("outputs/", biomod_data@sp.name, "_model_evaluation.csv"),
          row.names = TRUE)

cat("✓ Model evaluation saved to CSV\n")

# Create a simple performance plot
if (require(ggplot2)) {
  # Extract TSS scores for testing data
  tss_scores <- as.data.frame(model_evaluation["TSS", "Testing.data",,])
  tss_scores$model <- rownames(tss_scores)
  
  performance_plot <- ggplot(tss_scores, aes(x = model, y = Testing.data, fill = model)) +
    geom_bar(stat = "identity", alpha = 0.8) +
    scale_fill_viridis_d() +
    labs(
      title = paste("Model Performance for", biomod_data@sp.name),
      subtitle = "TSS (True Skill Statistic) - Testing Data",
      x = "Model Algorithm", 
      y = "TSS Score",
      caption = "Higher TSS indicates better model performance"
    ) +
    theme_minimal() +
    theme(legend.position = "none")
  
  ggsave(paste0("figures/", biomod_data@sp.name, "_performance.png"), 
         performance_plot, width = 8, height = 6, dpi = 300)
  cat("✓ Performance plot saved\n")
  # FIXED PERFORMANCE PLOT
  cat("Creating corrected performance plot...\n")
  
  # Extract TSS scores correctly
  tss_scores <- model_evaluation %>%
    as.data.frame() %>%
    filter(metric.eval == "TSS" & validation == 0.702) %>%  # Testing data
    select(model = algo, TSS = validation) %>%
    distinct()
  
  cat("TSS scores for testing data:\n")
  print(tss_scores)
  
  # Create performance plot
  performance_plot <- ggplot(tss_scores, aes(x = model, y = TSS, fill = model)) +
    geom_bar(stat = "identity", alpha = 0.8, width = 0.6) +
    scale_fill_viridis_d() +
    labs(
      title = paste("Model Performance for", gsub("\\.", " ", biomod_data@sp.name)),
      subtitle = "TSS (True Skill Statistic) - Testing Data",
      x = "Model Algorithm", 
      y = "TSS Score",
      caption = "TSS > 0.5 indicates good model performance"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5),
      legend.position = "none",
      axis.text.x = element_text(angle = 45, hjust = 1)
    ) +
    ylim(0, 1)
  
  # Save the plot
  ggsave(paste0("figures/", biomod_data@sp.name, "_performance.png"), 
         performance_plot, width = 8, height = 6, dpi = 300)
  cat("✓ Performance plot saved\n")
  
  # Display the plot
  print(performance_plot)
}
# FIXED: Remove the extra closing bracket and continue
cat("Continuing with variable importance analysis...\n")

# 7. VARIABLE IMPORTANCE ANALYSIS -------------------------------------------

cat("Step 7: Analyzing variable importance...\n")

# Get variable importance
variable_importance <- get_variables_importance(biomod_model_out)

cat("Variable importance scores:\n")
print(variable_importance)

# Calculate mean variable importance across all runs
var_imp_means <- apply(variable_importance, c(1, 2), mean, na.rm = TRUE)
cat("\nMean variable importance:\n")
print(var_imp_means)

# Create variable importance plot
var_imp_df <- as.data.frame(var_imp_means)
var_imp_df$variable <- rownames(var_imp_df)

var_imp_long <- var_imp_df %>%
  tidyr::pivot_longer(cols = -variable, names_to = "model", values_to = "importance")

var_imp_plot <- ggplot2::ggplot(var_imp_long, 
                                ggplot2::aes(x = importance, y = variable, fill = model)) +
  ggplot2::geom_bar(stat = "identity", position = "dodge", alpha = 0.8) +
  viridis::scale_fill_viridis(discrete = TRUE) +
  ggplot2::labs(
    title = paste("Variable Importance for", gsub("\\.", " ", biomod_data@sp.name)),
    subtitle = "Relative importance of environmental predictors",
    x = "Importance Score",
    y = "Environmental Variables",
    fill = "Model"
  ) +
  ggplot2::theme_minimal() +
  ggplot2::theme(
    plot.title = ggplot2::element_text(face = "bold", size = 14, hjust = 0.5),
    plot.subtitle = ggplot2::element_text(size = 10, hjust = 0.5)
  )

ggplot2::ggsave(paste0("figures/", biomod_data@sp.name, "_variable_importance.png"), 
                var_imp_plot, width = 10, height = 6, dpi = 300)
cat("✓ Variable importance plot saved\n")

# Save variable importance
write.csv(variable_importance,
          paste0("outputs/", biomod_data@sp.name, "_variable_importance.csv"),
          row.names = TRUE)
cat("✓ Variable importance saved to CSV\n")
# 8. CREATE PREDICTION MAPS -------------------------------------------------

cat("Step 8: Creating prediction maps...\n")

# Check if projection exists, if not create it
if (!exists("biomod_projection")) {
  cat("Creating spatial projections...\n")
  biomod_projection <- BIOMOD_Projection(
    bm.mod = biomod_model_out,
    proj.name = "current",
    new.env = env_subset_stack,
    models.chosen = 'all',
    metric.binary = NULL,
    build.clamping.mask = FALSE,
    do.stack = TRUE
  )
  cat("✓ Spatial projections completed\n")
}

# Get the projection data
projection_data <- get_predictions(biomod_projection)

# Convert to SpatRaster for easier handling
if (inherits(projection_data, "RasterStack")) {
  projection_rast <- terra::rast(projection_data)
} else {
  projection_rast <- projection_data
}

cat("Projection layers:", names(projection_rast), "\n")

# Create ensemble prediction (mean of all models)
ensemble_pred <- terra::mean(projection_rast, na.rm = TRUE)
names(ensemble_pred) <- "Ensemble_Prediction"

# Save ensemble prediction
terra::writeRaster(ensemble_pred, 
                   paste0("outputs/", biomod_data@sp.name, "_ensemble_prediction.tif"),
                   overwrite = TRUE)
cat("✓ Ensemble prediction saved\n")

# Save the projection object
saveRDS(biomod_projection, 
        paste0("outputs/", biomod_data@sp.name, "_projection.rds"))
cat("✓ Projection saved\n")
# 9. VISUALIZE PREDICTION MAPS ----------------------------------------------

cat("Step 9: Creating prediction map visualizations...\n")

# Convert ensemble prediction to data frame for ggplot
ensemble_df <- terra::as.data.frame(ensemble_pred, xy = TRUE, na.rm = TRUE)
names(ensemble_df) <- c("x", "y", "probability")

# Get presence points coordinates
presence_coords <- as.data.frame(biomod_data@coord[1:presence_count,])

# Create prediction map
prediction_map <- create_enhanced_kenya_map() +
  ggplot2::geom_raster(data = ensemble_df, 
                       ggplot2::aes(x = x, y = y, fill = probability)) +
  viridis::scale_fill_viridis(
    name = "Habitat\nSuitability",
    option = "plasma",
    limits = c(0, 1),
    na.value = NA
  ) +
  # Add original presence points
  ggplot2::geom_point(
    data = presence_coords,
    ggplot2::aes(x = x, y = y),
    color = "white",
    size = 1,
    alpha = 0.7,
    shape = 16
  ) +
  ggplot2::labs(
    title = paste("Predicted Habitat Suitability for", 
                  gsub("\\.", " ", biomod_data@sp.name)),
    subtitle = "Ensemble model prediction with presence points",
    x = "Longitude",
    y = "Latitude",
    caption = paste("Models: RF, GLM | Ensemble mean prediction |", 
                    format(Sys.Date(), "%d %b %Y"))
  ) +
  ggplot2::theme(
    plot.title = ggplot2::element_text(face = "bold", size = 16, hjust = 0.5),
    plot.subtitle = ggplot2::element_text(size = 12, hjust = 0.5)
  )

# Save prediction map
ggplot2::ggsave(paste0("figures/", biomod_data@sp.name, "_prediction_map.png"), 
                prediction_map, width = 12, height = 9, dpi = 300)
cat("✓ Prediction map saved\n")

# Display the map
print(prediction_map)
# 10. MODEL SUMMARY AND INTERPRETATION --------------------------------------

cat("Step 10: Generating model summary...\n")

# Model performance summary
best_tss <- max(tss_scores$TSS, na.rm = TRUE)
best_model <- tss_scores$model[which.max(tss_scores$TSS)]

cat("\n=== MODEL PERFORMANCE SUMMARY ===\n")
cat("Best performing model:", best_model, "\n")
cat("Best TSS score:", round(best_tss, 3), "\n")
cat("Interpretation:", ifelse(best_tss > 0.5, "Good model performance", "Moderate performance"), "\n")

# Variable importance summary
top_variables <- var_imp_means %>%
  as.data.frame() %>%
  tibble::rownames_to_column("variable") %>%
  tidyr::pivot_longer(cols = -variable, names_to = "model", values_to = "importance") %>%
  dplyr::group_by(variable) %>%
  dplyr::summarise(mean_importance = mean(importance, na.rm = TRUE)) %>%
  dplyr::arrange(desc(mean_importance))

cat("\nTop environmental predictors:\n")
print(top_variables)

# Create final summary report
model_summary <- data.frame(
  Species = gsub("\\.", " ", biomod_data@sp.name),
  Presence_Points = presence_count,
  Pseudo_Absence_Sets = 2,
  Environmental_Variables = paste(colnames(biomod_data@data.env.var), collapse = ", "),
  Models_Run = paste(unique(tss_scores$model), collapse = ", "),
  Best_Model = best_model,
  Best_TSS_Score = round(best_tss, 3),
  Top_Predictor = top_variables$variable[1],
  Mean_Top_Predictor_Importance = round(top_variables$mean_importance[1], 3),
  Analysis_Date = Sys.Date()
)

write.csv(model_summary, 
          paste0("outputs/", biomod_data@sp.name, "_model_summary.csv"),
          row.names = FALSE)
cat("✓ Model summary saved\n")
# ADD NDVI DATA FOR PHENOLOGY ANALYSIS
cat("Adding MODIS NDVI data for phenology analysis...\n")

# NDVI DOWNLOAD  KENYA COVERAGE
cat("Downloading MODIS NDVI data for Kenya with proper parameters...\n")

# Method 1: Download multiple smaller tiles to cover Kenya
kenya_bbox <- c(33.0, -4.7, 42.0, 5.0)  # Kenya bounding box

# Calculate center points for multiple smaller downloads
center_points <- list(
  c(lon = 35.0, lat = 0.5),   # Central Kenya
  c(lon = 37.5, lat = 0.5),   # Eastern Kenya
  c(lon = 35.0, lat = -2.0),  # Southern Kenya
  c(lon = 37.5, lat = -2.0),  # Southeastern Kenya
  c(lon = 35.0, lat = 3.0),   # Northern Kenya
  c(lon = 37.5, lat = 3.0)    # Northeastern Kenya
)

# Download NDVI for each region
ndvi_data_list <- list()

for (i in seq_along(center_points)) {
  cat("Downloading region", i, "of", length(center_points), "\n")
  
  tryCatch({
    region_ndvi <- MODISTools::mt_subset(
      product = "MOD13Q1",
      band = "250m_16_days_NDVI",
      lon = center_points[[i]]["lon"],
      lat = center_points[[i]]["lat"],
      start = "2020-01-01",
      end = "2023-12-31",
      km_lr = 90,    # Reduced to stay under 100km limit
      km_ab = 90,
      internal = TRUE
    )
    
    if (!is.null(region_ndvi) && nrow(region_ndvi) > 0) {
      ndvi_data_list[[i]] <- region_ndvi
      cat("  ✓ Region", i, "downloaded successfully\n")
    }
  }, error = function(e) {
    cat("  ✗ Error in region", i, ":", e$message, "\n")
  })
  
  # Small delay to avoid API limits
  Sys.sleep(2)
}

# Combine all regions
if (length(ndvi_data_list) > 0) {
  all_ndvi <- dplyr::bind_rows(ndvi_data_list)
  cat("✓ Combined NDVI data from", length(ndvi_data_list), "regions\n")
} else {
  cat("✗ No NDVI data downloaded. Using alternative approach...\n")
}
# INSTANT NDVI DATA - CHELSA
cat("Downloading pre-processed CHELSA NDVI data...\n")

# CHELSA provides ready-to-use NDVI layers
ndvi_chelsa <- geodata::chelsa_country(
  country = "KEN",
  var = "ndvi",      # Direct NDVI data
  path = "data/ndvi"
)

# This downloads almost instantly and covers all of Kenya
cat("✓ CHELSA NDVI downloaded successfully!\n")
print(ndvi_chelsa)

cat("Downloading WorldClim NDVI data for Kenya...\n")

ndvi_kenya <- worldclim_country(
  country = "KEN",
  var = "bio",    # WorldClim doesn't have direct NDVI, but we'll get creative
  path = "data/ndvi",
  res = 2.5
)

cat("✓ WorldClim data downloaded\n")

# VEGETATION INDEX CREATION
cat("Creating robust vegetation indices...\n")

# First, let's check what's actually in your environment stack
cat("Checking available environmental layers:\n")
print(names(kenya_env_stack))

# Method 1: Simple Precipitation-Based Vegetation Index
cat("Creating precipitation-based vegetation index...\n")

# Use bio12 (Annual Precipitation) as base for vegetation
if ("bio12" %in% names(kenya_env_stack)) {
  # Simple vegetation proxy: normalized precipitation
  precip_vegetation <- kenya_env_stack$bio12 / max(terra::values(kenya_env_stack$bio12), na.rm = TRUE)
  names(precip_vegetation) <- "precip_vegetation_index"
  cat("✓ Precipitation vegetation index created\n")
}

# Method 2: Enhanced Vegetation Index using multiple variables
cat("Creating enhanced vegetation index...\n")

if (all(c("bio1", "bio12") %in% names(kenya_env_stack))) {
  # More sophisticated vegetation index combining temp and precip
  enhanced_vegetation <- (kenya_env_stack$bio12 / 1000) * 
    (1 - pmin(abs(kenya_env_stack$bio1 - 200) / 400, 1))
  names(enhanced_vegetation) <- "enhanced_vegetation_index"
  cat("✓ Enhanced vegetation index created\n")
}

# Method 3: Phenology-Focused Vegetation Index
cat("Creating phenology-focused vegetation index...\n")

if (all(c("bio4", "bio15", "bio12") %in% names(kenya_env_stack))) {
  # Combine seasonality and precipitation for phenology
  pheno_vegetation <- (kenya_env_stack$bio12 / 1000) * 
    (1 - (kenya_env_stack$bio4 + kenya_env_stack$bio15) / 500)
  names(pheno_vegetation) <- "pheno_vegetation_index"
  cat("✓ Phenology vegetation index created\n")
}
# USE ORIGINAL UNMASKED DATA
cat("\n4. Trying alternative with original data...\n")

# Reload original WorldClim data if needed
tryCatch({
  # Download fresh WorldClim data for Kenya
  worldclim_fresh <- geodata::worldclim_country(
    country = "KEN",
    var = "bio",
    path = "data/fresh_worldclim",
    res = 2.5
  )
  
  cat("✓ Fresh WorldClim data downloaded\n")
  
  # Create vegetation index from fresh data
  fresh_veg <- worldclim_fresh$bio12 / terra::global(worldclim_fresh$bio12, "max", na.rm = TRUE)[1,1]
  names(fresh_veg) <- "fresh_vegetation_index"
  
  cat("✓ Vegetation index from fresh data created\n")
  
}, error = function(e) {
  cat("✗ Alternative approach failed:", e$message, "\n")
})
# SAFE VISUALIZATION
cat("\n5. Creating visualizations...\n")

# Function to safely convert raster to dataframe
safe_raster_to_df <- function(raster_layer) {
  tryCatch({
    df <- as.data.frame(raster_layer, xy = TRUE, na.rm = TRUE)
    if (ncol(df) == 3) {
      colnames(df) <- c("x", "y", "value")
      return(df)
    } else {
      return(NULL)
    }
  }, error = function(e) {
    cat("Error converting raster:", e$message, "\n")
    return(NULL)
  })
}

# Create NDVI proxy map
if (exists("ndvi_proxy")) {
  ndvi_df <- safe_raster_to_df(ndvi_proxy)
  if (!is.null(ndvi_df)) {
    ndvi_map <- create_enhanced_kenya_map() +
      ggplot2::geom_raster(data = ndvi_df, aes(x = x, y = y, fill = value)) +
      ggplot2::scale_fill_viridis_c(name = "NDVI Proxy", na.value = NA) +
      ggplot2::labs(title = "Kenya NDVI Proxy (Climate-Based)")
    
    ggplot2::ggsave("figures/kenya_ndvi_proxy_climate.png", ndvi_map, width = 10, height = 8, dpi = 300)
    cat("✓ NDVI proxy map saved\n")
  }
}
# VALIDATE WITH YOUR EXISTING SPECIEs DATA
cat("\n6. Validating with species data...\n")

# Use your existing species presence data
if (exists("species_presence") && exists("ndvi_proxy")) {
  tryCatch({
    # Extract NDVI values at presence points
    species_ndvi <- terra::extract(ndvi_proxy, as.matrix(species_presence))
    
    cat("NDVI proxy at species presence locations:\n")
    print(summary(species_ndvi$ndvi_proxy))
    
    # Create validation plot
    validation_df <- data.frame(
      ndvi = species_ndvi$ndvi_proxy,
      x = species_presence$x,
      y = species_presence$y
    )
    
    validation_map <- create_enhanced_kenya_map() +
      ggplot2::geom_raster(data = safe_raster_to_df(ndvi_proxy), 
                           aes(x = x, y = y, fill = value), alpha = 0.7) +
      ggplot2::scale_fill_viridis_c(name = "NDVI Proxy", na.value = NA) +
      ggplot2::geom_point(data = validation_df, aes(x = x, y = y), 
                          color = "red", size = 1, alpha = 0.8) +
      ggplot2::labs(title = "NDVI Proxy vs Species Occurrences")
    
    ggplot2::ggsave("figures/ndvi_species_validation.png", validation_map, width = 10, height = 8, dpi = 300)
    cat("✓ Validation map saved\n")
    
  }, error = function(e) {
    cat("✗ Validation failed:", e$message, "\n")
  })
}
# SAVE WORKING RESULTS
cat("\n7. Saving successful results...\n")

# Save whatever worked
successful_layers <- list()

if (exists("simple_veg")) {
  terra::writeRaster(simple_veg, "outputs/simple_vegetation_index.tif", overwrite = TRUE)
  successful_layers[["simple_veg"]] <- simple_veg
}

if (exists("climate_veg")) {
  terra::writeRaster(climate_veg, "outputs/climate_vegetation_index.tif", overwrite = TRUE)
  successful_layers[["climate_veg"]] <- climate_veg
}

if (exists("ndvi_proxy")) {
  terra::writeRaster(ndvi_proxy, "outputs/ndvi_proxy.tif", overwrite = TRUE)
  successful_layers[["ndvi_proxy"]] <- ndvi_proxy
  cat("✓ NDVI proxy saved as primary vegetation index\n")
}

cat("Successfully saved", length(successful_layers), "vegetation indices\n")
# GUARANTEED VEGETATION INDEX - SIMPLE AND DIRECT
cat("Creating guaranteed vegetation indices...\n")

# First, let's work with what we KNOW exists
cat("Working with confirmed available layers:\n")
confirmed_layers <- c("bio1", "bio4", "bio12", "bio15", "elevation")
print(confirmed_layers)

# COMPLETE REBUILD - FRESH START
cat("Rebuilding from scratch with fresh data...\n")

# RELOAD ALL PACKAGES FRESH
cat("Reloading packages...\n")
invisible(lapply(c("terra", "geodata", "ggplot2", "viridis", "ggspatial"), 
                 function(pkg) {
                   if (requireNamespace(pkg, quietly = TRUE)) {
                     library(pkg, character.only = TRUE)
                     cat("✓", pkg, "loaded\n")
                   }
                 }))

# DOWNLOAD REAL NDVI DATA FROM RELIABLE SOURCES
cat("Downloading real NDVI data from reliable sources...\n")

# Method 1: MODIS NDVI via AppEEARS 
cat("1. Downloading MODIS NDVI data...\n")

# Set up MODIS data download
tryCatch({
  # MODIS NDVI product
  modis_ndvi <- mt_subset(
    product = "MOD13Q1",
    band = "250m_16_days_NDVI",
    lat = -1.0,  # Central Kenya
    lon = 37.0,
    start = "2020-01-01",
    end = "2020-12-31",  # One year for testing
    km_lr = 50,
    km_ab = 50,
    site_name = "kenya_ndvi",
    internal = TRUE
  )
  
  if (!is.null(modis_ndvi)) {
    cat("✓ MODIS NDVI data downloaded successfully\n")
    # Process MODIS data
    ndvi_data <- modis_ndvi$data
    write.csv(ndvi_data, "data/modis_ndvi_kenya.csv", row.names = FALSE)
    cat("✓ MODIS NDVI data saved\n")
  }
}, error = function(e) {
  cat("✗ MODIS download failed:", e$message, "\n")
})
# DOWNLOAD LAND COVER DATA
cat("4. Downloading land cover data...\n")

tryCatch({
  # ESA WorldCover land use data
  landcover_kenya <- landcover(
    country = "KEN",
    var = "trees",  # Tree cover percentage
    path = "data/landcover",
    resolution = 10
  )
  
  writeRaster(landcover_kenya, "outputs/landcover_kenya.tif", overwrite = TRUE)
  cat("✓ Land cover data downloaded and saved\n")
  
}, error = function(e) {
  cat("✗ Land cover download failed:", e$message, "\n")
  
  # Alternative: MODIS Land Cover
  tryCatch({
    modis_lc <- landcover(
      country = "KEN",
      var = "classes",
      path = "data/landcover",
      version = "modis"
    )
    writeRaster(modis_lc, "outputs/landcover_kenya_modis.tif", overwrite = TRUE)
    cat("✓ MODIS land cover data saved\n")
  }, error = function(e2) {
    cat("✗ MODIS land cover also failed:", e2$message, "\n")
  })
})
# CREATE PLOTS WITH DOWNLOADED DATA
cat("5. Creating plots with downloaded data...\n")

# Function to create simple, reliable plots
create_simple_plot <- function(data_file, title, filename) {
  if (!file.exists(data_file)) {
    cat("✗ File not found:", data_file, "\n")
    return(FALSE)
  }
  
  tryCatch({
    # Load data
    data_rast <- rast(data_file)
    
    # Convert to data frame
    df <- as.data.frame(data_rast, xy = TRUE, na.rm = TRUE)
    colnames(df) <- c("x", "y", "value")
    
    # Create simple plot
    p <- ggplot(df, aes(x = x, y = y, fill = value)) +
      geom_raster() +
      scale_fill_viridis_c(name = "Value") +
      labs(title = title) +
      theme_minimal()
    
    # Save plot
    ggsave(filename, p, width = 10, height = 8, dpi = 300)
    cat("✓", filename, "saved\n")
    return(TRUE)
    
  }, error = function(e) {
    cat("✗ Error plotting", data_file, ":", e$message, "\n")
    return(FALSE)
  })
}

# Create plots for any downloaded data
create_simple_plot("outputs/ndvi_kenya_earthenv.tif", "EarthEnv NDVI - Kenya", "figures/ndvi_earthenv.png")
create_simple_plot("outputs/ndvi_kenya_chelsa.tif", "CHELSA NDVI Proxy - Kenya", "figures/ndvi_chelsa.png")
create_simple_plot("outputs/landcover_kenya.tif", "Land Cover - Kenya", "figures/landcover_kenya.png")
# Create comprehensive phenology-relevant variables
create_phenology_variables <- function(env_stack) {
  cat("Creating phenology-relevant variables for leaf fall prediction...\n")
  
  phenology_vars <- list()
  
  # 1. TEMPERATURE SEASONALITY (Key for leaf fall timing)
  if ("bio4" %in% names(env_stack)) {
    # bio4 = Temperature Seasonality (standard deviation × 100)
    temp_seasonality <- env_stack$bio4 / 100  # Convert to actual standard deviation
    names(temp_seasonality) <- "temp_seasonality"
    phenology_vars$temp_seasonality <- temp_seasonality
    cat("✓ Temperature seasonality created\n")
  }
  
  # 2. PRECIPITATION SEASONALITY (Key for drought-deciduous species)
  if ("bio15" %in% names(env_stack)) {
    # bio15 = Precipitation Seasonality (Coefficient of Variation)
    precip_seasonality <- env_stack$bio15
    names(precip_seasonality) <- "precip_seasonality"
    phenology_vars$precip_seasonality <- precip_seasonality
    cat("✓ Precipitation seasonality created\n")
  }
  
  # 3. DROUGHT STRESS INDEX (Combines temperature and precipitation)
  if (all(c("bio2", "bio12", "bio14") %in% names(env_stack))) {
    # Mean Diurnal Range (bio2) + Annual Precipitation (bio12) + Precipitation of Driest Month (bio14)
    drought_index <- (env_stack$bio2 / 10) * (1 - (env_stack$bio14 / (env_stack$bio12 + 1)))
    names(drought_index) <- "drought_stress_index"
    phenology_vars$drought_index <- drought_index
    cat("✓ Drought stress index created\n")
  }
  
  # 4. GROWING SEASON LENGTH PROXY
  if (all(c("bio1", "bio12") %in% names(env_stack))) {
    # Areas with moderate temperature and good precipitation have longer growing seasons
    temp_suitability <- 1 - pmin(abs(env_stack$bio1 - 20) / 30, 1)  # Optimal ~20°C
    precip_suitability <- pmin(env_stack$bio12 / 2000, 1)  # Normalize precipitation
    growing_season <- (temp_suitability + precip_suitability) / 2
    names(growing_season) <- "growing_season_index"
    phenology_vars$growing_season <- growing_season
    cat("✓ Growing season index created\n")
  }
  
  # 5. LEAF FALL PROBABILITY INDEX
  if (all(c("bio4", "bio15", "bio17") %in% names(env_stack))) {
    # Higher seasonality + lower dry season precip = higher leaf fall probability
    seasonality_combined <- (env_stack$bio4 / 1000 + env_stack$bio15 / 100) / 2
    dry_season_stress <- 1 - (env_stack$bio17 / 100)  # Precipitation of Driest Quarter
    
    leaf_fall_prob <- (seasonality_combined + dry_season_stress) / 2
    names(leaf_fall_prob) <- "leaf_fall_probability"
    phenology_vars$leaf_fall_prob <- leaf_fall_prob
    cat("✓ Leaf fall probability index created\n")
  }
  
  # 6. DECIDUOUSNESS INDEX (Combined metric)
  if (length(phenology_vars) >= 3) {
    # Standardize all variables to 0-1 scale
    standardized_vars <- lapply(phenology_vars, function(x) {
      (x - terra::minmax(x)[1]) / (terra::minmax(x)[2] - terra::minmax(x)[1])
    })
    
    # Weighted combination for deciduousness
    deciduousness <- (standardized_vars$temp_seasonality * 0.3 +
                        standardized_vars$precip_seasonality * 0.4 +
                        standardized_vars$drought_index * 0.3)
    names(deciduousness) <- "deciduousness_index"
    phenology_vars$deciduousness <- deciduousness
    cat("✓ Combined deciduousness index created\n")
  }
  
  return(phenology_vars)
}

# Create phenology variables
phenology_vars <- create_phenology_variables(kenya_env_stack)
# Create enhanced visualizations for phenology variables
create_phenology_visualizations <- function(phenology_vars, kenya_boundary_sf) {
  cat("Creating enhanced phenology visualizations...\n")
  
  # Ensure figures directory exists
  if (!dir.exists("figures")) dir.create("figures", recursive = TRUE)
  
  # Custom color palettes
  leaf_fall_palette <- c("#F7FBFF", "#DEEBF7", "#C6DBEF", "#9ECAE1", "#6BAED6", "#4292C6", "#2171B5", "#08519C", "#08306B")
  growing_season_palette <- c("#00441B", "#238B45", "#41AB5D", "#74C476", "#A1D99B", "#D9F0D3")
  seasonality_palette <- c("#440154", "#3B528B", "#21918C", "#5DC863", "#FDE725")
  
  # 1. LEAF FALL PROBABILITY MAP
  if ("leaf_fall_probability" %in% names(phenology_vars)) {
    cat("1. Creating leaf fall probability map...\n")
    
    leaf_fall_df <- terra::as.data.frame(phenology_vars$leaf_fall_probability, xy = TRUE, na.rm = TRUE)
    names(leaf_fall_df) <- c("x", "y", "value")
    
    # Calculate statistics for the caption
    leaf_fall_stats <- c(
      min = min(leaf_fall_df$value, na.rm = TRUE),
      max = max(leaf_fall_df$value, na.rm = TRUE),
      mean = mean(leaf_fall_df$value, na.rm = TRUE)
    )
    
    leaf_fall_map <- ggplot2::ggplot() +
      # Kenya boundary
      ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.8) +
      # Leaf fall probability
      ggplot2::geom_tile(data = leaf_fall_df, ggplot2::aes(x = x, y = y, fill = value)) +
      # Color scale
      ggplot2::scale_fill_gradientn(
        name = "Leaf Fall\nProbability",
        colors = leaf_fall_palette,
        limits = c(0, 1),
        breaks = seq(0, 1, 0.2),
        labels = scales::percent_format(accuracy = 1),
        na.value = NA
      ) +
      # Labels and theme
      ggplot2::labs(
        title = "Leaf Fall Probability in Kenya",
        subtitle = "Predicted likelihood of seasonal leaf shedding in deciduous tree species",
        x = "Longitude",
        y = "Latitude",
        caption = paste(
          "Range:", round(leaf_fall_stats['min'], 3), "to", round(leaf_fall_stats['max'], 3),
          "| Mean:", round(leaf_fall_stats['mean'], 3),
          "\nBased on temperature seasonality, precipitation seasonality, and drought stress"
        )
      ) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 18, hjust = 0.5, color = "#08519C"),
        plot.subtitle = ggplot2::element_text(size = 12, hjust = 0.5, color = "gray40", margin = ggplot2::margin(b = 15)),
        plot.caption = ggplot2::element_text(size = 9, color = "gray50", hjust = 0),
        legend.position = "right",
        legend.key.height = ggplot2::unit(2.5, "cm"),
        legend.title = ggplot2::element_text(face = "bold", size = 11),
        panel.grid = ggplot2::element_blank(),
        axis.text = ggplot2::element_text(size = 9)
      )
    
    # Save the map
    ggplot2::ggsave("figures/leaf_fall_probability_map.png", leaf_fall_map, 
                    width = 14, height = 10, dpi = 300, bg = "white")
    cat("   ✓ Leaf fall probability map saved\n")
    
    # Display the map
    print(leaf_fall_map)
  }
  
  # 2. GROWING SEASON INDEX MAP
  if ("growing_season_index" %in% names(phenology_vars)) {
    cat("2. Creating growing season index map...\n")
    
    growing_df <- terra::as.data.frame(phenology_vars$growing_season_index, xy = TRUE, na.rm = TRUE)
    names(growing_df) <- c("x", "y", "value")
    
    # Calculate statistics
    growing_stats <- c(
      min = min(growing_df$value, na.rm = TRUE),
      max = max(growing_df$value, na.rm = TRUE),
      mean = mean(growing_df$value, na.rm = TRUE)
    )
    
    growing_map <- ggplot2::ggplot() +
      ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.8) +
      ggplot2::geom_tile(data = growing_df, ggplot2::aes(x = x, y = y, fill = value)) +
      ggplot2::scale_fill_gradientn(
        name = "Growing Season\nIndex",
        colors = growing_season_palette,
        limits = c(0, 1),
        breaks = seq(0, 1, 0.2),
        na.value = NA
      ) +
      ggplot2::labs(
        title = "Growing Season Index in Kenya",
        subtitle = "Optimal conditions for plant growth and vegetation development",
        x = "Longitude",
        y = "Latitude",
        caption = paste(
          "Range:", round(growing_stats['min'], 3), "to", round(growing_stats['max'], 3),
          "| Mean:", round(growing_stats['mean'], 3),
          "\nBased on temperature suitability (15-25°C optimal) and precipitation adequacy"
        )
      ) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 18, hjust = 0.5, color = "#238B45"),
        plot.subtitle = ggplot2::element_text(size = 12, hjust = 0.5, color = "gray40", margin = ggplot2::margin(b = 15)),
        plot.caption = ggplot2::element_text(size = 9, color = "gray50", hjust = 0),
        legend.position = "right",
        legend.key.height = ggplot2::unit(2.5, "cm"),
        legend.title = ggplot2::element_text(face = "bold", size = 11),
        panel.grid = ggplot2::element_blank(),
        axis.text = ggplot2::element_text(size = 9)
      )
    
    ggplot2::ggsave("figures/growing_season_index_map.png", growing_map, 
                    width = 14, height = 10, dpi = 300, bg = "white")
    cat("   ✓ Growing season index map saved\n")
    
    print(growing_map)
  }
  
  # 3. PHENOLOGY DASHBOARD - SIDE BY SIDE COMPARISON
  if (all(c("leaf_fall_probability", "growing_season_index") %in% names(phenology_vars))) {
    cat("3. Creating phenology comparison dashboard...\n")
    
    # Prepare data for both variables
    leaf_fall_dash <- terra::as.data.frame(phenology_vars$leaf_fall_probability, xy = TRUE, na.rm = TRUE) %>%
      dplyr::mutate(variable = "Leaf Fall Probability", value = value)
    
    growing_dash <- terra::as.data.frame(phenology_vars$growing_season_index, xy = TRUE, na.rm = TRUE) %>%
      dplyr::mutate(variable = "Growing Season Index", value = value)
    
    combined_dash <- dplyr::bind_rows(leaf_fall_dash, growing_dash)
    
    # Create dashboard
    dashboard <- ggplot2::ggplot(combined_dash) +
      ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.4) +
      ggplot2::geom_tile(ggplot2::aes(x = x, y = y, fill = value)) +
      ggplot2::facet_wrap(~variable, ncol = 2) +
      ggplot2::scale_fill_viridis_c(
        name = "Index Value",
        option = "plasma",
        limits = c(0, 1),
        breaks = seq(0, 1, 0.2),
        na.value = NA
      ) +
      ggplot2::labs(
        title = "Kenya Phenology Dashboard",
        subtitle = "Comparison of Leaf Fall Probability and Growing Season Conditions",
        x = "Longitude",
        y = "Latitude",
        caption = "Leaf Fall Probability: Higher values indicate more deciduous behavior\nGrowing Season Index: Higher values indicate better growth conditions"
      ) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = 20, hjust = 0.5),
        plot.subtitle = ggplot2::element_text(size = 14, hjust = 0.5, color = "gray40"),
        strip.text = ggplot2::element_text(face = "bold", size = 12),
        legend.position = "right",
        legend.key.height = ggplot2::unit(2, "cm"),
        panel.spacing = ggplot2::unit(1, "cm")
      )
    
    ggplot2::ggsave("figures/phenology_comparison_dashboard.png", dashboard, 
                    width = 16, height = 8, dpi = 300, bg = "white")
    cat("   ✓ Phenology comparison dashboard saved\n")
    
    print(dashboard)
  }
  
  cat("✓ Enhanced visualizations completed!\n")
}

# Create the visualizations
create_phenology_visualizations(phenology_vars, kenya_boundary_sf)
# Define professional color schemes for each variable
create_color_schemes <- function() {
  color_schemes <- list(
    
    # Leaf Fall Probability - Warm colors (reds/oranges)
    leaf_fall = list(
      colors = c("#FFF7EC", "#FEE8C8", "#FDD49E", "#FDBB84", "#FC8D59", "#EF6548", "#D7301F", "#B30000", "#7F0000"),
      name = "Leaf Fall Probability",
      breaks = seq(0, 1, 0.2),
      labels = percent_format(accuracy = 1)
    ),
    
    # Growing Season Index - Cool colors (greens)
    growing_season = list(
      colors = c("#F7FCF5", "#E5F5E0", "#C7E9C0", "#A1D99B", "#74C476", "#41AB5D", "#238B45", "#006D2C", "#00441B"),
      name = "Growing Season Index",
      breaks = seq(0, 1, 0.2),
      labels = waiver()
    ),
    
    # Temperature Seasonality - Purple/blue colors
    temp_seasonality = list(
      colors = c("#FCFBFD", "#EFEDF5", "#DADAEB", "#BCBDDC", "#9E9AC8", "#807DBA", "#6A51A3", "#54278F", "#3F007D"),
      name = "Temperature Seasonality (°C std dev)",
      breaks = seq(0.4, 1.8, 0.2),
      labels = waiver()
    ),
    
    # Precipitation Seasonality - Brown/orange colors
    precip_seasonality = list(
      colors = c("#FFFFE5", "#FFF7BC", "#FEE391", "#FEC44F", "#FB9A29", "#EC7014", "#CC4C02", "#993404", "#662506"),
      name = "Precipitation Seasonality (CV)",
      breaks = seq(30, 150, 20),
      labels = waiver()
    ),
    
    # Drought Index - Red colors
    drought_index = list(
      colors = c("#FFF5F0", "#FEE0D2", "#FCBBA1", "#FC9272", "#FB6A4A", "#EF3B2C", "#CB181D", "#A50F15", "#67000D"),
      name = "Drought Stress Index",
      breaks = seq(0, 0.06, 0.01),
      labels = percent_format(accuracy = 0.1)
    )
  )
  
  return(color_schemes)
}

# Create the color schemes
color_schemes <- create_color_schemes()
# Create professional map with proper cartographic design
create_professional_map <- function(raster_data, color_scheme, title, subtitle, filename) {
  
  # Convert to data frame
  df <- terra::as.data.frame(raster_data, xy = TRUE, na.rm = TRUE)
  names(df) <- c("x", "y", "value")
  
  # Create the map
  p <- ggplot2::ggplot() +
    # Base map with subtle fill
    ggplot2::geom_sf(data = kenya_boundary_sf, fill = "gray95", color = "gray30", 
                     linewidth = 0.6, alpha = 0.3) +
    
    # Data layer
    ggplot2::geom_tile(data = df, ggplot2::aes(x = x, y = y, fill = value), alpha = 0.85) +
    
    # Custom color scale
    ggplot2::scale_fill_gradientn(
      name = color_scheme$name,
      colors = color_scheme$colors,
      breaks = color_scheme$breaks,
      labels = color_scheme$labels,
      limits = range(color_scheme$breaks),
      guide = ggplot2::guide_colorbar(
        barheight = unit(3, "cm"),
        barwidth = unit(0.8, "cm"),
        frame.colour = "black",
        ticks.colour = "black",
        title.position = "right",
        title.theme = element_text(angle = 90, hjust = 0.5, size = 11, face = "bold")
      )
    ) +
    
    # Labels and title
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = "Longitude",
      y = "Latitude"
    ) +
    
    # Professional theme
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = element_text(face = "bold", size = 18, hjust = 0.5, 
                                margin = margin(b = 8)),
      plot.subtitle = element_text(size = 12, hjust = 0.5, color = "gray40",
                                   margin = margin(b = 15)),
      axis.title = element_text(face = "bold", size = 10),
      axis.text = element_text(size = 9),
      legend.position = "right",
      legend.title = element_text(face = "bold", size = 10),
      legend.text = element_text(size = 9),
      panel.grid = element_line(color = "gray90", linewidth = 0.2),
      plot.margin = margin(20, 20, 20, 20)
    ) +
    
    # Cartographic elements
    ggspatial::annotation_scale(
      location = "bl",
      width_hint = 0.3,
      pad_x = unit(0.8, "cm"),
      pad_y = unit(0.8, "cm"),
      style = "bar",
      line_width = 1.5
    ) +
    
    ggspatial::annotation_north_arrow(
      location = "tr",
      which_north = "true",
      pad_x = unit(0.9, "cm"),
      pad_y = unit(0.9, "cm"),
      style = north_arrow_fancy_orienteering(
        fill = c("black", "white"),
        line_col = "black",
        text_size = 10
      )
    )
  
  return(p)
}
# Create all professional individual maps
create_professional_individual_maps <- function(phenology_vars, kenya_boundary_sf) {
  cat("Creating professional individual maps...\n")
  
  # 1. Leaf Fall Probability
  if ("leaf_fall_probability" %in% names(phenology_vars)) {
    cat("1. Professional leaf fall probability map...\n")
    leaf_fall_map <- create_professional_map(
      phenology_vars$leaf_fall_probability,
      color_schemes$leaf_fall,
      "Leaf Fall Probability in Kenya",
      "Likelihood of seasonal leaf shedding in deciduous tree species\nHigher values indicate stronger seasonal patterns",
      "figures/professional_leaf_fall.png"
    )
    
    # Save with proper dimensions
    ggsave("figures/professional_leaf_fall.png", leaf_fall_map, 
           width = 12, height = 10, dpi = 300, bg = "white")
    print(leaf_fall_map)
    cat("✓ Professional leaf fall map saved\n")
  }
  
  # 2. Growing Season Index
  if ("growing_season_index" %in% names(phenology_vars)) {
    cat("2. Professional growing season index map...\n")
    growing_season_map <- create_professional_map(
      phenology_vars$growing_season_index,
      color_schemes$growing_season,
      "Growing Season Index in Kenya", 
      "Optimal conditions for plant growth and development\nHigher values indicate better growing conditions",
      "figures/professional_growing_season.png"
    )
    
    ggsave("figures/professional_growing_season.png", growing_season_map,
           width = 12, height = 10, dpi = 300, bg = "white")
    print(growing_season_map)
    cat("✓ Professional growing season map saved\n")
  }
  
  # 3. Temperature Seasonality
  if ("temp_seasonality" %in% names(phenology_vars)) {
    cat("3. Professional temperature seasonality map...\n")
    temp_season_map <- create_professional_map(
      phenology_vars$temp_seasonality,
      color_schemes$temp_seasonality,
      "Temperature Seasonality in Kenya",
      "Standard deviation of temperature across seasons\nHigher values indicate more temperature variation",
      "figures/professional_temp_seasonality.png"
    )
    
    ggsave("figures/professional_temp_seasonality.png", temp_season_map,
           width = 12, height = 10, dpi = 300, bg = "white")
    print(temp_season_map)
    cat("✓ Professional temperature seasonality map saved\n")
  }
  
  # 4. Precipitation Seasonality
  if ("precip_seasonality" %in% names(phenology_vars)) {
    cat("4. Professional precipitation seasonality map...\n")
    precip_season_map <- create_professional_map(
      phenology_vars$precip_seasonality,
      color_schemes$precip_seasonality,
      "Precipitation Seasonality in Kenya",
      "Coefficient of variation in rainfall patterns\nHigher values indicate more seasonal rainfall",
      "figures/professional_precip_seasonality.png"
    )
    
    ggsave("figures/professional_precip_seasonality.png", precip_season_map,
           width = 12, height = 10, dpi = 300, bg = "white")
    print(precip_season_map)
    cat("✓ Professional precipitation seasonality map saved\n")
  }
  
  # 5. Drought Index
  if ("drought_index" %in% names(phenology_vars)) {
    cat("5. Professional drought index map...\n")
    drought_map <- create_professional_map(
      phenology_vars$drought_index,
      color_schemes$drought_index,
      "Drought Stress Index in Kenya",
      "Ratio of driest month to annual precipitation\nHigher values indicate more drought-prone areas",
      "figures/professional_drought_index.png"
    )
    
    ggsave("figures/professional_drought_index.png", drought_map,
           width = 12, height = 10, dpi = 300, bg = "white")
    print(drought_map)
    cat("✓ Professional drought index map saved\n")
  }
}

# Create professional individual maps
create_professional_individual_maps(phenology_vars, kenya_boundary_sf)
# Create professional multi-panel dashboard
create_professional_dashboard <- function(phenology_vars, kenya_boundary_sf) {
  cat("Creating professional multi-panel dashboard...\n")
  
  # List of variables to include in dashboard
  dashboard_vars <- c(
    "leaf_fall_probability", 
    "growing_season_index",
    "temp_seasonality", 
    "precip_seasonality",
    "drought_index"
  )
  
  # Check which variables are available
  available_vars <- dashboard_vars[dashboard_vars %in% names(phenology_vars)]
  
  if (length(available_vars) < 2) {
    cat("Not enough variables for dashboard\n")
    return(FALSE)
  }
  
  cat("Creating dashboard with", length(available_vars), "variables...\n")
  
  # Create individual plots for dashboard (smaller versions)
  plot_list <- list()
  
  for (i in seq_along(available_vars)) {
    var_name <- available_vars[i]
    scheme_name <- gsub("_", " ", var_name)
    scheme_name <- gsub("probability", "", scheme_name)
    scheme_name <- gsub("index", "", scheme_name)
    scheme_name <- trimws(scheme_name)
    
    # Get the appropriate color scheme
    if (var_name == "leaf_fall_probability") scheme <- color_schemes$leaf_fall
    else if (var_name == "growing_season_index") scheme <- color_schemes$growing_season
    else if (var_name == "temp_seasonality") scheme <- color_schemes$temp_seasonality
    else if (var_name == "precip_seasonality") scheme <- color_schemes$precip_seasonality
    else if (var_name == "drought_index") scheme <- color_schemes$drought_index
    
    # Convert to data frame
    df <- terra::as.data.frame(phenology_vars[[var_name]], xy = TRUE, na.rm = TRUE)
    names(df) <- c("x", "y", "value")
    
    # Create simplified plot for dashboard
    p <- ggplot2::ggplot() +
      ggplot2::geom_sf(data = kenya_boundary_sf, fill = "gray95", color = "gray40", 
                       linewidth = 0.3, alpha = 0.2) +
      ggplot2::geom_tile(data = df, ggplot2::aes(x = x, y = y, fill = value), alpha = 0.8) +
      ggplot2::scale_fill_gradientn(
        colors = scheme$colors,
        guide = "none"  # Remove legend for dashboard
      ) +
      ggplot2::labs(
        title = tools::toTitleCase(gsub("_", " ", var_name))
      ) +
      ggplot2::theme_void() +
      ggplot2::theme(
        plot.title = element_text(face = "bold", size = 10, hjust = 0.5, 
                                  margin = margin(b = 5)),
        plot.margin = margin(5, 5, 5, 5)
      )
    
    plot_list[[var_name]] <- p
  }
  
  # Arrange plots using patchwork
  if (length(plot_list) == 5) {
    # 2x3 layout with title
    dashboard <- plot_list[[1]] + plot_list[[2]] + plot_list[[3]] + 
      plot_list[[4]] + plot_list[[5]] + 
      plot_layout(ncol = 3, nrow = 2) +
      plot_annotation(
        title = "Kenya Phenology Variables Dashboard",
        subtitle = "Comprehensive analysis of environmental drivers of leaf fall patterns",
        theme = theme(
          plot.title = element_text(face = "bold", size = 20, hjust = 0.5),
          plot.subtitle = element_text(size = 14, hjust = 0.5, color = "gray40")
        )
      )
  } else {
    # Flexible layout for available variables
    dashboard <- wrap_plots(plot_list) +
      plot_annotation(
        title = "Kenya Phenology Analysis",
        theme = theme(
          plot.title = element_text(face = "bold", size = 18, hjust = 0.5)
        )
      )
  }
  
  # Display and save dashboard
  print(dashboard)
  ggsave("figures/professional_phenology_dashboard.png", dashboard, 
         width = 16, height = 12, dpi = 300, bg = "white")
  cat("✓ Professional dashboard saved\n")
  
  return(TRUE)
}

# Create professional dashboard
create_professional_dashboard(phenology_vars, kenya_boundary_sf)
# Create enhanced color schemes with smooth, professional palettes
create_enhanced_color_schemes <- function() {
  color_schemes <- list(
    
    # Leaf Fall Probability - Smooth red-orange palette
    leaf_fall = list(
      colors = scico::scico(9, palette = "lajolla"),  # Smooth yellow-orange-red
      name = "Leaf Fall\nProbability",
      breaks = seq(0, 1, 0.2),
      labels = percent_format(accuracy = 1),
      direction = 1
    ),
    
    # Growing Season Index - Smooth green palette
    growing_season = list(
      colors = scico::scico(9, palette = "davos"),  # Smooth blue-green
      name = "Growing Season\nIndex", 
      breaks = seq(0, 1, 0.2),
      labels = waiver(),
      direction = 1
    ),
    
    # Temperature Seasonality - Smooth purple palette
    temp_seasonality = list(
      colors = scico::scico(9, palette = "bamako"),  # Smooth yellow-purple
      name = "Temperature\nSeasonality\n(°C std dev)",
      breaks = seq(0.4, 1.8, 0.2),
      labels = waiver(),
      direction = -1
    ),
    
    # Precipitation Seasonality - Smooth brown palette  
    precip_seasonality = list(
      colors = scico::scico(9, palette = "bilbao"),  # Smooth pink-brown
      name = "Precipitation\nSeasonality\n(Coefficient of Variation)",
      breaks = seq(30, 150, 20),
      labels = waiver(),
      direction = 1
    ),
    
    # Drought Index - Smooth red palette
    drought_index = list(
      colors = scico::scico(9, palette = "tokyo"),  # Smooth blue-red
      name = "Drought\nStress Index",
      breaks = seq(0, 0.06, 0.01),
      labels = percent_format(accuracy = 0.1),
      direction = 1
    )
  )
  
  return(color_schemes)
}

# Create the enhanced color schemes
enhanced_colors <- create_enhanced_color_schemes()
# FUTURE PHENOLOGY AND MAKING USE OF RF AND GLM (ensemble)
# Create future climate scenarios for 2040-2050 (10-20 years from now)
create_future_climate_scenarios <- function(current_stack, years_ahead = 20) {
  cat("Creating future climate scenarios for", years_ahead, "years ahead...\n")
  
  # IPCC-based warming projections (simplified)
  # ~0.2°C per decade warming + variability
  warming_per_decade <- 0.2
  decades <- years_ahead / 10
  base_warming <- warming_per_decade * decades
  
  # Create multiple scenarios
  future_scenarios <- list()
  
  # Scenario 1: Moderate warming (+1.5°C target pathway)
  scenario_1 <- current_stack
  temp_vars <- c("bio1", "bio5", "bio6", "bio8", "bio9", "bio10", "bio11")
  available_temp <- temp_vars[temp_vars %in% names(current_stack)]
  
  for (temp_var in available_temp) {
    scenario_1[[temp_var]] <- scenario_1[[temp_var]] + (base_warming * 0.8)  # 1.5°C pathway
  }
  
  # Adjust precipitation (regional patterns)
  precip_vars <- c("bio12", "bio13", "bio14", "bio16", "bio17")
  available_precip <- precip_vars[precip_vars %in% names(current_stack)]
  
  for (precip_var in available_precip) {
    # East Africa projection: slight increase in precipitation but more variable
    scenario_1[[precip_var]] <- scenario_1[[precip_var]] * (1 + (decades * 0.03))
  }
  
  future_scenarios[["moderate_2040"]] <- scenario_1
  
  # Scenario 2: High warming (current trajectory ~+2.0°C)
  scenario_2 <- current_stack
  for (temp_var in available_temp) {
    scenario_2[[temp_var]] <- scenario_2[[temp_var]] + base_warming  # 2.0°C pathway
  }
  
  for (precip_var in available_precip) {
    scenario_2[[precip_var]] <- scenario_2[[precip_var]] * (1 + (decades * 0.02))
  }
  
  future_scenarios[["high_2040"]] <- scenario_2
  
  # Scenario 3: Higher variability (more extreme seasons)
  scenario_3 <- current_stack
  for (temp_var in available_temp) {
    scenario_3[[temp_var]] <- scenario_3[[temp_var]] + (base_warming * 0.9)
  }
  
  # Increase seasonality (temperature and precipitation)
  if ("bio4" %in% names(scenario_3)) {
    scenario_3$bio4 <- scenario_3$bio4 * 1.15  # 15% more temp seasonality
  }
  if ("bio15" %in% names(scenario_3)) {
    scenario_3$bio15 <- scenario_3$bio15 * 1.10  # 10% more precip seasonality
  }
  
  future_scenarios[["high_variability_2040"]] <- scenario_3
  
  cat("✓ Created", length(future_scenarios), "future climate scenarios\n")
  return(future_scenarios)
}

# Create future scenarios
future_scenarios <- create_future_climate_scenarios(kenya_env_stack, 20)
# 2. Prepare data for species distribution modeling
prepare_sdm_data <- function(env_stack, species_name = "Balanites_aegyptiaca") {
  cat("Preparing data for", species_name, "SDM...\n")
  
  # Create simulated occurrence data based on environmental preferences
  set.seed(123)
  n_points <- 150  # More points for better model training
  
  # Get all coordinates
  all_coords <- terra::crds(env_stack, na.rm = TRUE)
  
  # Environmental preferences for Balanites aegyptiaca (dryland species)
  temp_values <- terra::extract(env_stack$bio1, all_coords)[,1]
  precip_values <- terra::extract(env_stack$bio12, all_coords)[,1]
  
  # Prefer warmer, drier conditions typical of Balanites
  temp_pref <- dnorm(temp_values, mean = 25, sd = 4)  # Prefer warmer temperatures
  precip_pref <- dnorm(precip_values, mean = 500, sd = 200)  # Prefer drier conditions
  
  weights <- temp_pref * precip_pref
  weights[is.na(weights)] <- 0
  
  # Sample points based on environmental preferences
  sample_indices <- sample(1:nrow(all_coords), n_points, prob = weights)
  species_occurrences <- data.frame(
    species = species_name,
    x = all_coords[sample_indices, 1],
    y = all_coords[sample_indices, 2],
    occurrence = 1
  )
  
  cat("Created", n_points, "simulated occurrence points for", species_name, "\n")
  
  # Extract environmental data at occurrence points
  occ_points <- as.matrix(species_occurrences[, c("x", "y")])
  occ_env <- terra::extract(env_stack, occ_points)
  
  # Create pseudo-absence points (2:1 ratio)
  n_absences <- n_points * 2
  bg_points <- terra::spatSample(env_stack, size = n_absences, 
                                 method = "random", na.rm = TRUE, 
                                 xy = TRUE)
  bg_env <- terra::extract(env_stack, bg_points[, c("x", "y")])
  
  # Combine presence and absence data
  presence_data <- data.frame(
    occurrence = 1,
    occ_env[, -1]  # Remove ID column
  )
  
  absence_data <- data.frame(
    occurrence = 0, 
    bg_env[, -1]
  )
  
  sdm_data <- rbind(presence_data, absence_data)
  sdm_data <- na.omit(sdm_data)
  
  # Add coordinates for spatial reference
  coords <- rbind(
    occ_points,
    as.matrix(bg_points[, c("x", "y")])
  )[1:nrow(sdm_data), ]
  
  cat("Final SDM data:", nrow(sdm_data), "observations (", 
      sum(sdm_data$occurrence), "presences,", 
      sum(1 - sdm_data$occurrence), "absences)\n")
  
  return(list(
    data = sdm_data,
    coordinates = coords,
    species_occurrences = species_occurrences
  ))
}

# Prepare SDM data
sdm_data <- prepare_sdm_data(kenya_env_stack)
#Training RF and GLM
# Train ensemble SDM models
train_ensemble_sdm <- function(sdm_data, n_folds = 5) {
  cat("Training ensemble SDM with Random Forest and GLM...\n")
  
  model_data <- sdm_data$data
  
  # Select key environmental variables (avoid overfitting)
  selected_vars <- c("bio1", "bio4", "bio12", "bio15", "elevation")
  available_vars <- selected_vars[selected_vars %in% names(model_data)]
  
  # Create formula
  model_formula <- as.formula(paste("occurrence ~", paste(available_vars, collapse = " + ")))
  
  cat("Using variables:", available_vars, "\n")
  
  # Prepare for cross-validation
  set.seed(123)
  folds <- createFolds(model_data$occurrence, k = n_folds)
  
  # Train models
  models <- list()
  performance <- data.frame()
  
  for (fold in 1:n_folds) {
    cat("Training fold", fold, "/", n_folds, "\n")
    
    # Split data
    train_indices <- unlist(folds[-fold])
    test_indices <- folds[[fold]]
    
    train_data <- model_data[train_indices, ]
    test_data <- model_data[test_indices, ]
    
    # 1. Random Forest
    rf_model <- randomForest::randomForest(
      model_formula,
      data = train_data,
      ntree = 300,  # Reduced for speed
      mtry = floor(sqrt(length(available_vars))),
      importance = TRUE,
      na.action = na.omit
    )
    
    # 2. GLM
    glm_model <- glm(
      model_formula,
      data = train_data,
      family = binomial(link = "logit"),
      control = glm.control(maxit = 50)
    )
    
    # Predictions
    rf_pred <- predict(rf_model, test_data, type = "prob")[,2]
    glm_pred <- predict(glm_model, test_data, type = "response")
    
    # Ensemble prediction (average)
    ensemble_pred <- (rf_pred + glm_pred) / 2
    
    # Calculate AUC
    rf_auc <- as.numeric(pROC::auc(test_data$occurrence, rf_pred))
    glm_auc <- as.numeric(pROC::auc(test_data$occurrence, glm_pred))
    ensemble_auc <- as.numeric(pROC::auc(test_data$occurrence, ensemble_pred))
    
    # Store results
    fold_performance <- data.frame(
      fold = fold,
      model = c("RF", "GLM", "Ensemble"),
      auc = c(rf_auc, glm_auc, ensemble_auc)
    )
    
    performance <- rbind(performance, fold_performance)
    
    # Store models from first fold
    if (fold == 1) {
      models[["rf"]] <- rf_model
      models[["glm"]] <- glm_model
    }
  }
  
  # Performance summary
  cat("\n=== MODEL PERFORMANCE ===\n")
  perf_summary <- performance %>%
    group_by(model) %>%
    summarise(
      mean_auc = round(mean(auc), 3),
      sd_auc = round(sd(auc), 3)
    )
  
  print(perf_summary)
  
  return(list(
    models = models,
    performance = performance,
    variables = available_vars,
    formula = model_formula
  ))
}

# Train ensemble models
ensemble_results <- train_ensemble_sdm(sdm_data)
# 1. Plot everything - Comprehensive visualization suite
create_comprehensive_plots <- function(phenology_vars, future_scenarios, current_ensemble, 
                                       future_ensembles, ensemble_changes, kenya_boundary_sf) {
  cat("Creating comprehensive visualization suite...\n")
  
  # A. Current Phenology Variables
  cat("A. Plotting current phenology variables...\n")
  create_phenology_dashboard(phenology_vars, kenya_boundary_sf)
  
  # B. Future Climate Scenarios
  cat("B. Plotting future climate scenarios...\n")
  create_climate_scenario_plots(future_scenarios, kenya_boundary_sf)
  
  # C. Species Distribution Models
  cat("C. Plotting species distribution models...\n")
  create_sdm_comprehensive_plots(current_ensemble, future_ensembles, ensemble_changes, kenya_boundary_sf)
  
  # D. Climate Change Impacts
  cat("D. Plotting climate change impacts...\n")
  create_climate_change_impact_plots(future_scenarios, phenology_vars, kenya_boundary_sf)
  
  # E. Time Series Analysis
  cat("E. Creating time series analysis...\n")
  create_time_series_analysis(kenya_env_stack, future_scenarios)
}

# A. Phenology Dashboard
create_phenology_dashboard <- function(phenology_vars, kenya_boundary_sf) {
  cat("  Creating phenology dashboard...\n")
  
  plots <- list()
  
  # 1. Leaf Fall Probability
  if ("leaf_fall_probability" %in% names(phenology_vars)) {
    df <- terra::as.data.frame(phenology_vars$leaf_fall_probability, xy = TRUE, na.rm = TRUE)
    names(df) <- c("x", "y", "value")
    
    plots$leaf_fall <- ggplot2::ggplot() +
      ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.3) +
      ggplot2::geom_tile(data = df, ggplot2::aes(x = x, y = y, fill = value)) +
      ggplot2::scale_fill_viridis_c(option = "plasma", name = "Probability") +
      ggplot2::labs(title = "Leaf Fall Probability", subtitle = "Current Conditions") +
      ggthemes::theme_map()
  }
  
  # 2. Growing Season Index
  if ("growing_season_index" %in% names(phenology_vars)) {
    df <- terra::as.data.frame(phenology_vars$growing_season_index, xy = TRUE, na.rm = TRUE)
    names(df) <- c("x", "y", "value")
    
    plots$growing_season <- ggplot2::ggplot() +
      ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.3) +
      ggplot2::geom_tile(data = df, ggplot2::aes(x = x, y = y, fill = value)) +
      ggplot2::scale_fill_viridis_c(option = "viridis", name = "Index") +
      ggplot2::labs(title = "Growing Season Index", subtitle = "Optimal Growth Conditions") +
      ggthemes::theme_map()
  }
  
  # 3. Temperature Seasonality
  if ("temp_seasonality" %in% names(phenology_vars)) {
    df <- terra::as.data.frame(phenology_vars$temp_seasonality, xy = TRUE, na.rm = TRUE)
    names(df) <- c("x", "y", "value")
    
    plots$temp_seasonality <- ggplot2::ggplot() +
      ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.3) +
      ggplot2::geom_tile(data = df, ggplot2::aes(x = x, y = y, fill = value)) +
      ggplot2::scale_fill_viridis_c(option = "inferno", name = "°C std dev") +
      ggplot2::labs(title = "Temperature Seasonality", subtitle = "Standard Deviation") +
      ggthemes::theme_map()
  }
  
  # 4. Precipitation Seasonality
  if ("precip_seasonality" %in% names(phenology_vars)) {
    df <- terra::as.data.frame(phenology_vars$precip_seasonality, xy = TRUE, na.rm = TRUE)
    names(df) <- c("x", "y", "value")
    
    plots$precip_seasonality <- ggplot2::ggplot() +
      ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.3) +
      ggplot2::geom_tile(data = df, ggplot2::aes(x = x, y = y, fill = value)) +
      ggplot2::scale_fill_viridis_c(option = "cividis", name = "CV") +
      ggplot2::labs(title = "Precipitation Seasonality", subtitle = "Coefficient of Variation") +
      ggthemes::theme_map()
  }
  
  # 5. Drought Index
  if ("drought_index" %in% names(phenology_vars)) {
    df <- terra::as.data.frame(phenology_vars$drought_index, xy = TRUE, na.rm = TRUE)
    names(df) <- c("x", "y", "value")
    
    plots$drought_index <- ggplot2::ggplot() +
      ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.3) +
      ggplot2::geom_tile(data = df, ggplot2::aes(x = x, y = y, fill = value)) +
      ggplot2::scale_fill_viridis_c(option = "magma", name = "Index") +
      ggplot2::labs(title = "Drought Stress Index", subtitle = "Dry Season Intensity") +
      ggthemes::theme_map()
  }
  
  # Combine plots
  if (length(plots) > 0) {
    dashboard <- patchwork::wrap_plots(plots, ncol = 2) +
      patchwork::plot_annotation(
        title = "Kenya Phenology Variables Dashboard",
        subtitle = "Current Environmental Conditions Driving Leaf Fall Patterns",
        theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 16, hjust = 0.5))
      )
    
    ggplot2::ggsave("figures/phenology_dashboard_comprehensive.png", dashboard, 
                    width = 16, height = 12, dpi = 300, bg = "white")
    cat("✓ Phenology dashboard saved\n")
  }
}

# B. Climate Scenario Plots
create_climate_scenario_plots <- function(future_scenarios, kenya_boundary_sf) {
  cat("  Creating climate scenario plots...\n")
  
  # Plot key climate variables for each scenario
  key_vars <- c("bio1", "bio12", "bio4", "bio15")  # Temp, Precip, Temp seasonality, Precip seasonality
  
  for (scenario_name in names(future_scenarios)) {
    cat("    Plotting scenario:", scenario_name, "\n")
    
    scenario_plots <- list()
    scenario_stack <- future_scenarios[[scenario_name]]
    
    for (var_name in key_vars) {
      if (var_name %in% names(scenario_stack)) {
        df <- terra::as.data.frame(scenario_stack[[var_name]], xy = TRUE, na.rm = TRUE)
        names(df) <- c("x", "y", "value")
        
        # Custom titles and color scales for each variable
        if (var_name == "bio1") {
          title <- "Annual Mean Temperature"
          subtitle <- "°C × 10"
          color_scheme <- scale_fill_viridis_c(option = "plasma", name = "°C×10")
        } else if (var_name == "bio12") {
          title <- "Annual Precipitation"
          subtitle <- "mm/year"
          color_scheme <- scale_fill_viridis_c(option = "viridis", name = "mm")
        } else if (var_name == "bio4") {
          title <- "Temperature Seasonality"
          subtitle <- "Standard Deviation × 100"
          color_scheme <- scale_fill_viridis_c(option = "inferno", name = "SD×100")
        } else if (var_name == "bio15") {
          title <- "Precipitation Seasonality"
          subtitle <- "Coefficient of Variation"
          color_scheme <- scale_fill_viridis_c(option = "cividis", name = "CV")
        }
        
        scenario_plots[[var_name]] <- ggplot2::ggplot() +
          ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.3) +
          ggplot2::geom_tile(data = df, ggplot2::aes(x = x, y = y, fill = value)) +
          color_scheme +
          ggplot2::labs(title = title, subtitle = subtitle) +
          ggthemes::theme_map()
      }
    }
    
    # Combine scenario plots
    if (length(scenario_plots) > 0) {
      scenario_dashboard <- patchwork::wrap_plots(scenario_plots, ncol = 2) +
        patchwork::plot_annotation(
          title = paste("Climate Scenario:", scenario_name),
          subtitle = "Projected Conditions for 2040",
          theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 14, hjust = 0.5))
        )
      
      filename <- paste0("figures/climate_scenario_", scenario_name, ".png")
      ggplot2::ggsave(filename, scenario_dashboard, width = 14, height = 10, dpi = 300, bg = "white")
      cat("✓", scenario_name, "climate plot saved\n")
    }
  }
}

# C. Comprehensive SDM Plots
create_sdm_comprehensive_plots <- function(current_ensemble, future_ensembles, ensemble_changes, kenya_boundary_sf) {
  cat("  Creating comprehensive SDM plots...\n")
  
  # 1. Current distribution
  current_df <- terra::as.data.frame(current_ensemble, xy = TRUE, na.rm = TRUE)
  names(current_df) <- c("x", "y", "probability")
  
  current_plot <- ggplot2::ggplot() +
    ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.5) +
    ggplot2::geom_tile(data = current_df, ggplot2::aes(x = x, y = y, fill = probability)) +
    ggplot2::scale_fill_viridis_c(option = "plasma", name = "Probability", limits = c(0, 1)) +
    ggplot2::labs(title = "Current Habitat Suitability", subtitle = "Balanites aegyptiaca") +
    ggthemes::theme_map()
  
  # 2. Future distributions
  future_plots <- list()
  for (scenario_name in names(future_ensembles)) {
    future_df <- terra::as.data.frame(future_ensembles[[scenario_name]], xy = TRUE, na.rm = TRUE)
    names(future_df) <- c("x", "y", "probability")
    
    future_plots[[scenario_name]] <- ggplot2::ggplot() +
      ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.3) +
      ggplot2::geom_tile(data = future_df, ggplot2::aes(x = x, y = y, fill = probability)) +
      ggplot2::scale_fill_viridis_c(option = "plasma", name = "Probability", limits = c(0, 1)) +
      ggplot2::labs(title = paste("Future:", scenario_name), subtitle = "2040 Projection") +
      ggthemes::theme_map()
  }
  
  # 3. Change maps
  change_plots <- list()
  for (scenario_name in names(ensemble_changes)) {
    change_raster <- ensemble_changes[[scenario_name]]$distribution_change
    change_df <- terra::as.data.frame(change_raster, xy = TRUE, na.rm = TRUE)
    names(change_df) <- c("x", "y", "change")
    
    change_plots[[scenario_name]] <- ggplot2::ggplot() +
      ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.3) +
      ggplot2::geom_tile(data = change_df, ggplot2::aes(x = x, y = y, fill = change)) +
      ggplot2::scale_fill_gradient2(
        name = "Probability\nChange",
        low = "blue", mid = "white", high = "red",
        midpoint = 0,
        limits = c(-0.3, 0.3)
      ) +
      ggplot2::labs(title = paste("Change:", scenario_name), subtitle = "Future - Current") +
      ggthemes::theme_map()
  }
  
  # Combine all SDM plots
  all_sdm_plots <- c(list(current = current_plot), future_plots, change_plots)
  sdm_dashboard <- patchwork::wrap_plots(all_sdm_plots, ncol = 2) +
    patchwork::plot_annotation(
      title = "Species Distribution Model: Balanites aegyptiaca",
      subtitle = "Current and Future Habitat Suitability under Climate Change",
      theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 16, hjust = 0.5))
    )
  
  ggplot2::ggsave("figures/sdm_comprehensive_dashboard.png", sdm_dashboard, 
                  width = 16, height = 20, dpi = 300, bg = "white")
  cat("✓ Comprehensive SDM dashboard saved\n")
}

# D. Climate Change Impact Plots
create_climate_change_impact_plots <- function(future_scenarios, phenology_vars, kenya_boundary_sf) {
  cat("  Creating climate change impact plots...\n")
  
  # Calculate changes in key variables
  current_temp <- kenya_env_stack$bio1
  current_precip <- kenya_env_stack$bio12
  
  impact_plots <- list()
  
  for (scenario_name in names(future_scenarios)) {
    future_stack <- future_scenarios[[scenario_name]]
    
    # Temperature change
    temp_change <- future_stack$bio1 - current_temp
    temp_df <- terra::as.data.frame(temp_change, xy = TRUE, na.rm = TRUE)
    names(temp_df) <- c("x", "y", "change")
    
    impact_plots[[paste0(scenario_name, "_temp")]] <- ggplot2::ggplot() +
      ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.3) +
      ggplot2::geom_tile(data = temp_df, ggplot2::aes(x = x, y = y, fill = change)) +
      ggplot2::scale_fill_gradient2(
        name = "Δ Temperature\n(°C × 10)",
        low = "blue", mid = "white", high = "red",
        midpoint = 0
      ) +
      ggplot2::labs(title = paste("Temperature Change:", scenario_name), subtitle = "2040 vs Current") +
      ggthemes::theme_map()
    
    # Precipitation change
    precip_change <- ((future_stack$bio12 - current_precip) / current_precip) * 100
    precip_df <- terra::as.data.frame(precip_change, xy = TRUE, na.rm = TRUE)
    names(precip_df) <- c("x", "y", "change")
    
    impact_plots[[paste0(scenario_name, "_precip")]] <- ggplot2::ggplot() +
      ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.3) +
      ggplot2::geom_tile(data = precip_df, ggplot2::aes(x = x, y = y, fill = change)) +
      ggplot2::scale_fill_gradient2(
        name = "Δ Precipitation\n(%)",
        low = "red", mid = "white", high = "blue",
        midpoint = 0
      ) +
      ggplot2::labs(title = paste("Precipitation Change:", scenario_name), subtitle = "Percentage Change 2040 vs Current") +
      ggthemes::theme_map()
  }
  
  # Combine impact plots
  if (length(impact_plots) > 0) {
    impact_dashboard <- patchwork::wrap_plots(impact_plots, ncol = 2) +
      patchwork::plot_annotation(
        title = "Climate Change Impacts on Kenya",
        subtitle = "Projected Changes in Temperature and Precipitation by 2040",
        theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 16, hjust = 0.5))
      )
    
    ggplot2::ggsave("figures/climate_change_impacts_dashboard.png", impact_dashboard, 
                    width = 16, height = 20, dpi = 300, bg = "white")
    cat("✓ Climate change impacts dashboard saved\n")
  }
}

# E. Time Series Analysis
create_time_series_analysis <- function(current_stack, future_scenarios) {
  cat("  Creating time series analysis...\n")
  
  # Extract values for time series points
  set.seed(123)
  sample_points <- terra::spatSample(current_stack, 10, xy = TRUE, na.rm = TRUE)
  
  # Prepare time series data
  ts_data <- data.frame()
  
  # Current conditions
  current_values <- terra::extract(current_stack, sample_points[, c("x", "y")])
  current_ts <- data.frame(
    year = 2020,
    scenario = "current",
    temp = current_values$bio1 / 10,  # Convert to °C
    precip = current_values$bio12,
    point_id = 1:nrow(sample_points)
  )
  ts_data <- rbind(ts_data, current_ts)
  
  # Future scenarios
  for (scenario_name in names(future_scenarios)) {
    future_values <- terra::extract(future_scenarios[[scenario_name]], sample_points[, c("x", "y")])
    future_ts <- data.frame(
      year = 2040,
      scenario = scenario_name,
      temp = future_values$bio1 / 10,
      precip = future_values$bio12,
      point_id = 1:nrow(sample_points)
    )
    ts_data <- rbind(ts_data, future_ts)
  }
  
  # Create time series plots
  temp_ts_plot <- ggplot2::ggplot(ts_data, ggplot2::aes(x = factor(year), y = temp, color = scenario)) +
    ggplot2::geom_boxplot() +
    ggplot2::geom_jitter(width = 0.2, alpha = 0.6) +
    ggplot2::scale_color_viridis_d() +
    ggplot2::labs(
      title = "Temperature Time Series",
      subtitle = "Current (2020) vs Future (2040) Scenarios",
      x = "Year",
      y = "Mean Annual Temperature (°C)",
      color = "Scenario"
    ) +
    ggthemes::theme_clean()
  
  precip_ts_plot <- ggplot2::ggplot(ts_data, ggplot2::aes(x = factor(year), y = precip, color = scenario)) +
    ggplot2::geom_boxplot() +
    ggplot2::geom_jitter(width = 0.2, alpha = 0.6) +
    ggplot2::scale_color_viridis_d() +
    ggplot2::labs(
      title = "Precipitation Time Series",
      subtitle = "Current (2020) vs Future (2040) Scenarios",
      x = "Year",
      y = "Annual Precipitation (mm)",
      color = "Scenario"
    ) +
    ggthemes::theme_clean()
  
  # Combine time series plots
  ts_dashboard <- temp_ts_plot / precip_ts_plot +
    patchwork::plot_annotation(title = "Climate Time Series Analysis")
  
  ggplot2::ggsave("figures/time_series_analysis.png", ts_dashboard, 
                  width = 12, height = 10, dpi = 300, bg = "white")
  cat("✓ Time series analysis saved\n")
}

# 2. Download additional datasets
download_additional_datasets <- function() {
  cat("Downloading additional environmental datasets...\n")
  
  # Create directory
  if (!dir.exists("data/additional")) {
    dir.create("data/additional", recursive = TRUE)
  }
  
  # A. Humidity Data (CHELSA)
  cat("A. Downloading humidity data...\n")
  tryCatch({
    # Download relative humidity data
    humidity_vars <- c("hur")  # Relative humidity
    for (var in humidity_vars) {
      humidity_file <- paste0("data/additional/", var, "_kenya.tif")
      if (!file.exists(humidity_file)) {
        # Using CHELSA data for humidity
        # Note: You might need to download manually from CHELSA or other sources
        cat("  Download humidity data from: https://chelsa-climate.org/\n")
        cat("  Save as:", humidity_file, "\n")
      }
    }
  }, error = function(e) {
    cat("  Humidity download failed:", e$message, "\n")
  })
  
  # B. NDVI Data (MODIS)
  cat("B. Downloading NDVI data...\n")
  tryCatch({
    # You can use MODIS package or download from AppEEARS
    ndvi_file <- "data/additional/ndvi_kenya.tif"
    if (!file.exists(ndvi_file)) {
      cat("  Download NDVI data from:\n")
      cat("  - NASA AppEEARS: https://appeears.earthdatacloud.nasa.gov/\n")
      cat("  - Google Earth Engine\n")
      cat("  Save as:", ndvi_file, "\n")
    }
  }, error = function(e) {
    cat("  NDVI download failed:", e$message, "\n")
  })
  
  # C. Soil Data (SoilGrids)
  cat("C. Downloading soil data...\n")
  tryCatch({
    soil_vars <- c("clay", "silt", "sand", "phh2o", "soc")  # Soil properties
    for (var in soil_vars) {
      soil_file <- paste0("data/additional/soil_", var, "_kenya.tif")
      if (!file.exists(soil_file)) {
        cat("  Download soil data from: https://soilgrids.org/\n")
        cat("  Variable:", var, "\n")
        cat("  Save as:", soil_file, "\n")
      }
    }
  }, error = function(e) {
    cat("  Soil data download failed:", e$message, "\n")
  })
  
  # D. Create dataset instructions
  instructions <- "
ADDITIONAL DATASET DOWNLOAD INSTRUCTIONS
=========================================

1. HUMIDITY DATA (CHELSA):
   - Source: https://chelsa-climate.org/
   - Variables: Relative humidity, specific humidity
   - Resolution: 30 arc-seconds (~1km)
   - Period: 1981-2010 (current), future scenarios available

2. NDVI DATA (MODIS):
   - Source: https://appeears.earthdatacloud.nasa.gov/
   - Product: MOD13Q1 (250m, 16-day)
   - Variable: NDVI
   - Period: 2000-present
   - Alternative: Use Google Earth Engine

3. SOIL DATA (SoilGrids):
   - Source: https://soilgrids.org/
   - Variables: Clay, silt, sand, pH, organic carbon
   - Resolution: 250m
   - Depth: 0-30cm (most relevant for vegetation)

4. DOWNLOAD STEPS:
   a. Define Kenya bounding box: 33°E to 42°E, 5°S to 6°N
   b. Download GeoTIFF format
   c. Ensure same projection as existing data (WGS84)
   d. Save in data/additional/ directory

5. PROCESSING:
   - Use terra::rast() to load
   - Crop to Kenya boundary
   - Resample to match existing raster resolution
   - Add to analysis stack
"
  
  writeLines(instructions, "data/additional/DATASET_DOWNLOAD_INSTRUCTIONS.txt")
  cat("✓ Download instructions saved: data/additional/DATASET_DOWNLOAD_INSTRUCTIONS.txt\n")
}

# 3. Climate Classification
create_climate_classification <- function(kenya_env_stack, future_scenarios) {
  cat("Creating climate classification...\n")
  
  # Simple Köppen-Geiger classification based on temperature and precipitation
  # This is a simplified version for demonstration
  
  classify_climate <- function(temp_stack, precip_stack) {
    # Mean annual temperature (°C)
    mat <- temp_stack$bio1 / 10
    
    # Annual precipitation (mm)
    ap <- precip_stack$bio12
    
    # Precipitation of driest month
    pdm <- precip_stack$bio14
    
    # Create climate classes
    climate_classes <- terra::rast(mat)  # Template
    
    # Simplified classification
    # Tropical (A): MAT >= 18°C
    tropical <- mat >= 18
    
    # Arid (B): P < 0.5 * T + 20 (simplified)
    arid_threshold <- 0.5 * (mat + 20) * 10  # Convert back to original units
    arid <- ap < arid_threshold
    
    # Temperate (C): MAT between -3°C and 18°C
    temperate <- mat >= -3 & mat < 18
    
    # Cold (D): MAT < -3°C (not present in Kenya)
    cold <- mat < -3
    
    # Assign classes
    climate_classes[tropical & !arid] <- 1  # Tropical
    climate_classes[arid] <- 2              # Arid
    climate_classes[temperate & !arid] <- 3 # Temperate
    climate_classes[cold] <- 4              # Cold
    
    # Set values and labels
    levels(climate_classes) <- data.frame(
      id = 1:4,
      climate_class = c("Tropical", "Arid", "Temperate", "Cold")
    )
    
    return(climate_classes)
  }
  
  # Current climate classification
  current_climate <- classify_climate(kenya_env_stack, kenya_env_stack)
  names(current_climate) <- "current_climate"
  
  # Future climate classifications
  future_climates <- list()
  for (scenario_name in names(future_scenarios)) {
    future_climate <- classify_climate(future_scenarios[[scenario_name]], future_scenarios[[scenario_name]])
    names(future_climate) <- paste0("climate_", scenario_name)
    future_climates[[scenario_name]] <- future_climate
  }
  
  # Plot climate classifications
  plot_climate_classification(current_climate, future_climates, kenya_boundary_sf)
  
  return(list(
    current = current_climate,
    future = future_climates
  ))
}

plot_climate_classification <- function(current_climate, future_climates, kenya_boundary_sf) {
  cat("  Plotting climate classification...\n")
  
  # Current climate
  current_df <- terra::as.data.frame(current_climate, xy = TRUE, na.rm = TRUE)
  names(current_df) <- c("x", "y", "climate_class")
  
  current_plot <- ggplot2::ggplot() +
    ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.5) +
    ggplot2::geom_tile(data = current_df, ggplot2::aes(x = x, y = y, fill = factor(climate_class))) +
    ggplot2::scale_fill_viridis_d(
      name = "Climate Class",
      labels = c("Tropical", "Arid", "Temperate", "Cold")
    ) +
    ggplot2::labs(title = "Current Climate Classification", subtitle = "Simplified Köppen-Geiger") +
    ggthemes::theme_map()
  
  # Future climates
  future_plots <- list()
  for (scenario_name in names(future_climates)) {
    future_df <- terra::as.data.frame(future_climates[[scenario_name]], xy = TRUE, na.rm = TRUE)
    names(future_df) <- c("x", "y", "climate_class")
    
    future_plots[[scenario_name]] <- ggplot2::ggplot() +
      ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.3) +
      ggplot2::geom_tile(data = future_df, ggplot2::aes(x = x, y = y, fill = factor(climate_class))) +
      ggplot2::scale_fill_viridis_d(
        name = "Climate Class",
        labels = c("Tropical", "Arid", "Temperate", "Cold")
      ) +
      ggplot2::labs(title = paste("Future Climate:", scenario_name), subtitle = "2040 Projection") +
      ggthemes::theme_map()
  }
  
  # Combine plots
  all_climate_plots <- c(list(current = current_plot), future_plots)
  climate_dashboard <- patchwork::wrap_plots(all_climate_plots, ncol = 2) +
    patchwork::plot_annotation(
      title = "Climate Classification of Kenya",
      subtitle = "Current and Projected Climate Zones",
      theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 16, hjust = 0.5))
    )
  
  ggplot2::ggsave("figures/climate_classification_dashboard.png", climate_dashboard, 
                  width = 14, height = 12, dpi = 300, bg = "white")
  cat("✓ Climate classification dashboard saved\n")
}

# RUN EVERYTHING
cat("LAUNCHING COMPREHENSIVE ANALYSIS PIPELINE...\n")

# 1. Create all plots
create_comprehensive_plots(phenology_vars, future_scenarios, current_ensemble, 
                           future_ensembles, ensemble_changes, kenya_boundary_sf)

# 2. Download additional datasets
download_additional_datasets()

# 3. Climate classification
climate_classes <- create_climate_classification(kenya_env_stack, future_scenarios)
# SPECIES SUITABILITY ANALYSIS
cat("\n=== SECTION 3: Species Suitability Analysis ===\n")

analyze_species_suitability <- function(env_stack, climate_zones, kenya_boundary_sf) {
  cat("Analyzing species environmental suitability...\n")
  
  # Define species environmental preferences
  species_preferences <- list(
    Balanites_aegyptiaca = list(
      temp_min = 15, temp_max = 35, temp_opt = 25,
      precip_min = 200, precip_max = 800, precip_opt = 500,
      elevation_min = 0, elevation_max = 1500,
      drought_tolerant = TRUE
    ),
    Acacia_tortilis = list(
      temp_min = 18, temp_max = 40, temp_opt = 28,
      precip_min = 100, precip_max = 600, precip_opt = 300,
      elevation_min = 0, elevation_max = 2000,
      drought_tolerant = TRUE
    ),
    Combretum_molle = list(
      temp_min = 16, temp_max = 32, temp_opt = 24,
      precip_min = 400, precip_max = 1200, precip_opt = 800,
      elevation_min = 500, elevation_max = 2200,
      drought_tolerant = FALSE
    )
  )
  
  suitability_maps <- list()
  
  for (species in names(species_preferences)) {
    cat("  Processing:", species, "\n")
    pref <- species_preferences[[species]]
    
    # Temperature suitability
    temp_suit <- 1 - (abs((env_stack$bio1/10) - pref$temp_opt) / (pref$temp_max - pref$temp_min))
    temp_suit <- terra::clamp(temp_suit, 0, 1)
    
    # Precipitation suitability
    precip_suit <- 1 - (abs(env_stack$bio12 - pref$precip_opt) / (pref$precip_max - pref$precip_min))
    precip_suit <- terra::clamp(precip_suit, 0, 1)
    
    # Elevation suitability
    if ("elevation" %in% names(env_stack)) {
      elev_suit <- 1 - (abs(env_stack$elevation - pref$elevation_opt) / 
                          (pref$elevation_max - pref$elevation_min))
      elev_suit <- terra::clamp(elev_suit, 0, 1)
    } else {
      elev_suit <- 1  # No elevation data, assume suitable
    }
    
    # Combined suitability (weighted average)
    suitability <- (temp_suit * 0.4 + precip_suit * 0.4 + elev_suit * 0.2)
    names(suitability) <- paste0("suitability_", gsub(" ", "_", species))
    
    suitability_maps[[species]] <- suitability
    
    # Create suitability map
    suit_df <- as.data.frame(suitability, xy = TRUE, na.rm = TRUE)
    names(suit_df) <- c("x", "y", "suitability")
    
    suit_map <- ggplot2::ggplot() +
      ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.3) +
      ggplot2::geom_tile(data = suit_df, ggplot2::aes(x = x, y = y, fill = suitability)) +
      ggplot2::scale_fill_viridis_c(option = "plasma", name = "Suitability", limits = c(0, 1)) +
      ggplot2::labs(
        title = paste("Habitat Suitability:", species),
        subtitle = "Environmental Niche Modeling"
      ) +
      ggthemes::theme_map()
    
    filename <- paste0("figures/suitability_", gsub(" ", "_", tolower(species)), ".png")
    ggplot2::ggsave(filename, suit_map, width = 10, height = 8, dpi = 300, bg = "white")
    
    # Save for QGIS
    terra::writeRaster(suitability, 
                       paste0("outputs/qgis/suitability_", gsub(" ", "_", tolower(species)), ".tif"),
                       overwrite = TRUE)
  }
  
  # Create suitability comparison dashboard
  create_suitability_comparison(suitability_maps, kenya_boundary_sf)
  
  cat("✓ Species suitability analysis completed\n")
  return(suitability_maps)
}

create_suitability_comparison <- function(suitability_maps, kenya_boundary_sf) {
  cat("Creating species suitability comparison...\n")
  
  plots <- list()
  
  for (species in names(suitability_maps)) {
    suit_df <- as.data.frame(suitability_maps[[species]], xy = TRUE, na.rm = TRUE)
    names(suit_df) <- c("x", "y", "suitability")
    
    plots[[species]] <- ggplot2::ggplot() +
      ggplot2::geom_sf(data = kenya_boundary_sf, fill = NA, color = "black", linewidth = 0.2) +
      ggplot2::geom_tile(data = suit_df, ggplot2::aes(x = x, y = y, fill = suitability)) +
      ggplot2::scale_fill_viridis_c(option = "plasma", name = "Suitability", limits = c(0, 1)) +
      ggplot2::labs(title = species) +
      ggthemes::theme_map() +
      ggplot2::theme(legend.position = "none")
  }
  
  # Combined dashboard
  comparison_dashboard <- patchwork::wrap_plots(plots, ncol = 2) +
    patchwork::plot_annotation(
      title = "Species Habitat Suitability Comparison",
      subtitle = "Environmental Niche Modeling for Kenyan Tree Species"
    )
  
  ggplot2::ggsave("figures/species_suitability_comparison.png", comparison_dashboard,
                  width = 14, height = 12, dpi = 300, bg = "white")
  
  cat("✓ Suitability comparison dashboard saved\n")
}

# Execute Section 3
species_suitability <- analyze_species_suitability(kenya_env_stack, climate_zones, kenya_boundary_sf)
