#' Process and Visualize IMS Snow Cover for Europe
#' 
#' IMS data values:
#'   0 = Outside coverage
#'   1 = Open water
#'   2 = Land (no snow)
#'   3 = Sea ice
#'   4 = Snow-covered land

library(terra)
library(ggplot2)
library(tidyterra)
library(rnaturalearth)
library(sf)
library(glue)
library(fs)

# Define Europe extent (lon_min, lon_max, lat_min, lat_max)
EUROPE_EXTENT <- ext(-25, 50, 35, 72)

# Color scheme for IMS categories
IMS_COLORS <- c(
  "0" = "transparent",  # Outside coverage
  "1" = "#1a5276",      # Open water (dark blue)
  "2" = "#a9dfbf",      # Land - no snow (light green)
  "3" = "#85c1e9",      # Sea ice (light blue)
  "4" = "#ffffff"       # Snow (white)
)

IMS_LABELS <- c(
  "0" = "No data",
  "1" = "Water",
  "2" = "Land (no snow)",
  "3" = "Sea ice",
  "4" = "Snow"
)

#' Load and crop IMS raster to Europe
#' @param tif_path Path to IMS GeoTIFF
#' @param target_crs CRS for output (default: WGS84)
#' @return SpatRaster cropped to Europe
load_ims_europe <- function(tif_path, 
                            extent = EUROPE_EXTENT,
                            target_crs = "EPSG:4326") {
  
  r <- rast(tif_path)
  
  # IMS uses a polar stereographic projection
  # We need to reproject to WGS84 for proper Europe cropping
  message("Reprojecting to ", target_crs, "...")
  
  # Create a template raster for Europe in target CRS
  # Resolution ~4km in degrees (roughly 0.04 degrees)
  template <- rast(
    extent = extent,
    resolution = 0.04,
    crs = target_crs
  )
  
  # Reproject using nearest neighbor (categorical data!)
  r_europe <- project(r, template, method = "near")
  
  # Set category names
  levels(r_europe) <- data.frame(
    id = 0:4,
    category = c("No data", "Water", "Land (no snow)", "Sea ice", "Snow")
  )
  
  r_europe
}

#' Calculate snow coverage statistics for Europe
#' @param r SpatRaster with IMS data
#' @return Named list with coverage stats
calc_snow_stats <- function(r) {
  vals <- values(r, na.rm = TRUE)
  
  # Only count land cells (categories 2 and 4)
  land_cells <- sum(vals %in% c(2, 4))
  snow_cells <- sum(vals == 4)
  
  list(
    total_cells = length(vals),
    land_cells = land_cells,
    snow_cells = snow_cells,
    snow_pct = round(100 * snow_cells / land_cells, 1),
    ice_cells = sum(vals == 3),
    water_cells = sum(vals == 1)
  )
}

#' Create publication-quality snow cover map
#' @param r SpatRaster with IMS data for Europe
#' @param date Date of the data
#' @param output_path Optional: save to file
#' @return ggplot object
plot_snow_europe <- function(r, 
                             date = NULL,
                             output_path = NULL,
                             show_stats = TRUE) {
  
  # Get Europe boundaries
  europe <- ne_countries(scale = "medium", continent = "Europe", returnclass = "sf")
  europe <- st_crop(europe, st_bbox(c(xmin = -25, xmax = 50, ymin = 35, ymax = 72)))
  
  # Calculate stats
  stats <- calc_snow_stats(r)
  
  # Build title
  title_text <- "European Snow Cover"
  if (!is.null(date)) {
    title_text <- glue("{title_text} — {format(as.Date(date), '%B %d, %Y')}")
  }
  
  subtitle_text <- NULL
  if (show_stats) {
    subtitle_text <- glue("{stats$snow_pct}% of land area covered in snow")
  }
  
  # Create plot
  p <- ggplot() +
    # Snow/ice raster layer
    geom_spatraster(data = r) +
    
    # Country boundaries
    geom_sf(data = europe, fill = NA, color = "grey30", linewidth = 0.2) +
    
    # Custom discrete color scale
    scale_fill_manual(
      values = IMS_COLORS,
      labels = IMS_LABELS,
      na.value = "transparent",
      name = NULL,
      guide = guide_legend(override.aes = list(color = "grey30", linewidth = 0.3))
    ) +
    
    # Coordinate system
    coord_sf(
      xlim = c(-25, 50),
      ylim = c(35, 72),
      expand = FALSE
    ) +
    
    # Labels
    labs(
      title = title_text,
      subtitle = subtitle_text,
      caption = "Data: NOAA/NSIDC IMS Daily Snow and Ice Analysis (DOI: 10.7265/N52R3PMC)"
    ) +
    
    # Theme
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(color = "grey40"),
      plot.caption = element_text(color = "grey50", size = 8),
      legend.position = "bottom",
      legend.direction = "horizontal",
      panel.grid = element_line(color = "grey90", linewidth = 0.2),
      panel.background = element_rect(fill = "#f0f4f8", color = NA),
      plot.background = element_rect(fill = "white", color = NA)
    )
  
  # Save if path provided
  if (!is.null(output_path)) {
    dir_create(dirname(output_path))
    ggsave(output_path, p, width = 10, height = 8, dpi = 150, bg = "white")
    message("Saved: ", output_path)
  }
  
  p
}

#' Alternative: Continuous snow cover visualization
#' Better for showing gradients if using fractional snow cover data
plot_snow_continuous <- function(r,
                                 date = NULL,
                                 output_path = NULL) {
  
  # Convert to binary snow/no-snow for continuous viz
  # 4 = snow, everything else = NA or 0
  r_snow <- r
  r_snow[r_snow != 4] <- NA
  
  europe <- ne_countries(scale = "medium", continent = "Europe", returnclass = "sf")
  europe <- st_crop(europe, st_bbox(c(xmin = -25, xmax = 50, ymin = 35, ymax = 72)))
  
  title_text <- "European Snow Cover"
  if (!is.null(date)) {
    title_text <- glue("{title_text} — {format(as.Date(date), '%B %d, %Y')}")
  }
  
  p <- ggplot() +
    # Base map - land
    geom_sf(data = europe, fill = "#e8e8e8", color = "grey60", linewidth = 0.2) +
    
    # Snow overlay
    geom_spatraster(data = r_snow) +
    scale_fill_gradient(
      low = "#cce5ff",
      high = "#ffffff",
      na.value = "transparent",
      guide = "none"
    ) +
    
    # Country boundaries on top
    geom_sf(data = europe, fill = NA, color = "grey40", linewidth = 0.3) +
    
    coord_sf(xlim = c(-25, 50), ylim = c(35, 72), expand = FALSE) +
    
    labs(
      title = title_text,
      caption = "Data: NOAA/NSIDC IMS | White = Snow covered"
    ) +
    
    theme_void(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      plot.caption = element_text(color = "grey50", size = 8, hjust = 0.5),
      plot.margin = margin(10, 10, 10, 10)
    )
  
  if (!is.null(output_path)) {
    dir_create(dirname(output_path))
    ggsave(output_path, p, width = 10, height = 8, dpi = 150, bg = "white")
    message("Saved: ", output_path)
  }
  
  p
}

# Run when sourced directly
if (sys.nframe() == 0) {
  # Example: process a file
  # source("R/01_download_ims_data.R")
  # tif_file <- download_latest_ims()
  # r <- load_ims_europe(tif_file)
  # plot_snow_europe(r, date = Sys.Date(), output_path = "plots/snow_europe_latest.png")
  
  message("Functions loaded. Use:")
  message("  r <- load_ims_europe('path/to/ims.tif')")
  message("  plot_snow_europe(r, date = '2024-01-15')")
}
