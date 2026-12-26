#' Download NOAA IMS Daily Snow and Ice Data
#' 
#' Downloads GeoTIFF files from:
#'   - USNIC operational server (current data): https://usicecenter.gov/Products/ImsData
#'   - NSIDC archive (historical data): https://nsidc.org/data/g02156/versions/1
#' 
#' Citation: U.S. National Ice Center. (2008). IMS Daily Northern Hemisphere 
#'           Snow and Ice Analysis at 1 km, 4 km, and 24 km Resolutions. 
#'           DOI: 10.7265/N52R3PMC

library(httr2)
library(glue)
library(fs)

# ============================================================================
# USNIC OPERATIONAL SERVER (for current/near-real-time data)
# ============================================================================

#' Product IDs for USNIC downloads
#' These are the pId values used by usicecenter.gov
USNIC_PRODUCT_IDS <- list(
  geotiff_4km = 65,
  geotiff_1km = 66,
  asc_4km = 58,
  asc_1km = 59,
  asc_24km = 57,
  netcdf_4km = 232,
  netcdf_1km = 233
)

#' Download current IMS data from USNIC operational server
#' This provides the most recent available data (typically today or yesterday)
#' 
#' @param output_dir Directory to save files
#' @param resolution "1km" or "4km"
#' @param overwrite Logical: overwrite existing files?
#' @return Path to downloaded file (or NULL if failed)
download_ims_current <- function(output_dir = "data/raw",
                                 resolution = "4km",
                                 overwrite = FALSE) {
  
  # Get product ID
  pid <- if (resolution == "1km") {
    USNIC_PRODUCT_IDS$geotiff_1km
  } else {
    USNIC_PRODUCT_IDS$geotiff_4km
  }
  
  url <- glue("https://usicecenter.gov/File/DownloadCurrent?pId={pid}")
  
  # Create output directory
  dir_create(output_dir)
  
  # Output filename with today's date (we'll rename if needed after checking metadata)
  out_file <- file.path(
    output_dir,
    glue("ims_current_{resolution}.tif.gz")
  )
  
  final_file <- file.path(
    output_dir,
    glue("ims_{format(Sys.Date(), '%Y%m%d')}_{resolution}.tif")
  )
  
  # Skip if final file exists and not overwriting
  if (file_exists(final_file) && !overwrite) {
    message(glue("File exists: {final_file}"))
    return(final_file)
  }
  
  message(glue("Downloading current IMS data from USNIC: {url}"))
  
  tryCatch({
    req <- request(url) |>
      req_timeout(180) |>  # Longer timeout for potentially large files
      req_retry(max_tries = 3, backoff = ~ 10)
    
    resp <- req_perform(req)
    
    if (resp_status(resp) == 200) {
      # Save compressed file
      writeBin(resp_body_raw(resp), out_file)
      message(glue("Downloaded: {out_file}"))
      
      # Decompress if gzipped
      if (grepl("\\.gz$", out_file)) {
        message("Decompressing...")
        # Use R.utils::gunzip or system gunzip
        if (requireNamespace("R.utils", quietly = TRUE)) {
          R.utils::gunzip(out_file, destname = final_file, remove = TRUE, overwrite = TRUE)
        } else {
          # Fallback to system gunzip
          system2("gunzip", c("-c", out_file), stdout = final_file)
          file_delete(out_file)
        }
      } else {
        file_move(out_file, final_file)
      }
      
      message(glue("Saved: {final_file}"))
      return(final_file)
    }
  }, error = function(e) {
    warning(glue("Failed to download from USNIC: {e$message}"))
    # Clean up partial downloads
    if (file_exists(out_file)) file_delete(out_file)
    return(NULL)
  })
  
  NULL
}

# ============================================================================
# NSIDC ARCHIVE (for historical data)
# ============================================================================

#' Get IMS data URL from NSIDC archive for a specific date
#' Note: NSIDC archive has a lag of several months for recent data
#' 
#' @param date Date object or string in "YYYY-MM-DD" format
#' @param resolution Character: "1km" or "4km"
#' @return URL string
get_ims_archive_url <- function(date, resolution = "4km") {
  date <- as.Date(date)
  year <- format(date, "%Y")
  # File naming: ims{YYYY}{DDD}_{resolution}_v1.3.tif
  # DDD = day of year (001-366)
  doy <- format(date, "%j")
  
  base_url <- "https://noaadata.apps.nsidc.org/NOAA/G02156/GIS"
  filename <- glue("ims{year}{doy}_{resolution}_v1.3.tif")
  
  file.path(base_url, resolution, year, filename)
}

#' Download IMS GeoTIFF from NSIDC archive (for historical dates)
#' @param date Date to download
#' @param output_dir Directory to save files
#' @param resolution "1km" or "4km" 
#' @param overwrite Logical: overwrite existing files?
#' @return Path to downloaded file (or NULL if failed)
download_ims_archive <- function(date, 
                                 output_dir = "data/raw",
                                 resolution = "4km",
                                 overwrite = FALSE) {
  
  date <- as.Date(date)
  url <- get_ims_archive_url(date, resolution)
  
  # Create output directory
  dir_create(output_dir)
  
  # Output filename
  out_file <- file.path(
    output_dir, 
    glue("ims_{format(date, '%Y%m%d')}_{resolution}.tif")
  )
  
  # Skip if exists and not overwriting
  if (file_exists(out_file) && !overwrite) {
    message(glue("File exists: {out_file}"))
    return(out_file)
  }
  
  message(glue("Downloading from NSIDC archive: {url}"))
  
  tryCatch({
    req <- request(url) |>
      req_timeout(120) |>
      req_retry(max_tries = 3, backoff = ~ 5)
    
    resp <- req_perform(req)
    
    if (resp_status(resp) == 200) {
      writeBin(resp_body_raw(resp), out_file)
      message(glue("Saved: {out_file}"))
      return(out_file)
    }
  }, error = function(e) {
    warning(glue("Failed to download {date} from archive: {e$message}"))
    return(NULL)
  })
  
  NULL
}

# ============================================================================
# UNIFIED DOWNLOAD FUNCTIONS
# ============================================================================

#' Download IMS data - tries USNIC first for recent dates, falls back to NSIDC
#' @param date Date to download (NULL for current/latest)
#' @param output_dir Directory to save files
#' @param resolution "1km" or "4km" 
#' @param overwrite Logical: overwrite existing files?
#' @return Path to downloaded file (or NULL if failed)
download_ims <- function(date = NULL, 
                         output_dir = "data/raw",
                         resolution = "4km",
                         overwrite = FALSE) {
  
  if (is.null(date)) {
    # Get current data from USNIC
    return(download_ims_current(output_dir, resolution, overwrite))
  }
  
  date <- as.Date(date)
  
  # For recent dates (within last 30 days), try USNIC current first
  # For older dates, go directly to NSIDC archive
  days_ago <- as.numeric(Sys.Date() - date)
  
  if (days_ago <= 7) {
    # Try USNIC current data first
    result <- download_ims_current(output_dir, resolution, overwrite)
    if (!is.null(result)) return(result)
  }
  
  # Fall back to NSIDC archive
  download_ims_archive(date, output_dir, resolution, overwrite)
}

#' Download latest available IMS data
#' @param output_dir Directory to save files
#' @param resolution "1km" or "4km"
#' @return Path to downloaded file
download_latest_ims <- function(output_dir = "data/raw",
                                resolution = "4km") {
  
  message("Attempting to download current IMS data from USNIC...")
  result <- download_ims_current(output_dir, resolution, overwrite = FALSE)
  
  if (!is.null(result)) {
    return(result)
  }
  
  stop("Could not download current IMS data. Check network connection or try again later.")
}

#' Download date range of IMS data (from NSIDC archive)
#' Note: Only works for historical dates available in the archive
#' @param start_date Start date
#' @param end_date End date
#' @return Vector of downloaded file paths
download_ims_range <- function(start_date, 
                               end_date,
                               output_dir = "data/raw",
                               resolution = "4km") {
  
  dates <- seq(as.Date(start_date), as.Date(end_date), by = "day")
  
  message(glue("Downloading {length(dates)} days from NSIDC archive..."))
  message("Note: Recent data may not be available in the archive yet.")
  
  paths <- vapply(dates, function(d) {
    result <- download_ims_archive(d, output_dir, resolution)
    if (is.null(result)) NA_character_ else result
  }, character(1))
  
  successful <- paths[!is.na(paths)]
  message(glue("Successfully downloaded {length(successful)} of {length(dates)} files"))
  
  successful
}

# Example usage when run directly
if (sys.nframe() == 0) {
  # Download latest from USNIC operational server
  message("Downloading current IMS data...")
  latest <- download_latest_ims(output_dir = "data/raw", resolution = "4km")
  message("Downloaded: ", latest)
}
