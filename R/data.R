# data.R: download one day of snow, rain and sun, and bring everything onto one 4 km equal-area grid.
#
# Snow  U.S. National Ice Center, IMS daily snow and ice analysis, 4 km. https://doi.org/10.7265/N52R3PMC
# Rain  ECMWF open data, total precipitation minus snowfall. CC BY 4.0
# Sun   ECMWF open data, solar energy reaching the ground. CC BY 4.0
# Land  Natural Earth 1:50m (public domain)

CRS_EU <- "EPSG:3035"                                  # equal area: every cell counts the same, north or south
WINDOW <- terra::ext(2.0e6, 7.2e6, 1.35e6, 5.502e6)
GRID   <- terra::rast(WINDOW, resolution = 4000, crs = CRS_EU)
RAW    <- "data/raw"

fetch <- function(url, file) {
  httr2::request(url) |> httr2::req_timeout(180) |> httr2::req_retry(max_tries = 4, backoff = \(i) 10 * i) |>
    httr2::req_perform(path = file)
}
gunzip <- function(gz, out) {
  con <- gzfile(gz, "rb"); on.exit(close(con)); o <- file(out, "wb"); on.exit(close(o), add = TRUE)
  while (length(b <- readBin(con, "raw", 1e7))) writeBin(b, o)
}

# ---- snow ----------------------------------------------------------------------------------------------
# The newest file. Its date is read from the file name the server sends, never from today's date.
ims_latest <- function() {
  gz <- tempfile(fileext = ".gz")
  r <- fetch("https://usicecenter.gov/File/DownloadCurrent?pId=65", gz)
  id <- regmatches(d <- httr2::resp_header(r, "content-disposition"), regexpr("_[0-9]{8}_", d))
  if (!length(id)) stop("The snow file does not say which day it shows")
  date <- as.Date(gsub("_", "", id), "%Y%m%d")
  gunzip(gz, ims_file(date)); date
}
ims_file <- function(date) file.path(RAW, sprintf("ims_%s.tif", date))
ims_archive <- function(date) {                        # older days, from the NSIDC archive
  if (file.exists(ims_file(date))) return(invisible())
  gz <- tempfile(fileext = ".gz")
  fetch(sprintf("https://noaadata.apps.nsidc.org/NOAA/G02156/GIS/4km/%s/ims%s_4km_GIS_v1.3.tif.gz",
                format(date, "%Y"), format(date, "%Y%j")), gz)
  gunzip(gz, ims_file(date))
}
# 1 = snow, 0 = bare land, NA = water, ice or no data
read_snow <- function(date) {
  r <- terra::rast(ims_file(date))
  names(r) <- "v"
  r <- terra::project(r, GRID, method = "near")
  terra::subst(r, c(2, 4), c(0, 1), others = NA)
}

# ---- rain and sun --------------------------------------------------------------------------------------
ecmwf_file <- function(date, par) file.path(RAW, sprintf("ecmwf_%s_%s.asc", date, par))
get_ecmwf <- function(date) {
  if (all(file.exists(ecmwf_file(date, c("tp", "sf", "ssrd"))))) return(invisible())
  if (system2(Sys.getenv("PYTHON", "python3"), c("fetch_ecmwf.py", as.character(date), RAW)) != 0)
    stop("ECMWF download failed for ", date)
}
read_ecmwf <- function(date, par) {
  r <- terra::rast(ecmwf_file(date, par)); terra::crs(r) <- "EPSG:4326"
  terra::project(r, GRID, method = "bilinear")
}
read_rain <- function(date) max(read_ecmwf(date, "tp") - read_ecmwf(date, "sf"), 0)   # mm
read_sun  <- function(date) read_ecmwf(date, "ssrd")                                  # kWh per m2

# ---- countries -----------------------------------------------------------------------------------------
# Counted: Europe without Russia (mostly outside the map) and without states under 2,000 km2; Cyprus included.
get_countries <- function(file = "data/countries.gpkg") {
  if (!file.exists(file)) {
    suppressMessages(sf::sf_use_s2(FALSE))
    w <- rnaturalearth::ne_countries(scale = 50, returnclass = "sf")[, c("name", "adm0_a3", "continent")]
    w <- suppressWarnings(sf::st_crop(sf::st_make_valid(w), c(xmin = -60, ymin = 20, xmax = 110, ymax = 84)))
    # Internationally recognised borders: Natural Earth draws Crimea with Russia and splits Cyprus
    crimea <- sf::st_as_sfc(sf::st_bbox(c(xmin = 32.4, ymin = 44.2, xmax = 36.65, ymax = 46.25), crs = 4326))
    ru <- w$name == "Russia"; ua <- w$name == "Ukraine"; g <- sf::st_geometry(w)
    suppressMessages({
      g[ua] <- sf::st_union(g[ua], sf::st_intersection(g[ru], crimea))
      g[ru] <- sf::st_difference(g[ru], crimea)
    })
    sf::st_geometry(w) <- g
    w[w$name == "N. Cyprus", c("name", "adm0_a3")] <- list("Cyprus", "CYP")
    w <- sf::st_make_valid(sf::st_transform(w, 3035))
    b <- sf::st_as_sfc(sf::st_bbox(WINDOW, crs = sf::st_crs(3035)))
    w <- suppressWarnings(sf::st_collection_extract(sf::st_intersection(w, b), "POLYGON"))
    w <- dplyr::summarise(dplyr::group_by(w, name, adm0_a3, continent), .groups = "drop")
    w$counted <- (w$continent == "Europe" | w$name == "Cyprus") & w$name != "Russia" &
      as.numeric(sf::st_area(w)) > 2e9
    w$name <- dplyr::recode(w$name, "Bosnia and Herz." = "Bosnia & Herz.", "United Kingdom" = "UK",
                            "North Macedonia" = "N. Macedonia")
    sf::write_sf(w, file)
  }
  sf::read_sf(file)
}

# One row per country plus "Europe": % of land with snow, % with at least 1 mm of rain, mean rain, mean sun
summarise_day <- function(date, countries, snow, rain, sun) {
  layers <- c(snow * 100, (rain >= 1) * 100, rain, sun)
  names(layers) <- c("snow_pct", "rain_pct", "rain_mm", "sun_kwh")
  use <- countries[countries$counted, ]
  all <- sf::st_sf(name = "Europe", geometry = sf::st_union(sf::st_geometry(use)))
  areas <- rbind(all, sf::st_sf(name = use$name, geometry = sf::st_geometry(use)))
  x <- exactextractr::exact_extract(layers, areas, "mean", progress = FALSE)
  names(x) <- names(layers)
  if (anyNA(x)) stop("Missing values on ", date, ": ", paste(areas$name[!complete.cases(x)], collapse = ", "))
  cbind(date = as.character(date), country = areas$name, round(x, 2))
}
