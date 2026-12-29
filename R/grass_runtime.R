# Small runtime boundary keeps optional rgrass calls testable without a session.
.grass_init <- function(...) rgrass::initGRASS(...)
.grass_exec <- function(...) rgrass::execGRASS(...)
.grass_meta <- function(...) rgrass::gmeta(...)

# Read raster paths before CRS inference. Keep an explicit EPSG authoritative.
.grass_prepare_input <- function(x, epsg = NULL) {
  raster <- !is.null(x) && (is.character(x) || inherits(x, c(
    "SpatRaster", "RasterLayer", "RasterStack", "RasterBrick", "Satellite",
    "SpatialGridDataFrame", "SpatialPixelsDataFrame", "stars")))
  if (raster) x <- terra::rast(x)
  crs <- if (is.null(x)) sf::st_crs(NA) else if (raster) {
    if (nzchar(terra::crs(x))) sf::st_crs(terra::crs(x)) else sf::st_crs(NA)
  } else sf::st_crs(x)
  if (is.null(epsg) || (length(epsg) == 1L && is.na(epsg))) {
    epsg <- crs$epsg
    if (is.null(epsg) || is.na(epsg)) {
      if (!is.na(crs)) stop("The input CRS has no EPSG identifier; supply `epsg` explicitly.", call. = FALSE)
      epsg <- 4326
    }
  }
  number <- suppressWarnings(as.numeric(epsg))
  if (length(number) != 1L || is.na(number) || !is.finite(number) || number <= 0 || number != floor(number)) {
    stop("`epsg` must be a positive integer EPSG identifier.", call. = FALSE)
  }
  target <- sf::st_crs(number)
  if (is.na(target)) stop("Unknown EPSG identifier: ", epsg, call. = FALSE)
  if (raster && is.na(crs)) terra::crs(x) <- target$wkt
  list(x = x, epsg = number)
}
