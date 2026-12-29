#'@title Checks if x is of type raster,terra,sf or sp
#'@name getSpatialClass
#'@description  Checks if x is a raster or sp object
#'@param obj R raster* or sp object
#'@author Chris Reudenbach
#'@keywords internal
#'@examples
#' \dontrun{
#' x <- terra::rast(nrows = 2, ncols = 2)
#' getSpatialClass(x)
#' }
getSpatialClass <- function(obj) {
  if (class(obj)[1] %in% c("RasterLayer", "RasterStack", "RasterBrick", "Satellite", "SpatialGridDataFrame", "stars", "SpatialPixelsDataFrame",
                           "SpatRaster")) {
    "rst"
  } else if (class(obj)[1] %in% c("SpatialPointsDataFrame", "SpatialPoints", "SpatialPolygonsDataFrame", "SpatialPolygons",
                                  "SpatialLinesDataFrame", "SpatialLines", "sf")) {
    "vec"
  } else {
    "paramList"
  }
}
#'@title Adds a defined variable and value to the global search path
#'@name add2Path
#'@description  Adds a variable to the global search path of the current environment
#'@param newPath the path that is added
#'@author Chris Reudenbach
#'@keywords internal
#'@examples
#' \dontrun{
#' # add path
#' add2Path('pathtosomewhere')
#' }
#'@export 
#'
add2Path <- function(newPath) {
  if (!is.character(newPath) || length(newPath) != 1L || is.na(newPath) || !nzchar(newPath)) {
    stop("newPath must be a non-empty path.", call. = FALSE)
  }
  delimiter <- .Platform$path.sep
  paths <- strsplit(Sys.getenv("PATH"), delimiter, fixed = TRUE)[[1]]
  key <- function(path) if (identical(.Platform$OS.type, "windows")) tolower(gsub("\\\\", "/", path)) else path
  paths <- paths[key(paths) != key(newPath)]
  Sys.setenv(PATH = paste(c(newPath, paths), collapse = delimiter))
  invisible(NULL)
}

readinteger <- function() {
  n <- readline()
  n <- as.integer(n)
  if (is.na(n)) {
    n <- readinteger()
  }
  return(n)
}

#' Import a vector object into GRASS
#'
#' Converts the input to sf, links the GRASS location, and imports the vector.
#' File names are separate from GRASS map names. Case is preserved; characters
#' outside letters, digits and underscores become underscores, and names starting
#' with another character receive a v_ prefix. The same mapping is used by gvec2sf().
#' @param x An sf, sfc or convertible sp vector object.
#' @param epsg Optional EPSG identifier; inferred from x when omitted.
#' @param obj_name GRASS vector map name, normalized as described above.
#' @param gisdbase GRASS database directory; NULL uses the temporary directory.
#' @param location GRASS location name.
#' @param gisdbase_exist Link an existing location when TRUE; otherwise initialize one.
#' @return Invisibly, the imported GRASS map name. Import failures are propagated.
#' @md
#' @importFrom sf st_as_sf
#' @importFrom sf st_write
#' @importFrom sf st_read
#' @example inst/examples/grass-vector.R
#' @export
sf2gvec <- function(x, epsg = NULL, obj_name, gisdbase, location, gisdbase_exist = FALSE) {
  map <- .grass_vector_name(obj_name)
  x_sf <- sf::st_as_sf(x)
  input <- .grass_prepare_input(x_sf, epsg)
  linked <- if (isTRUE(gisdbase_exist)) {
    linkGRASS(gisdbase = gisdbase, location = location, gisdbase_exist = TRUE)
  } else {
    linkGRASS(x = input$x, epsg = input$epsg, gisdbase = gisdbase, location = location)
  }
  if (is.list(linked) && identical(linked$exist, FALSE)) stop("No valid GRASS installation found.", call. = FALSE)
  path <- .grass_vector_workspace(gisdbase)
  sqlite <- file.path(path, paste0(map, ".sqlite"))
  sf::st_write(x_sf, sqlite, append = FALSE, quiet = TRUE)
  .grass_exec("v.import", flags = c("overwrite", "o"), input = sqlite,
              epsg = input$epsg, output = map, ignore.stderr = FALSE, intern = TRUE)
  invisible(map)
}

#' Export a GRASS vector map as an sf object
#'
#' Uses the same map-name normalization as sf2gvec(). Export failures are
#' propagated with their diagnostics.
#' @param x Spatial reference object used when a new location must be created.
#' @param obj_name GRASS map name, using the same value as for sf2gvec().
#' @param gisdbase GRASS database directory; NULL uses the temporary directory.
#' @param location GRASS location name.
#' @param gisdbase_exist Link an existing location when TRUE.
#' @return An sf object containing the exported vector data.
#' @md
#' @example inst/examples/grass-vector.R
#' @export
gvec2sf <- function(x, obj_name, gisdbase, location, gisdbase_exist = TRUE) {
  map <- .grass_vector_name(obj_name)
  linked <- if (isTRUE(gisdbase_exist)) {
    linkGRASS(gisdbase = gisdbase, location = location, gisdbase_exist = TRUE)
  } else linkGRASS(x = x, gisdbase = gisdbase, location = location)
  if (is.list(linked) && identical(linked$exist, FALSE)) stop("No valid GRASS installation found.", call. = FALSE)
  path <- .grass_vector_workspace(gisdbase)
  sqlite <- file.path(path, paste0(map, "_new.sqlite"))
  .grass_exec("v.out.ogr", flags = c("overwrite", "quiet"), input = map,
              output = sqlite, format = "SQLite", ignore.stderr = FALSE, intern = TRUE)
  sf::st_read(sqlite, quiet = TRUE)
}

.grass_vector_name <- function(name) {
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name)) {
    stop("obj_name must be a non-empty GRASS map name.", call. = FALSE)
  }
  name <- gsub("[^A-Za-z0-9_]", "_", name)
  if (!grepl("^[A-Za-z]", name)) name <- paste0("v_", name)
  name
}

.grass_vector_workspace <- function(gisdbase) {
  if (is.null(gisdbase)) gisdbase <- tempdir()
  normalizePath(path.expand(gisdbase), winslash = "/", mustWork = TRUE)
}

.bf_wpath <- function(path) {
  if (identical(path, "default")) path <- "C:/"
  
  # normalize separators
  path <- gsub("\\\\", "/", path)
  
  # only Windows has shortPathName()
  if (identical(Sys.info()[["sysname"]], "Windows")) {
    path <- gsub("/", "\\\\", path)
    path <- utils::shortPathName(path)
  }
  
  path
}

.reverse_bf_wpath <- function(path) {
  path <- gsub("\\\\", "/", path)
  
  if (identical(Sys.info()[["sysname"]], "Windows")) {
    # keep forward slashes in return, but resolve 8.3 if given
    path <- utils::shortPathName(gsub("/", "\\\\", path))
    path <- gsub("\\\\", "/", path)
  }
  
  path
}

.readkey <- function() {
  cat("[press [ESC] to continue]")
  invisible(readline())
}


# ---- Minimal wrapper layer for testability (mock-friendly) ----

.link2gi_sys2 <- function(command, args = character(), stdout = TRUE, stderr = FALSE, ...) {
  base::system2(command = command, args = args, stdout = stdout, stderr = stderr, ...)
}

.link2gi_readLines <- function(con, warn = FALSE, ...) {
  base::readLines(con = con, warn = warn, ...)
}

.link2gi_which <- function(x) {
  # Sys.which returns named character vector
  Sys.which(x)
}

.link2gi_dir_exists <- function(path) {
  base::dir.exists(path)
}

.link2gi_file_exists <- function(path) {
  base::file.exists(path)
}

.link2gi_glob <- function(path) {
  Sys.glob(path)
}

