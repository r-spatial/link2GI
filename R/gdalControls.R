#'@title Usually for internally usage, initializes and set up access to the 'GDAL' command line interface
#'@name setenvGDAL
#'@description Initializes and sets up access to the 'GDAL' command line interface
#'
#'@param bin_GDAL Character. Path to GDAL bin directory OR full path to gdalinfo(.exe).
#'@return The normalized GDAL bin directory path (invisibly).
#'@keywords internal
#'
#'@examples
#' \dontrun{
#' setenvGDAL("C:/OSGeo4W64/bin")
#' }
setenvGDAL <- function(bin_GDAL = NULL) {
  if (!is.character(bin_GDAL) || length(bin_GDAL) != 1L || is.na(bin_GDAL) || !nzchar(bin_GDAL)) {
    stop("setenvGDAL(): 'bin_GDAL' must be a non-empty path.", call. = FALSE)
  }
  if (file.exists(bin_GDAL) && !dir.exists(bin_GDAL)) bin_GDAL <- dirname(bin_GDAL)
  bin_GDAL <- normalizePath(path.expand(bin_GDAL), winslash = "/", mustWork = TRUE)
  if (!dir.exists(bin_GDAL)) stop("GDAL bin directory does not exist: ", bin_GDAL, call. = FALSE)
  root <- dirname(bin_GDAL)
  candidates <- file.path(root, c("share/gdal", "apps/qgis/share/gdal", "apps/qgis-ltr/share/gdal"))
  config <- file.path(bin_GDAL, "gdal-config")
  if (file.exists(config)) {
    result <- .cli_run(config, "--datadir")
    if (result$status == 0L) candidates <- c(result$stdout, candidates)
  }
  hit <- candidates[dir.exists(candidates)]
  add2Path(bin_GDAL)
  if (length(hit)) Sys.setenv(GDAL_DATA = normalizePath(hit[1], winslash = "/", mustWork = TRUE))
  invisible(bin_GDAL)
}

.gdal_discovery_result <- function(executables) {
  accepted <- if (identical(Sys.info()[["sysname"]], "Windows")) {
    tolower(basename(executables)) == "gdalinfo.exe"
  } else basename(executables) == "gdalinfo"
  executables <- .cli_valid_executables(executables[accepted])
  bins <- unique(dirname(executables))
  types <- vapply(bins, function(path) {
    lower <- tolower(path)
    for (type in c("osgeo4w64", "osgeo4w", "qgis", "conda", "grass", "otb")) {
      if (grepl(type, lower, fixed = TRUE)) return(type)
    }
    "system"
  }, character(1))
  table <- data.frame(binDir = bins, baseDir = dirname(bins), installation_type = unname(types), stringsAsFactors = FALSE)
  tools <- lapply(bins, function(bin) {
    paths <- list.files(bin, pattern = "^gdal", full.names = TRUE)
    paths <- paths[!dir.exists(paths)]
    python <- grepl("[.]py$", paths, ignore.case = TRUE)
    list(bin = data.frame(gdal_bin = paths[!python], stringsAsFactors = FALSE),
         py = data.frame(gdal_py = paths[python], stringsAsFactors = FALSE))
  })
  list(gdalInstallations = table, bin = lapply(tools, `[[`, "bin"), py = lapply(tools, `[[`, "py"))
}

#' Search recursively for valid GDAL installation(s) on Windows
#'
#' Finds `gdalinfo.exe` via `where.exe /R`, derives `binDir` and `baseDir`,
#' classifies the installation type by path heuristics, and lists available
#' GDAL CLI tools (`gdal*`) + python tools (`*.py`) in each `binDir`.
#'
#' @param DL Character. Search root (e.g. `"C:/"`).
#' @param quiet Logical. Suppress messages.
#'
#' @return A list with:
#' \describe{
#'   \item{gdalInstallations}{data.frame with columns `binDir`, `baseDir`, `installation_type`.}
#'   \item{bin}{list of data.frames (column `gdal_bin`) with detected GDAL binaries per installation.}
#'   \item{py}{list of data.frames (column `gdal_py`) with detected GDAL python tools per installation.}
#' }
#'
#' @keywords internal
#' @export
searchGDALW <- function(DL = "C:/", quiet = TRUE) {
  if (!identical(Sys.info()[["sysname"]], "Windows")) return(.gdal_discovery_result(character()))
  .gdal_discovery_result(.cli_find_executables(DL, "gdalinfo.exe", quiet))
}

#' Search recursively for valid GDAL installation(s) on Linux/macOS
#'
#' Searches for an executable `gdalinfo` and returns a normalized installations
#' table plus best-effort lists of GDAL binaries (`gdal*`) and python tools (`*.py`)
#' found alongside the detected `gdalinfo`.
#'
#' This implementation is portable: it does NOT use GNU-only `find` primaries
#' such as `-readable` or `-executable`. Process arguments are quoted, diagnostics
#' are captured separately, and candidates are checked for existence and execution access.
#'
#' @param MP Character. Search root. `"default"` expands to `c("~","/opt","/usr/local","/usr")`.
#'   You may also pass a single directory (e.g. `"/usr"`).
#' @param quiet Logical. If `TRUE`, suppress messages.
#'
#' @return A list with:
#' \describe{
#'   \item{gdalInstallations}{data.frame with columns `binDir`, `baseDir`, `installation_type`.}
#'   \item{bin}{list of data.frames (column `gdal_bin`) with detected GDAL binaries per installation.}
#'   \item{py}{list of data.frames (column `gdal_py`) with detected GDAL python tools per installation.}
#' }
#'
#' @export
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' x <- searchGDALX()
#' x$gdalInstallations
#' }
searchGDALX <- function(MP = "default", quiet = TRUE) {
  if (identical(MP, "default") || is.null(MP)) MP <- c("~", "/opt", "/usr/local", "/usr")
  if (identical(Sys.info()[["sysname"]], "Windows")) return(.gdal_discovery_result(character()))
  .gdal_discovery_result(.cli_find_executables(MP, "gdalinfo", quiet))
}

#' Find GDAL installation(s)
#'
#' @description
#' Detects GDAL command line installations on Windows and Unix-like systems
#' (Linux/macOS). On Windows, the search is restricted to valid drive-letter
#' paths. On Unix systems, the function searches common system locations for
#' a `gdalinfo` executable.
#'
#' This function is a thin, platform-aware dispatcher that calls
#' [searchGDALW()] on Windows and [searchGDALX()] on Unix systems.
#'
#' @param searchLocation Character. Search root or hint.
#'   Use `"default"` (recommended) to search standard locations
#'   (`"C:/"` on Windows; `"~"`, `"/usr"`, `"/usr/local"`, `"/opt"` on Unix).
#' @param quiet Logical. If `TRUE`, suppress messages.
#'
#' @return
#' Platform-specific GDAL installation descriptor:
#' \itemize{
#'   \item On Windows: the result of [searchGDALW()] or `FALSE`
#'   \item On Unix: the result of [searchGDALX()]
#' }
#'
#' @keywords internal
#' @export

findGDAL <- function(searchLocation = "default", quiet = TRUE) {
  
  sys <- Sys.info()[["sysname"]]
  
  if (identical(sys, "Windows")) {
    
    if (identical(searchLocation, "default") || is.null(searchLocation)) {
      searchLocation <- "C:/"
    } else {
      searchLocation <- gsub("\\", "/", searchLocation, fixed = TRUE)
    }
    
    if (!grepl("^[A-Za-z]:(/|$)", searchLocation)) {
      if (!quiet) message("Windows requires searchLocation with drive letter, e.g. 'C:/'")
      return(FALSE)
    }
    searchLocation <- normalizePath(searchLocation, winslash = "/", mustWork = FALSE)
    
    return(searchGDALW(DL = searchLocation, quiet = quiet))
  }
  
  if (identical(searchLocation, "default") || is.null(searchLocation)) {
    searchLocation <- c("~", "/usr", "/usr/local", "/opt")
  }
  
  searchGDALX(MP = searchLocation, quiet = quiet)
}




getrowGDALVer <- function(paths) {
  exe <- file.path(paths$binDir, if (identical(Sys.info()[["sysname"]], "Windows")) "gdalinfo.exe" else "gdalinfo")
  valid <- which(file.exists(exe) & !dir.exists(exe) & (identical(.Platform$OS.type, "windows") | file.access(exe, 1L) == 0L))
  if (!length(valid)) stop("No valid GDAL installation found.", call. = FALSE)
  versions <- vapply(exe[valid], .cli_version, character(1), label = "GDAL")
  unname(valid[.cli_select_row(paths$binDir[valid], versions, label = "GDAL")])
}
