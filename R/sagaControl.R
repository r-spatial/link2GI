#' Search for valid SAGA GIS installation(s) on Unix (Linux/macOS)
#'
#' Strategy:
#' 1) Search for `saga_cmd` under given mountpoint(s) using portable `find` primaries
#'    (no GNU-only `-executable`, no `! -readable`).
#' 2) For each hit, derive `binDir` and `moduleDir` by checking sibling folders
#'    (`tools` preferred, then `modules`).
#' 3) Parse version best-effort via `saga_cmd --version`.
#'
#' @param MP Character. Search root(s). `"default"` expands to `c("~","/opt","/usr/local","/usr")`.
#' @param quiet Logical. Suppress messages.
#'
#' @return `FALSE` or a `data.frame` with columns `binDir`, `moduleDir`, `version`, `installation_type`.
#' @keywords internal
#' @export
searchSAGAX <- function(MP = "default", quiet = TRUE) {
  if (identical(Sys.info()[["sysname"]], "Windows")) return(FALSE)
  if (identical(MP, "default") || is.null(MP)) MP <- c("~", "/opt", "/usr/local", "/usr")
  hits <- .cli_find_executables(MP, "saga_cmd", quiet)
  .saga_discovery_result(hits)
}

.saga_discovery_result <- function(hits) {
  if (!length(hits)) return(FALSE)
  bins <- unique(dirname(hits))
  module <- vapply(bins, function(bin) {
    candidates <- file.path(bin, c("tools", "modules"))
    hit <- candidates[dir.exists(candidates)]
    if (length(hit)) hit[1] else NA_character_
  }, character(1))
  types <- vapply(bins, function(bin) {
    for (type in c("osgeo4w", "qgis", "conda", "otb")) if (grepl(type, tolower(bin), fixed = TRUE)) return(type)
    "system"
  }, character(1))
  data.frame(binDir = bins, moduleDir = unname(module),
             version = vapply(hits[match(bins, dirname(hits))], .cli_version, character(1), label = "SAGA"),
             installation_type = unname(types), stringsAsFactors = FALSE)
}

#' Search for valid SAGA GIS installations on Windows
#'
#' Uses `where /R <DL> saga_cmd.exe` and derives `binDir` and `moduleDir`.
#'
#' @param DL Character. Search root (e.g. `"C:/"`).
#' @param quiet Logical. Suppress messages.
#'
#' @return `FALSE` or a `data.frame` with columns `binDir`, `moduleDir`, `installation_type`.
#' @keywords internal
#' @export
searchSAGAW <- function(DL = "C:/", quiet = TRUE) {
  if (!identical(Sys.info()[["sysname"]], "Windows")) return(FALSE)
  .saga_discovery_result(.cli_find_executables(DL, "saga_cmd.exe", quiet))
}

#' Find SAGA GIS installation(s)
#'
#' @description
#' Detects SAGA GIS command line installations on Windows and Unix-like systems
#' (Linux/macOS). This is a thin, platform-aware dispatcher:
#' \itemize{
#'   \item Windows: calls [searchSAGAW()]
#'   \item Unix: calls [searchSAGAX()]
#' }
#'
#' @param searchLocation Character. Search root or hint.
#'   Use `"default"` to search standard locations (`"C:/"` on Windows; `"~"`,
#'   `"/usr"`, `"/usr/local"`, `"/opt"` on Unix).
#' @param quiet Logical. If `TRUE`, suppress messages.
#' @param sysname Character. Internal/testing hook overriding `Sys.info()[["sysname"]]`.
#'
#' @return
#' Platform-specific SAGA installation descriptor or `FALSE`.
#'
#' @keywords internal
#' @export
findSAGA <- function(searchLocation = "default",
                     quiet = TRUE,
                     sysname = Sys.info()[["sysname"]]) {
  
  if (identical(sysname, "Windows")) {
    
    if (identical(searchLocation, "default") || is.null(searchLocation)) {
      searchLocation <- "C:/"
    } else {
      searchLocation <- gsub("\\", "/", searchLocation, fixed = TRUE)
    }
    
    # Windows guard: needs drive letter
    if (!grepl("^[A-Za-z]:(/|$)", searchLocation)) {
      if (!quiet) message("Windows requires searchLocation with drive letter, e.g. 'C:/'")
      return(FALSE)
    }
    searchLocation <- normalizePath(searchLocation, winslash = "/", mustWork = FALSE)
    
    return(searchSAGAW(DL = searchLocation, quiet = quiet))
  }
  
  # Unix-like
  if (identical(searchLocation, "default") || is.null(searchLocation)) {
    searchLocation <- c("~", "/usr", "/usr/local", "/opt")
  }
  
  searchSAGAX(MP = searchLocation, quiet = quiet)
}


getSagaVer <- function(paths) {
  executable <- file.path(paths, if (identical(Sys.info()[["sysname"]], "Windows")) "saga_cmd.exe" else "saga_cmd")
  if (!length(.cli_valid_executables(executable))) return(NA_character_)
  .cli_version(executable, "SAGA")
}
