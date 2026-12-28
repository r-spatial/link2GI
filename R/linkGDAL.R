#' Locate and set up GDAL command-line bindings
#'
#' An explicit bin_GDAL directory or gdalinfo executable takes precedence over
#' discovery. Candidates must contain an executable gdalinfo. Every successful
#' selection prepends its bin directory to PATH and resolves local GDAL data.
#' @param bin_GDAL Optional bin directory or full gdalinfo executable path.
#' @param searchLocation Search roots passed to findGDAL() when bin_GDAL is NULL.
#' @param ver_select FALSE selects the newest numeric version, with path order
#'   breaking ties; TRUE prompts interactively when several installations exist;
#'   a positive integer selects a row. Unknown versions use lexical path order.
#' @param quiet Suppress selection messages.
#' @param returnPaths Return the descriptor when TRUE; FALSE applies environment setup invisibly.
#' @return A list with path, bin, py, installed, version and exist. Invalid explicit
#'   paths return exist=FALSE without falling back to another installation.
#' @md
#' @example inst/examples/gdal-workflow.R
#' @export
linkGDAL <- function(bin_GDAL = NULL, searchLocation = NULL, ver_select = FALSE, quiet = TRUE, returnPaths = TRUE) {
  windows <- identical(Sys.info()[["sysname"]], "Windows")
  if (!is.null(bin_GDAL)) {
    if (!is.character(bin_GDAL) || length(bin_GDAL) != 1L || is.na(bin_GDAL) || !nzchar(bin_GDAL)) {
      stop("`bin_GDAL` must be a non-empty path.", call. = FALSE)
    }
    bin_GDAL <- path.expand(bin_GDAL)
    exe <- if (dir.exists(bin_GDAL)) file.path(bin_GDAL, if (windows) "gdalinfo.exe" else "gdalinfo") else bin_GDAL
    found <- .gdal_discovery_result(exe)
  } else {
    if (is.null(searchLocation)) searchLocation <- "default"
    found <- findGDAL(searchLocation = searchLocation, quiet = quiet)
  }
  if (!is.list(found) || is.null(found$gdalInstallations) || !nrow(found$gdalInstallations)) {
    if (returnPaths) return(list(exist = FALSE))
    return(invisible(NULL))
  }
  table <- found$gdalInstallations
  exe <- file.path(table$binDir, if (windows) "gdalinfo.exe" else "gdalinfo")
  versions <- vapply(exe, .cli_version, character(1), label = "GDAL")
  index <- .cli_select_row(table$binDir, versions, ver_select, quiet, "GDAL")
  path <- setenvGDAL(table$binDir[index])
  descriptor <- list(path = path, bin = found$bin[index], py = found$py[index],
                     installed = table, version = versions[index], exist = TRUE)
  if (returnPaths) return(descriptor)
  invisible(NULL)
}
