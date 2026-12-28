# Public OTB discovery wrappers; shared bounded traversal is in otb_discovery.R.

#' Locate Orfeo ToolBox installations
#'
#' Search without changing the environment. The default roots include
#' LINK2GI_OTB_BIN, OTB_INSTALL_DIR, a launcher found on PATH, user apps and
#' conventional system directories. linkOTB() uses the same defaults.
#' Traversal is portable to Linux, macOS and Windows and is bounded to eight
#' directory levels. Explicit bin or root paths avoid a broad search.
#' @param searchLocation Optional character vector of search roots.
#' @param quiet Suppress search messages.
#' @return Installation table with binDir, baseDir, otbCmd, envScript, launcher,
#' installation_type and version, or FALSE on Unix when no installation is found.
#' @md
#' @example inst/examples/otb-introspection.R
#' @export
findOTB <- function(searchLocation = NULL, quiet = TRUE) {
  if (identical(.otb_platform(), "Windows")) {
    return(searchOTBW(searchLocation = searchLocation, quiet = quiet))
  }
  searchOTBX(MP = searchLocation, quiet = quiet)
}

#' Search recursively for valid OTB installation(s) on Linux/macOS
#'
#' Searches for executable OTB launchers, including standalone bundles without a
#' generic otbcli wrapper. Does not use GNU-specific find options.
#'
#' @param MP Search roots; NULL or default uses the same roots as findOTB().
#'   Otherwise, one or more mountpoints/roots.
#' @param quiet Logical.
#' @param maxdepth Maximum directory depth, enforced before descending.
#' @return data.frame with OTB installations (or FALSE).
#' @export
#' @keywords internal
searchOTBX <- function(MP = "default", quiet = TRUE, maxdepth = 8L) {
  out <- .otb_search(MP, maxdepth = maxdepth, quiet = quiet)
  if (!nrow(out)) return(FALSE)
  out
}
