#' Search for OTB installations on Windows
#'
#' Find native OTB launchers in a bounded directory traversal. Environment scripts
#' otbenv.ps1 and otbenv.bat are detected in the root or bin directory. The native
#' launcher is retained even when only application-specific wrappers are present.
#' @param searchLocation Optional character vector of roots. NULL uses configured,
#' user-program and conventional installation locations, as in findOTB().
#' @param DL Deprecated alias, used when searchLocation is NULL.
#' @param maxdepth Maximum directory depth, enforced before descending.
#' @param quiet Suppress search messages.
#' @return Installation table, including an empty table if nothing is found.
#' @md
#' @examples
#' otb_bin <- Sys.getenv("LINK2GI_OTB_BIN")
#' if (.Platform$OS.type == "windows" && nzchar(otb_bin)) {
#'   searchOTBW(searchLocation = otb_bin, quiet = TRUE)
#' }
#' @export
searchOTBW <- function(searchLocation = NULL, DL = NULL, maxdepth = 8L, quiet = FALSE) {
  if (!is.null(DL)) {
    if (is.null(searchLocation)) searchLocation <- DL
    else if (!identical(searchLocation, DL) && !quiet) message("Ignoring deprecated DL because searchLocation was provided.")
  }
  .otb_search(searchLocation, maxdepth = maxdepth, quiet = quiet, platform = "Windows")
}
