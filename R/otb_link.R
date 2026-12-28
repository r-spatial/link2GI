# R/otb_link.R
# Public and compatibility OTB locators share the discovery contract.

#' Locate and describe Orfeo ToolBox (OTB) API bindings
#'
#' Locate an installation using the shared platform-aware discovery contract.
#' No PATH mutation, no environment setup here.
#'
#' @param bin_OTB Optional. Path to the OTB `bin/` directory.
#' @param root_OTB Optional OTB root. If bin_OTB is omitted, its bin subdirectory is used.
#' @param type_OTB Optional installation type filter (if available from discovery).
#' @param searchLocation Search roots for autodetection. `NULL` uses the same bounded roots as [findOTB()].
#' @param ver_select `FALSE` selects the newest numeric version (ties use lexical path order); `TRUE` prompts in interactive sessions; a positive integer selects a table row.
#' @param quiet Logical. If FALSE, print selection tables and messages.
#' @param returnPaths Logical. If TRUE, return the gili descriptor.
#' @return A descriptor with launcher, environment script, path aliases, selected_version and the installations table. A nonmatching type filter returns exist=FALSE.
#' @md
#' @examples
#' otb_bin <- Sys.getenv("LINK2GI_OTB_BIN")
#' if (nzchar(otb_bin)) {
#'   otb <- linkOTB(bin_OTB = otb_bin)
#'   stopifnot(isTRUE(otb$exist))
#' }
#' @export
linkOTB <- function(bin_OTB = NULL, root_OTB = NULL, type_OTB = NULL,
                    searchLocation = NULL, ver_select = FALSE, quiet = TRUE,
                    returnPaths = TRUE) {
  .otb_link_installation(bin_OTB, root_OTB, type_OTB, searchLocation,
                         ver_select, quiet, returnPaths)
}

#' Locate and describe Orfeo ToolBox (OTB) bindings (Linux/macOS)
#'
#' Compatibility entry point for Unix installations. Returns a gili list with a valid
#' `launcher` (otbApplicationLauncherCommandLine) if present.
#'
#' @param bin_OTB Optional. Path to OTB bin directory.
#' @param root_OTB Optional. Path to OTB root directory.
#' @param type_OTB Optional installation type filter.
#' @param searchLocation Search roots; NULL uses the same defaults as findOTB().
#' @param ver_select Selection logic (FALSE = newest, TRUE = interactive, numeric = row).
#' @param quiet Logical.
#' @param returnPaths Logical.
#' @return gili list.
#' @keywords internal
linkOTB_linux <- function(bin_OTB = NULL, root_OTB = NULL, type_OTB = NULL,
                          searchLocation = NULL, ver_select = FALSE, quiet = TRUE,
                          returnPaths = TRUE) {
  if (identical(.otb_platform(), "Windows")) stop("linkOTB_linux() called on Windows.")
  .otb_link_installation(bin_OTB, root_OTB, type_OTB, searchLocation,
                         ver_select, quiet, returnPaths)
}

# Windows uses the same descriptor and selection contract as Unix.
.linkOTB_windows <- function(bin_OTB = NULL, root_OTB = NULL, type_OTB = NULL,
                             searchLocation = NULL, ver_select = FALSE, quiet = TRUE,
                             returnPaths = TRUE) {
  .otb_link_installation(bin_OTB, root_OTB, type_OTB, searchLocation,
                         ver_select, quiet, returnPaths, platform = "Windows")
}
