# R/otb_link.R
# Public API: linkOTB()  (OS dispatcher, no side effects)

#' Locate and describe Orfeo ToolBox (OTB) API bindings
#'
#' Public wrapper that dispatches to OS-specific implementations.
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
