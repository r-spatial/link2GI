#' Locate and describe an Orfeo Toolbox (OTB) installation
#'
#' Dispatcher that selects the platform-specific OTB locator.
#' This function is non-invasive: it does NOT modify PATH or ENV.
#'
#' @export
linkOTB <- function(bin_OTB = NULL, root_OTB = NULL, type_OTB = NULL,
                    searchLocation = NULL, ver_select = FALSE, quiet = TRUE,
                    returnPaths = TRUE) {
  .otb_link_installation(bin_OTB, root_OTB, type_OTB, searchLocation,
                         ver_select, quiet, returnPaths)
}
