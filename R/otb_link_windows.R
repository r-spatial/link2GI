# Windows uses the same descriptor and selection contract as Unix.
.linkOTB_windows <- function(bin_OTB = NULL, root_OTB = NULL, type_OTB = NULL,
                             searchLocation = NULL, ver_select = FALSE, quiet = TRUE,
                             returnPaths = TRUE) {
  .otb_link_installation(bin_OTB, root_OTB, type_OTB, searchLocation,
                         ver_select, quiet, returnPaths, platform = "Windows")
}
