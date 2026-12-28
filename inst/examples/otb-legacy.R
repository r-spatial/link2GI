# Set LINK2GI_OTB_BIN to the bin directory of your OTB installation.
otb_bin <- Sys.getenv("LINK2GI_OTB_BIN")
if (nzchar(otb_bin) && .Platform$OS.type != "windows") {
  otb <- link2GI::linkOTB(bin_OTB = otb_bin)
  stopifnot(isTRUE(otb$exist))
  cmd <- link2GI::parseOTBFunction("EdgeExtraction", otb)

  # $help remains available for inspection and is not passed to the CLI.
  print(names(cmd$help))
  cmd[["in"]] <- system.file("ex/elev.tif", package = "terra")
  cmd$filter <- "touzi"
  cmd$channel <- 1
  cmd <- link2GI::otb_set_out(
    cmd, otb, path = tempfile("legacy edge ", fileext = ".tif")
  )
  edge_result <- link2GI::runOTB(cmd, otb)
  print(terra::nlyr(edge_result))

  # The isolated runner returns paths, rather than a raster object.
  edge_paths <- link2GI::runOTB_isolated(cmd, otb)
  print(file.exists(edge_paths))
}
