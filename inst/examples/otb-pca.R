# Set LINK2GI_OTB_BIN to the bin directory of your OTB installation.
otb_bin <- Sys.getenv("LINK2GI_OTB_BIN")
if (nzchar(otb_bin) && .Platform$OS.type != "windows") {
  otb <- link2GI::linkOTB(bin_OTB = otb_bin)
  stopifnot(isTRUE(otb$exist))

  # PCA needs multiple input bands to produce three components.
  # Synthetic data keeps this example small and independent of downloads.
  set.seed(42)
  input <- terra::rast(nrows = 12, ncols = 12, nlyrs = 4)
  terra::values(input) <- matrix(stats::runif(12 * 12 * 4), ncol = 4)
  workdir <- tempfile("link2gi pca ")
  dir.create(workdir)
  infile <- file.path(workdir, "input image.tif")
  terra::writeRaster(input, infile)

  cmd <- link2GI::otb_build_cmd(
    "DimensionalityReduction", otb, include_optional = "defaults"
  )
  cmd[["in"]] <- infile
  cmd$method <- "pca"
  cmd$nbcomp <- 3
  cmd <- link2GI::otb_set_out(cmd, otb, path = file.path(workdir, "pca image.tif"))

  # Store the full command, including the Unix environment, for inspection.
  pca_command <- link2GI::runOTB(cmd, otb, retCommand = TRUE)
  pca_result <- link2GI::runOTB(cmd, otb, retRaster = TRUE)
  print(terra::nlyr(pca_result))

  # Re-running with retRaster=FALSE returns the output path instead.
  pca_paths <- link2GI::runOTB(cmd, otb, retRaster = FALSE)
  print(basename(pca_paths))
}
