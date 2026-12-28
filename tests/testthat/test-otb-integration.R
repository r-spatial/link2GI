test_that("a linked OTB installation executes the parser-to-raster workflow", {
  skip_on_os("windows")
  bin <- Sys.getenv("LINK2GI_TEST_OTB_BIN")
  skip_if(!nzchar(bin), "Set LINK2GI_TEST_OTB_BIN to run real OTB integration tests")
  gili <- linkOTB(bin_OTB = bin)
  expect_true(gili$exist)
  td <- tempfile("link2gi otb integration ")
  dir.create(td)
  withr::defer(unlink(td, recursive = TRUE))
  input <- file.path(td, "input image.tif")
  r <- terra::rast(nrows = 8, ncols = 8, nlyrs = 4)
  set.seed(42)
  terra::values(r) <- matrix(stats::runif(8 * 8 * 4), ncol = 4)
  terra::writeRaster(r, input)
  for (mode in c("none", "defaults", "all_na")) {
    cmd <- otb_build_cmd("DimensionalityReduction", gili, include_optional = mode)
    cmd[["in"]] <- input
    cmd$nbcomp <- 3
    cmd <- otb_set_out(cmd, gili, path = file.path(td, paste0("pca ", mode, ".tif")))
    result <- runOTB(cmd, gili)
    expect_s4_class(result, "SpatRaster")
    expect_equal(terra::nlyr(result), 3L)
  }
  legacy <- parseOTBFunction("EdgeExtraction", gili)
  legacy[["in"]] <- input
  legacy$out <- file.path(td, "legacy edge.tif")
  expect_s4_class(runOTB(legacy, gili), "SpatRaster")
  expect_error(otb_args_spec("Link2GINonexistentApp", gili), "OTB help could not be parsed")
})
