test_that("documented preview and argument examples run without external software", {
  withr::local_envvar(c(LINK2GI_OTB_BIN = "", LINK2GI_GDAL_BIN = ""))
  preview <- documentation_example("otb-preview")
  expect_type(preview$edge_command, "character")
  expect_match(readable_otb_preview(preview$edge_command), "edge image.tif", fixed = TRUE)
  args <- documentation_example("gdal-args")
  expect_identical(args$gdal_args, c("-of", "GTiff", "-ot", "Float32", "input image.tif", "output image.tif"))
})

test_that("every changed CLI help topic has runnable, unconfigured examples", {
  withr::local_envvar(c(LINK2GI_OTB_BIN = "", LINK2GI_GDAL_BIN = ""))
  for (topic in documentation_topics) {
    expect_true(execute_documentation_rd(topic), info = topic)
  }
})

test_that("the actual OTB documentation examples produce the documented results", {
  bin <- Sys.getenv("LINK2GI_TEST_OTB_BIN", unset = Sys.getenv("LINK2GI_OTB_BIN"))
  skip_if(!nzchar(bin), "Set LINK2GI_TEST_OTB_BIN to execute the OTB documentation examples")
  withr::local_envvar(c(LINK2GI_OTB_BIN = bin))
  withr::local_seed(1)

  introspection <- documentation_example("otb-introspection")
  expect_true("DimensionalityReduction" %in% introspection$applications)
  expect_true("in" %in% introspection$required)
  expect_true("out" %in% introspection$required_with_output)
  expect_s3_class(introspection$overview$spec, "data.frame")

  pca <- documentation_example("otb-pca")
  withr::defer(cleanup_documentation_example(pca))
  expect_equal(terra::nlyr(pca$input), 4L)
  expect_s4_class(pca$pca_result, "SpatRaster")
  expect_equal(terra::nlyr(pca$pca_result), 3L)
  expect_true(terra::hasValues(pca$pca_result))
  expect_identical(pca$pca_paths, pca$cmd$out[1])
  expect_true(all(file.exists(pca$pca_paths)))

  legacy <- documentation_example("otb-legacy")
  withr::defer(cleanup_documentation_example(legacy))
  expect_type(legacy$cmd$help, "list")
  expect_s4_class(legacy$edge_result, "SpatRaster")
  expect_equal(terra::nlyr(legacy$edge_result), 1L)
  expect_true(all(file.exists(legacy$edge_paths)))
})

test_that("the actual GDAL documentation workflow preserves raster data and logs calls", {
  bin <- Sys.getenv("LINK2GI_TEST_GDAL_BIN", unset = Sys.getenv("LINK2GI_GDAL_BIN"))
  skip_if(!nzchar(bin), "Set LINK2GI_TEST_GDAL_BIN to execute the GDAL documentation example")
  withr::local_envvar(c(LINK2GI_GDAL_BIN = bin))
  env <- documentation_example("gdal-workflow")
  withr::defer(cleanup_documentation_example(env))
  expect_identical(env$translated$status, 0L)
  expect_s4_class(env$gdal_result, "SpatRaster")
  original <- terra::rast(env$infile)
  expect_true(terra::compareGeom(original, env$gdal_result))
  expect_equal(terra::values(original), terra::values(env$gdal_result), ignore_attr = TRUE)
  expect_identical(env$linked_ctx$binDir, env$ctx$binDir)
  expect_true(nzchar(env$help_text))
  expect_match(env$fingerprint$gdalinfo_version, "GDAL", fixed = TRUE)
  records <- lapply(readLines(env$ctx$log_file), jsonlite::fromJSON)
  translated <- Filter(function(record) identical(record$exit_code, 0L) &&
                         "gdal_translate" == basename(record$exe_resolved), records)
  expect_length(translated, 1L)
  expect_identical(utils::tail(translated[[1]]$args, 1L), env$outfile)
})

test_that("generated help examples execute with configured external binaries", {
  otb <- Sys.getenv("LINK2GI_TEST_OTB_BIN", unset = Sys.getenv("LINK2GI_OTB_BIN"))
  gdal <- Sys.getenv("LINK2GI_TEST_GDAL_BIN", unset = Sys.getenv("LINK2GI_GDAL_BIN"))
  skip_if(!nzchar(otb) && !nzchar(gdal), "Set the CLI test bin directories to exercise generated help")
  withr::local_envvar(c(LINK2GI_OTB_BIN = otb, LINK2GI_GDAL_BIN = gdal))
  withr::local_seed(1)
  for (topic in documentation_topics) {
    expect_true(execute_documentation_rd(topic), info = topic)
  }
})

test_that("the documented project lifecycle starts the generated scaffold", {
  skip_if_not_installed("rprojroot")
  env <- documentation_example("project-workflow")
  withr::defer(cleanup_documentation_example(env))
  expect_false(dir.exists(env$preview_root))
  expect_true(all(c("run", "figures") %in% names(env$folder_preview)))
  expect_true(file.exists(file.path(env$project_example$root, "src", "main-control.R")))
  expect_true(dir.exists(env$project_example$dirs$run))
  expect_null(env$project_example$config$searchLocations$otb_searchLocation)
})

test_that("the GRASS vector example constructs local data without a GRASS session", {
  withr::local_envvar(LINK2GI_RUN_GRASS_EXAMPLES = "false")
  example <- documentation_example("grass-vector")
  expect_s3_class(example$vector_points, "sf")
  expect_identical(example$vector_map, "Zensus_Bevoelkerung_100m")
  expect_null(example$vector_result)
})
