test_that("OTB mandatory status and defaults remain independent", {
  gili <- local_otb_fixture()
  spec <- otb_args_spec("DimensionalityReduction", gili)
  method <- spec[spec$key == "method", ]
  expect_true(method$mandatory)
  expect_true(method$has_default)
  expect_false(method$required)
  expect_identical(method$default, "pca")
  expect_true(spec$required[spec$key == "in"])
  expect_false(spec$active[spec$key == "rescale.minmax.outmin"])
  expect_false(spec$active[spec$key == "method.ica.g"])
  expect_true(spec$has_pixel[spec$key == "out"])
  expect_identical(spec$pixel_default[spec$key == "out"], "float")
})

test_that("command templates retain mandatory keys and avoid inactive branches", {
  gili <- local_otb_fixture()
  cmd <- otb_build_cmd("DimensionalityReduction", gili, require_output = FALSE)
  expect_true("in" %in% names(cmd))
  expect_true(is.na(cmd[["in"]]))
  expect_true("method" %in% names(cmd))
  expect_false(any(startsWith(names(cmd), "method.ica.")))
  cmd <- otb_build_cmd("DimensionalityReduction", gili, include_optional = "defaults")
  expect_identical(cmd$method, "pca")
  expect_identical(cmd$method.pca.whiten, "true")
  expect_false(any(startsWith(names(cmd), "rescale.minmax.")))
  expect_false("outinv" %in% names(cmd))
  expect_s3_class(attr(cmd, "otb_spec"), "data.frame")
})

test_that("choice branches work independently of the selector name", {
  gili <- list(exist = TRUE)
  local_mocked_bindings(.otb_help_text = function(...) c(
    "Parameters:",
    "MISSING -in <string> Input (mandatory)",
    "-filter <string> Filter [gradient/touzi] (mandatory, default value is gradient)",
    "-filter.touzi.radius <int32> Radius (mandatory, default value is 1)",
    "-filter.gradient.mode <string> Mode [a/b] (mandatory, default value is a)",
    "-filter.gradient.mode.a.threshold <float> Threshold (mandatory, default value is 0)"
  ), .package = "link2GI")
  cmd <- otb_build_cmd("EdgeExtraction", gili, include_optional = "defaults")
  expect_false("filter.touzi.radius" %in% names(cmd))
  expect_identical(cmd$filter.gradient.mode.a.threshold, "0")
})

test_that("unparseable help fails instead of producing an empty command", {
  local_mocked_bindings(.otb_help_text = function(...) "ERROR: application not found",
                        .package = "link2GI")
  expect_error(otb_capabilities("Unknown", list(exist = TRUE)), "parse|parameters", ignore.case = TRUE)
  expect_error(otb_build_cmd("Unknown", list(exist = TRUE)), "parse|parameters", ignore.case = TRUE)
})

test_that("legacy parsing keeps defaults and exposes help without serializing it", {
  gili <- local_otb_fixture()
  cmd <- parseOTBFunction("DimensionalityReduction", gili)
  expect_identical(cmd[["in"]], "mandatory")
  expect_identical(cmd$method, "pca")
  expect_type(cmd$help, "list")
  cmd[["in"]] <- "input.tif"
  cmd$out <- "output.tif"
  line <- runOTB(cmd, gili, retCommand = TRUE)
  line <- readable_otb_preview(line)
  expect_false(grepl("-help", line, fixed = TRUE))
  expect_false(grepl("mandatory", line, fixed = TRUE))
})

test_that("method changes discard only automatically inserted inactive defaults", {
  gili <- local_otb_fixture()
  cmd <- otb_build_cmd("DimensionalityReduction", gili, include_optional = "defaults")
  cmd[["in"]] <- "input.tif"
  cmd$out <- "output.tif"
  cmd$method <- "ica"
  line <- runOTB(cmd, gili, retCommand = TRUE)
  line <- readable_otb_preview(line)
  expect_false(grepl("-method.pca.whiten", line, fixed = TRUE))
  cmd$method.pca.whiten <- "false"
  expect_error(runOTB(cmd, gili, retCommand = TRUE), "inactive")
})

test_that("unknown choice branches are excluded until a parent is selected", {
  local_mocked_bindings(.otb_help_text = function(...) c(
    "Parameters:",
    "MISSING -mode <string> Mode (mandatory)",
    "-mode.a.output <string> Output (mandatory)",
    "-mode.b.radius <int32> Radius (mandatory, default value is 1)"
  ), .package = "link2GI")
  gili <- list(exist = TRUE, launcher = "otbcli")
  spec <- otb_args_spec("Probe", gili)
  expect_true(is.na(spec$active[spec$key == "mode.a.output"]))
  cmd <- otb_build_cmd("Probe", gili, include_optional = "defaults", require_output = FALSE)
  expect_identical(names(cmd), c("", "mode"))
  cmd$mode <- "a"
  expect_error(runOTB(cmd, gili), "Missing required.*mode.a.output")
  cmd$mode <- "b"
  expect_match(readable_otb_preview(runOTB(cmd, gili, retCommand = TRUE)), "-mode b", fixed = TRUE)
})

test_that("output setters retain the spec and validate before creating directories", {
  gili <- local_otb_fixture()
  cmd <- otb_build_cmd("DimensionalityReduction", gili)
  td <- tempfile("link2gi-out-")
  withr::defer(unlink(td, recursive = TRUE))
  expect_error(otb_set_out(cmd, gili, path = file.path(td, "out.tif"), pixel_type = "bogus"), "pixel type")
  expect_false(dir.exists(td))
  expect_error(otb_set_out(cmd, gili, key = "in", path = file.path(td, "out.tif")), "not a recognized output")
  expect_false(dir.exists(td))
  cmd <- otb_set_out(cmd, gili, path = file.path(td, "out.tif"))
  expect_identical(cmd$out[2], "float")
  expect_s3_class(attr(cmd, "otb_spec"), "data.frame")
  writeLines("existing", cmd$out[1])
  expect_error(otb_set_out(cmd, gili, path = cmd$out[1], overwrite = FALSE), "overwrite=FALSE", fixed = TRUE)
})

test_that("template values are checked against choices and declared types", {
  gili <- local_otb_fixture()
  cmd <- otb_build_cmd("DimensionalityReduction", gili, include_optional = "defaults")
  cmd$method <- "invalid"
  expect_error(runOTB(cmd, gili, retCommand = TRUE), "must be one of")
  cmd$method <- "pca"
  cmd$nbcomp <- "1.5"
  expect_error(runOTB(cmd, gili, retCommand = TRUE), "integer")
  cmd$nbcomp <- "3"
  cmd$normalize <- "yes"
  expect_error(runOTB(cmd, gili, retCommand = TRUE), "true, false")
})
