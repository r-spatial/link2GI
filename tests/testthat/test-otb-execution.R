test_that("OTB execution preserves literal arguments and honors quiet", {
  gili <- local_otb_process("writeLines(commandArgs(TRUE))")
  cmd <- list("Probe", `in` = "a path with spaces.tif", expression = "im1b1 * (im1b2 + 1)")
  expect_output(status <- runOTB(cmd, gili, quiet = FALSE), "a path with spaces.tif", fixed = TRUE)
  expect_identical(status, 0L)
  expect_output(runOTB(cmd, gili, quiet = TRUE), NA)
  preview <- runOTB(cmd, gili, retCommand = TRUE)
  preview <- readable_otb_preview(preview)
  expect_match(preview, "OTB_APPLICATION_PATH=", fixed = TRUE)
  expect_identical(system(preview, intern = TRUE), c("Probe", "-in", cmd[["in"]], "-expression", cmd$expression))
})

test_that("OTB failures carry status and captured diagnostics", {
  gili <- local_otb_process(c("cat('reason for failure\\n', file=stderr())", "quit(status=7)"))
  error <- tryCatch(runOTB(list("Probe"), gili), error = identity)
  expect_s3_class(error, "link2gi_process_error")
  expect_identical(error$status, 7L)
  expect_identical(error$stderr, "reason for failure")
  expect_match(conditionMessage(error), "reason for failure", fixed = TRUE)
})

test_that("OTB returns actual rasters or output paths", {
  input <- tempfile(fileext = ".tif")
  output <- tempfile(fileext = ".tif")
  withr::defer(unlink(c(input, output)))
  terra::writeRaster(terra::rast(nrows = 2, ncols = 2, vals = 1:4), input)
  gili <- local_otb_process(c(
    "args <- commandArgs(TRUE)",
    "infile <- args[match('-in', args) + 1L]",
    "outfile <- args[match('-out', args) + 1L]",
    "invisible(file.copy(infile, outfile, overwrite=TRUE))"
  ))
  cmd <- list("Probe", `in` = input, out = c(output, "float"))
  expect_s4_class(runOTB(cmd, gili), "SpatRaster")
  expect_identical(runOTB(cmd, gili, retRaster = FALSE), output)
  expect_identical(runOTB_isolated(cmd, gili), output)
})

test_that("missing output files cannot be reported as a successful raster run", {
  gili <- local_otb_process("invisible(NULL)")
  expect_error(runOTB(list("Probe", out = tempfile(fileext = ".tif")), gili), "output.*missing")
})

test_that("required template values and legacy markers fail before execution", {
  gili <- local_otb_fixture()
  cmd <- otb_build_cmd("DimensionalityReduction", gili)
  expect_error(runOTB(cmd, gili), "Missing required.*in.*out")
  expect_error(runOTB(list("Probe", `in` = "mandatory", help = list()), gili), "Missing required.*in")
  expect_match(readable_otb_preview(runOTB(list("Probe", help = "in"), gili, retCommand = TRUE)), "-help in", fixed = TRUE)
  expect_error(runOTB(list("Probe", `in` = c("a", NA)), gili, retCommand = TRUE), "mixes values with NA")
  expect_error(runOTB(list("Probe", "unnamed"), gili, retCommand = TRUE), "parameter keys")
})

test_that("help queries tolerate nonzero status only with parseable application help", {
  gili <- local_otb_process(c("cat('Parameters:\\n-in <string> Input (mandatory)\\n')", "quit(status=1)"))
  expect_identical(otb_args_spec("Probe", gili)$key, "in")
  gili <- local_otb_process(c("cat('application does not exist\\n')", "quit(status=1)"))
  expect_error(otb_args_spec("Probe", gili), "no Parameters section")
})
