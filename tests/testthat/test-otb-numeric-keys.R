test_that("OTB parameter keys beginning with digits survive parsing and previews", {
  text <- readLines(test_path("fixtures", "otb", "HomologousPointsExtraction-9.1.1.txt"))
  local_mocked_bindings(.otb_help_text = function(...) text, .package = "link2GI")
  gili <- list(exist = TRUE, launcher = "otbApplicationLauncherCommandLine")
  expect_true("2wgs84" %in% otb_args_spec("HomologousPointsExtraction", gili)$key)
  for (mode in c("none", "defaults", "all_na")) {
    cmd <- otb_build_cmd("HomologousPointsExtraction", gili, include_optional = mode)
    cmd[["2wgs84"]] <- TRUE
    preview <- runOTB(cmd, gili, retCommand = TRUE)
    expect_match(readable_otb_preview(preview), "-2wgs84 true", fixed = TRUE)
  }
  expect_error(runOTB(list("Probe", `-invalid` = "x"), gili, retCommand = TRUE), "parameter keys")
})
