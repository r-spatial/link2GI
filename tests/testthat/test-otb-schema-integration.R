test_that("installed OTB applications accept their own parsed command templates", {
  bin <- Sys.getenv("LINK2GI_TEST_OTB_BIN")
  skip_if(!nzchar(bin), "Set LINK2GI_TEST_OTB_BIN for the installed application schema sweep")
  gili <- linkOTB(bin_OTB = bin)
  applications <- parseOTBAlgorithms(gili)
  expect_gt(length(applications), 0L)
  for (algo in applications) {
    spec <- otb_args_spec(algo, gili)
    for (mode in c("none", "defaults", "all_na")) {
      cmd <- link2GI:::.otb_cmd_from_spec(algo, spec, mode, require_output = TRUE)
      result <- tryCatch(link2GI:::.otb_normalize_cmd(cmd, validate_required = FALSE), error = identity)
      expect_false(inherits(result, "error"), info = paste(algo, mode, if (inherits(result, "error")) conditionMessage(result)))
    }
  }
})
