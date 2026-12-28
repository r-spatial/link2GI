test_that("searchGDALX detects a local executable without searching unrelated roots", {
  skip_on_os("windows")
  td <- withr::local_tempdir()
  bin <- make_review_cli(td)
  result <- searchGDALX(MP = td)
  expect_identical(result$gdalInstallations$binDir, normalizePath(bin, winslash = "/"))
  expect_true(any(grepl("gdalinfo$", result$bin[[1]]$gdal_bin)))
})
