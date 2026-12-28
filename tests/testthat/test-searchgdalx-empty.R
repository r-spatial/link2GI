test_that("searchGDALX returns an empty descriptor for empty roots and diagnostics", {
  skip_on_os("windows")
  td <- withr::local_tempdir()
  expect_equal(nrow(searchGDALX(td)$gdalInstallations), 0L)
  local_mocked_bindings(.cli_run = function(...) {
    list(status = 1L, stdout = "find: invalid path", stderr = "find failed")
  }, .package = "link2GI")
  expect_equal(nrow(searchGDALX(td)$gdalInstallations), 0L)
  expect_false(searchSAGAX(td))
})
