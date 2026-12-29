test_that("GRASS vector import converts inputs and preserves the documented map name", {
  td <- withr::local_tempdir()
  x <- sf::st_sfc(sf::st_point(c(1, 2)), crs = 3035)
  imported <- NULL
  local_mocked_bindings(
    linkGRASS = function(...) invisible(NULL),
    .grass_exec = function(cmd, ...) { imported <<- c(list(cmd = cmd), list(...)); invisible(NULL) },
    .package = "link2GI"
  )
  sf2gvec(x, obj_name = "Zensus_Bevoelkerung_100m", gisdbase = td, location = "project")
  expect_identical(imported$cmd, "v.import")
  expect_identical(imported$output, "Zensus_Bevoelkerung_100m")
  expect_true(file.exists(imported$input))
  expect_s3_class(sf::st_read(imported$input, quiet = TRUE), "sf")
})

test_that("GRASS vector import and export use the same normalized map name", {
  td <- withr::local_tempdir()
  x <- sf::st_sf(value = 1, geometry = sf::st_sfc(sf::st_point(c(1, 2)), crs = 3035))
  calls <- list()
  local_mocked_bindings(
    linkGRASS = function(...) invisible(NULL),
    .grass_exec = function(cmd, ...) {
      args <- list(...)
      calls[[cmd]] <<- args
      if (cmd == "v.out.ogr") sf::st_write(x, args$output, quiet = TRUE)
      invisible(NULL)
    }, .package = "link2GI"
  )
  sf2gvec(x, obj_name = "Review-map", gisdbase = td, location = "project")
  result <- gvec2sf(x, obj_name = "Review-map", gisdbase = td, location = "project")
  expect_identical(calls[["v.import"]]$output, "Review_map")
  expect_identical(calls[["v.out.ogr"]]$input, "Review_map")
  expect_s3_class(result, "sf")
  expect_equal(result$value, x$value)
})

test_that("GRASS vector process failures propagate with their diagnostic", {
  td <- withr::local_tempdir()
  x <- sf::st_sfc(sf::st_point(c(1, 2)), crs = 3035)
  local_mocked_bindings(linkGRASS = function(...) invisible(NULL),
                        .grass_exec = function(...) stop("vector import failed"), .package = "link2GI")
  expect_error(sf2gvec(x, obj_name = "review", gisdbase = td, location = "project"), "vector import failed")
})
