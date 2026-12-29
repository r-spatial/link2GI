test_that("GRASS infers a raster file's EPSG after reading the dataset", {
  td <- withr::local_tempdir()
  file <- file.path(td, "projected raster.tif")
  raster <- terra::rast(nrows = 2, ncols = 2, vals = 1:4, crs = "EPSG:3035")
  terra::writeRaster(raster, file)
  calls <- list()
  installation <- function(...) list(exist = TRUE, gisbase_GRASS = td, type = "standalone")
  local_mocked_bindings(
    paramGRASSx = installation, paramGRASSw = installation,
    .grass_init = function(...) invisible(NULL),
    .grass_exec = function(cmd, ...) { calls[[cmd]] <<- list(...); invisible(NULL) },
    .package = "link2GI"
  )
  linkGRASS(x = file, gisdbase = td, location = "from_file")
  expect_identical(calls[["g.proj"]]$epsg, 3035)
  linkGRASS(x = raster, epsg = 3857, gisdbase = td, location = "explicit")
  expect_identical(calls[["g.proj"]]$epsg, 3857)
})

test_that("GRASS derives sf and stars CRS and assigns a fallback only when missing", {
  td <- withr::local_tempdir()
  calls <- list()
  installation <- function(...) list(exist = TRUE, gisbase_GRASS = td, type = "standalone")
  local_mocked_bindings(
    paramGRASSx = installation, paramGRASSw = installation,
    .grass_init = function(...) invisible(NULL),
    .grass_exec = function(cmd, ...) { calls[[cmd]] <<- list(...); invisible(NULL) },
    .package = "link2GI"
  )
  x <- sf::st_sf(geometry = sf::st_sfc(sf::st_point(c(1, 2)), crs = 3035))
  linkGRASS(x = x, gisdbase = td, location = "vector")
  expect_identical(calls[["g.proj"]]$epsg, 3035)
  raster <- terra::rast(nrows = 2, ncols = 2, vals = 1:4, crs = "")
  linkGRASS(x = raster, gisdbase = td, location = "unknown")
  expect_identical(calls[["g.proj"]]$epsg, 4326)
  if (requireNamespace("stars", quietly = TRUE)) {
    stars <- stars::st_as_stars(raster)
    sf::st_crs(stars) <- 3035
    linkGRASS(x = stars, gisdbase = td, location = "stars")
    expect_identical(calls[["g.proj"]]$epsg, 3035)
  }
})
