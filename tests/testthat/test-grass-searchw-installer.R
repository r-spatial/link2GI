test_that("Windows GRASS discovery normalizes installer metadata without changing options", {
  withr::local_options(warn = 2L, show.error.messages = FALSE)
  local_mocked_bindings(
    .bf_wpath = function(path) gsub("\\\\", "/", path),
    .link2gi_sys2 = function(command, args = character(), ...) {
      expect_identical(command, "cmd.exe")
      if (identical(tolower(args[1:2]), c("/c", "where"))) {
        return(c("C:/OSGeo4W64/bin/grass84.bat", "C:/GRASS 8.4/grass.bat"))
      }
      if (identical(tolower(args[1:2]), c("/c", "type"))) {
        if (grepl("OSGeo4W", args[[3]], fixed = TRUE)) {
          return(c("@echo off", "set OSGEO4W_ROOT=C:/OSGeo4W64"))
        }
        return(c("@echo off", "rem NSIS installer", "set GISBASE=C:/GRASS 8.4"))
      }
      stop("Unexpected command")
    },
    .link2gi_dir_exists = function(path) path %in% c("C:/OSGeo4W64", "C:/GRASS 8.4"),
    .link2gi_file_exists = function(path) FALSE,
    .package = "link2GI"
  )
  result <- searchGRASSW(DL = "C:/", quiet = TRUE)
  expect_s3_class(result, "data.frame")
  expect_identical(result$installation_type, c("osgeo4w", "nsis"))
  expect_identical(getOption("warn"), 2L)
  expect_identical(getOption("show.error.messages"), FALSE)
})

test_that("Windows GRASS discovery returns FALSE for an empty search", {
  local_mocked_bindings(.link2gi_sys2 = function(...) character(), .package = "link2GI")
  expect_false(searchGRASSW(DL = "C:/", quiet = TRUE))
})
