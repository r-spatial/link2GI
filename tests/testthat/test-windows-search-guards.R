test_that("Windows search guards reject drive-less roots before normalization", {
  for (name in c("findGDAL", "findSAGA")) {
    normalized <- character()
    find <- getExportedValue("link2GI", name)
    # Emulate Windows normalizePath(), which adds the current drive to /paths.
    environment(find) <- list2env(list(
      Sys.info = function() c(sysname = "Windows"),
      normalizePath = function(path, ...) {
        normalized <<- c(normalized, path)
        if (startsWith(path, "/")) paste0("D:", path) else path
      },
      searchGDALW = function(DL, quiet) DL,
      searchSAGAW = function(DL, quiet) DL
    ), parent = environment(find))
    for (root in c("/usr/bin", "/nope", "relative", "C:relative", "\\rooted")) {
      expect_false(find(searchLocation = root, quiet = TRUE), info = paste(name, root))
    }
    expect_length(normalized, 0L)
    expect_identical(find(searchLocation = "C:\\Program Files\\GIS", quiet = TRUE), "C:/Program Files/GIS")
    expect_identical(normalized, "C:/Program Files/GIS")
  }
})
