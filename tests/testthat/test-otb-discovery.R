test_that("discovery and linking select actual version tuples and honor overrides", {
  skip_on_os("windows")
  td <- withr::local_tempdir(pattern = "otb installs ")
  bins <- vapply(c("8.1.2", "9.1.1", "10.0.0"), function(v) {
    make_otb_installation(file.path(td, paste0("OTB-", v)), version = v)
  }, character(1))
  hits <- findOTB(td)
  expect_equal(nrow(hits), 3L)
  selected <- linkOTB(searchLocation = td)
  expect_identical(selected$selected_version, "10.0.0")
  expect_identical(selected$binDir, unname(bins[3]))
  expect_identical(linkOTB(root_OTB = dirname(bins[1]))$binDir, unname(bins[1]))
  expect_true(linkOTB(bin_OTB = bins[1], ver_select = TRUE)$exist)
  expect_identical(linkOTB(searchLocation = td, ver_select = 2)$binDir, hits$binDir[2])
  expect_false(linkOTB(searchLocation = td, type_OTB = "missing")$exist)
  expect_error(linkOTB(searchLocation = td, ver_select = 99), "row index")
  expect_error(linkOTB(searchLocation = td, ver_select = TRUE), "numeric row index")
  expect_identical(link2GI:::getrowotbVer(c(bins[2], bins[1])), 1L)
  before <- Sys.getenv(c("PATH", "OTB_APPLICATION_PATH"), unset = NA_character_)
  expect_null(linkOTB(bin_OTB = bins[1], returnPaths = FALSE))
  expect_identical(Sys.getenv(names(before), unset = NA_character_), before)
})

test_that("findOTB and linkOTB use the same default search on every platform", {
  td <- withr::local_tempdir()
  bin <- make_otb_installation(file.path(td, "OTB-9.1.1"), windows = TRUE)
  hits <- link2GI:::.otb_installation(bin, platform = "Windows")
  calls <- list()
  local_mocked_bindings(.otb_search = function(roots = NULL, maxdepth = 8L, quiet = TRUE, platform = "Linux") {
    calls[[length(calls) + 1L]] <<- list(roots = roots, platform = platform)
    hits
  }, .otb_platform = function() "Windows", .package = "link2GI")
  expect_equal(nrow(findOTB()), 1L)
  expect_true(linkOTB()$exist)
  expect_null(calls[[1]]$roots)
  expect_null(calls[[2]]$roots)
  expect_identical(calls[[1]]$platform, calls[[2]]$platform)
})

test_that("bounded searches handle spaces, launcher-only bundles and symlink cycles", {
  skip_on_os("windows")
  td <- withr::local_tempdir(pattern = "otb roots ")
  bin <- make_otb_installation(file.path(td, "one", "OTB-9.1.1"))
  expect_false(searchOTBX(td, maxdepth = 2L))
  expect_equal(nrow(searchOTBX(td, maxdepth = 3L)), 1L)
  expect_equal(nrow(searchOTBX(bin, maxdepth = 0L)), 1L)
  expect_error(searchOTBX(td, maxdepth = -1), "non-negative integer")
  if (file.symlink(td, file.path(td, "loop"))) {
    expect_equal(nrow(searchOTBX(td, maxdepth = 8L)), 1L)
  }
})

test_that("neutral installation paths can obtain a version from application help", {
  skip_on_os("windows")
  td <- withr::local_tempdir()
  bin <- make_otb_installation(file.path(td, "neutral"), version = "9.7.1")
  expect_identical(linkOTB(bin_OTB = bin)$selected_version, "9.7.1")
})

test_that("Windows search aliases and descriptors preserve launcher and plugin discovery", {
  td <- withr::local_tempdir(pattern = "windows otb ")
  bin <- make_otb_installation(file.path(td, "OTB-9.1.1"), windows = TRUE, env = "ps1")
  file.create(file.path(bin, c("otbcli_Another.bat", "otbcli_ReadImageInfo.ps1")))
  hits <- searchOTBW(DL = td)
  expect_equal(nrow(hits), 1L)
  expect_identical(hits$otbCmd, hits$launcher)
  expect_match(hits$envScript, "otbenv.ps1", fixed = TRUE)
  expect_identical(searchOTBW(searchLocation = td), hits)
  gili <- link2GI:::.linkOTB_windows(bin_OTB = bin)
  expect_true(gili$exist)
  expect_identical(gili$platform, "Windows")
  expect_identical(parseOTBAlgorithms(gili), "ReadImageInfo")
})

test_that("Unix environment maps include multiarch and macOS loader paths", {
  td <- withr::local_tempdir()
  bin <- make_otb_installation(file.path(td, "OTB-9.1.1"))
  root <- dirname(bin)
  dir.create(file.path(root, "lib", "x86_64-linux-gnu", "otb", "applications"), recursive = TRUE)
  env <- link2GI:::.otb_env_linux(root, platform = "Darwin")
  expect_true(all(c("DYLD_LIBRARY_PATH", "DYLD_FALLBACK_LIBRARY_PATH") %in% names(env)))
  expect_match(env[["OTB_APPLICATION_PATH"]], "x86_64-linux-gnu", fixed = TRUE)
  expect_false("LD_LIBRARY_PATH" %in% names(env))
})
