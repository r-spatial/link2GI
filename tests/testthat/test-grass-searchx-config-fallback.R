test_that("GRASS fallback selects a validated directory and reads its version", {
  local_mocked_bindings(
    .link2gi_which = function(x) "/usr/bin/grass",
    .link2gi_sys2 = function(...) character(),
    .link2gi_glob = function(path) if (startsWith(path, "/usr/lib/")) c("/usr/lib/grass83", "/usr/lib/grass84") else character(),
    .link2gi_dir_exists = function(path) path %in% c("/usr/lib/grass83", "/usr/lib/grass84", "/usr/lib/grass83/etc", "/usr/lib/grass84/etc"),
    .link2gi_file_exists = function(path) path %in% c("/usr/lib/grass83/etc/VERSIONNUMBER", "/usr/lib/grass84/etc/VERSIONNUMBER"),
    .link2gi_readLines = function(...) "8.4.2",
    .package = "link2GI"
  )
  out <- searchGRASSX()
  expect_identical(out$instDir, "/usr/lib/grass84")
  expect_identical(out$version, "8.4.2")
})

test_that("GRASS fallback keeps an unknown version explicit", {
  local_mocked_bindings(
    .link2gi_which = function(x) "/usr/bin/grass",
    .link2gi_sys2 = function(...) stop("configuration unavailable"),
    .link2gi_glob = function(path) if (startsWith(path, "/opt/")) "/opt/grass84" else character(),
    .link2gi_dir_exists = function(path) path %in% c("/opt/grass84", "/opt/grass84/etc", "/opt/grass84/scripts"),
    .link2gi_file_exists = function(path) FALSE,
    .package = "link2GI"
  )
  out <- searchGRASSX()
  expect_identical(out$instDir, "/opt/grass84")
  expect_true(is.na(out$version))
})
