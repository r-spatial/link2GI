test_that("createFolders can describe paths without creating them", {
  td <- file.path(withr::local_tempdir(), "not-created")
  paths <- createFolders(td, c("run/", "run", "data/raw", "docs/raw"), create_folders = FALSE)
  expect_false(dir.exists(td))
  expected <- file.path(normalizePath(dirname(td), winslash = "/"), basename(td), "run")
  expect_identical(paths$run, expected)
  expect_true(all(c("data_raw", "docs_raw") %in% names(paths)))
  paths <- createFolders(td, c("run/", "data/raw", "docs/raw"))
  expect_true(all(dir.exists(unlist(paths))))
})

test_that("project presets resolve library references and include bootstrap dependencies", {
  cfg <- setup_default()
  expect_true(all(c("link2GI", "yaml", "rprojroot") %in% cfg$base$libs))
  expect_true(all(c("terra", "sf", "rprojroot") %in% cfg$advancedSpatial$libs))
  expect_false(any(startsWith(cfg$advancedSpatial$libs, "@")))
  expect_identical(setup_default("advancedSpatial")$libs, cfg$advancedSpatial$libs)
  expect_error(setup_default("not-a-preset"), "Unknown project preset")
  expect_error(link2GI:::.project_resolve_libraries("@missing", list()), "Unknown project library reference")
  expect_error(link2GI:::.project_resolve_libraries("@a", list(a = "@b", b = "@a")), "Cyclic project library reference")
})

test_that("a generated base project can start and load phase configuration", {
  skip_if_not_installed("rprojroot")
  td <- file.path(withr::local_tempdir(pattern = "project root "), "example")
  dirs <- initProj(td, standard_setup = "base", appendlibs = character(), init_git = FALSE, init_renv = FALSE)
  expect_true(file.exists(file.path(td, "src", "main-control.R")))
  expect_true(file.exists(file.path(td, "src", "functions", "000_setup.R")))
  canonical <- normalizePath(td, winslash = "/", mustWork = TRUE)
  expect_identical(dirs$run, file.path(canonical, "data", "run"))
  expect_identical(dirs$tmp, file.path(canonical, "tmp"))
  for (path in list.files(file.path(td, "src"), pattern = "[.]R$", full.names = TRUE, recursive = TRUE)) {
    expect_no_error(parse(path))
  }
  withr::local_dir(td)
  env <- new.env(parent = globalenv())
  expect_no_error(sys.source(file.path(td, "src", "main-control.R"), env))
  expect_identical(env$dirs$run, dirs$run)
  expect_null(env$config_master$searchLocations$otb_searchLocation)
  master <- env$config_master
  for (phase in c("pre-processing", "processing", "post-processing")) {
    expect_no_error(sys.source(file.path(td, "src", paste0(phase, ".R")), env))
  }
  expect_identical(env$config_master, master)
})

test_that("additional libraries and folder presets reach the generated setup", {
  td <- file.path(withr::local_tempdir(), "example")
  loaded <- NULL
  local_mocked_bindings(loadLibraries = function(libs) { loaded <<- libs; invisible(NULL) }, .package = "link2GI")
  initProj(td, standard_setup = "advancedSpatial", appendlibs = c("", "MASS"), init_git = FALSE, init_renv = FALSE)
  expect_true("MASS" %in% loaded)
  expect_true("terra" %in% loaded)
  expect_false(any(!nzchar(loaded) | startsWith(loaded, "@")))
  setup <- new.env(parent = globalenv())
  setup$root_folder <- td
  sys.source(file.path(td, "src", "functions", "000_setup.R"), setup)
  expect_true("MASS" %in% loaded)
  expect_true(dir.exists(setup$dirs$run))
})

test_that("empty library values cannot trigger package installation and options are restored", {
  installed <- character()
  loaded <- character()
  local_mocked_bindings(
    .project_library_available = function(package) TRUE,
    .project_install_library = function(package) installed <<- c(installed, package),
    .project_load_library = function(package) { loaded <<- c(loaded, package); TRUE },
    .package = "link2GI"
  )
  withr::local_options(install.packages.check.source = "custom")
  expect_no_error(link2GI:::loadLibraries(c("", " ", "yaml", "yaml")))
  expect_identical(installed, character())
  expect_identical(loaded, "yaml")
  expect_identical(getOption("install.packages.check.source"), "custom")
  local_mocked_bindings(.project_library_available = function(package) FALSE,
                        .project_install_library = function(package) stop("installation failed"), .package = "link2GI")
  expect_error(link2GI:::loadLibraries("MissingPackage"), "installation failed")
  expect_identical(getOption("install.packages.check.source"), "custom")
})

test_that("optional project features report missing packages before creating files", {
  td <- file.path(withr::local_tempdir(), "not-created")
  local_mocked_bindings(.project_library_available = function(package) FALSE, .package = "link2GI")
  expect_error(initProj(td, standard_setup = "base", init_renv = TRUE), "optional package 'renv'", fixed = TRUE)
  expect_false(dir.exists(td))
  expect_error(initProj(td, standard_setup = "base", openproject = TRUE), "optional package 'rstudioapi'", fixed = TRUE)
  expect_false(dir.exists(td))
})
