test_that("additional folders preserve project bootstrap aliases", {
  td <- withr::local_tempdir()
  root <- file.path(td, "project")
  dirs <- initProj(root, standard_setup = "base", folders = c("extra/functions", "extra/configs", "extra/src"))
  canonical <- normalizePath(root, winslash = "/", mustWork = TRUE)
  for (name in c("src", "functions", "configs")) {
    relative <- if (name == "src") "src" else file.path("src", name)
    expect_identical(dirs[[name]], file.path(canonical, relative))
  }
  expect_true(file.exists(file.path(root, "src", "main-control.R")))
  expect_true(file.exists(file.path(root, "src", "functions", "000_setup.R")))
  withr::local_dir(root)
  env <- new.env(parent = globalenv())
  expect_no_error(sys.source(file.path(root, "src", "main-control.R"), env))
})

test_that("project preview and creation keep canonical paths through a symlink", {
  skip_on_os("windows") # Symlink creation can require elevated Windows privileges.
  td <- withr::local_tempdir(pattern = "project symlink ")
  physical <- file.path(td, "physical")
  linked <- file.path(td, "linked")
  dir.create(physical)
  expect_true(file.symlink(physical, linked))
  root <- file.path(linked, "not-created", "project")
  expected <- file.path(normalizePath(physical, winslash = "/"), "not-created", "project")
  preview <- createFolders(root, c("data/run", "src/configs"), create_folders = FALSE)
  expect_false(dir.exists(root))
  expect_identical(preview$run, file.path(expected, "data/run"))
  dirs <- initProj(root, standard_setup = "base", folders = c("extra/configs", "extra/functions"))
  expect_identical(dirs$run, preview$run)
  expect_identical(dirs$configs, file.path(expected, "src/configs"))
  expect_identical(dirs$functions, file.path(expected, "src/functions"))
  withr::local_dir(root)
  env <- new.env(parent = globalenv())
  expect_no_error(sys.source(file.path(root, "src/main-control.R"), env))
  expect_identical(env$dirs$run, dirs$run)
})

test_that("native temporary paths stay stable before and after project creation", {
  td <- withr::local_tempdir(pattern = "native project ")
  if (.Platform$OS.type == "windows") td <- utils::shortPathName(td)
  root <- file.path(td, "not-created", "project")
  preview <- createFolders(root, "data/run", create_folders = FALSE)
  dirs <- initProj(root, standard_setup = "base", folders = c("extra/configs", "extra/functions"))
  expect_identical(dirs$run, preview$run)
  canonical <- normalizePath(root, winslash = "/", mustWork = TRUE)
  expect_identical(dirs$configs, file.path(canonical, "src/configs"))
  expect_identical(dirs$functions, file.path(canonical, "src/functions"))
  withr::local_dir(root)
  env <- new.env(parent = globalenv())
  expect_no_error(sys.source(file.path(root, "src/main-control.R"), env))
  expect_identical(env$dirs$run, dirs$run)
})

test_that("project helpers load into the caller and failures name the script", {
  td <- withr::local_tempdir()
  functions <- file.path(td, "functions")
  dir.create(functions)
  writeLines("This is not R code.", file.path(functions, "README.md"))
  writeLines('review_helper <- function() 42', file.path(functions, "helper.R"))
  env <- new.env(parent = globalenv())
  env$td <- td
  env$functions <- functions
  evalq(link2GI::setupProj(td, folders = "data", fcts_folder = functions), env)
  expect_identical(env$review_helper(), 42)
  expect_false(exists("review_helper", .GlobalEnv, inherits = FALSE))
  writeLines('stop("broken helper")', file.path(functions, "broken.R"))
  expect_error(setupProj(td, folders = "data", fcts_folder = functions), "broken[.]R.*broken helper")
  writeLines('invalid <- function(', file.path(functions, "broken.R"))
  expect_error(setupProj(td, folders = "data", fcts_folder = functions), "broken[.]R")
})

test_that("global exports retain their behavior outside CRAN checks", {
  skip_on_cran()
  td <- withr::local_tempdir()
  target <- globalenv()
  had_raw <- exists("raw", envir = target, inherits = FALSE)
  before <- if (had_raw) get("raw", envir = target, inherits = FALSE) else NULL
  if (had_raw) rm("raw", envir = target)
  withr::defer({
    if (exists("raw", envir = target, inherits = FALSE)) rm("raw", envir = target)
    if (had_raw) assign("raw", before, envir = target)
  })
  contexts <- list(
    c(`_R_CHECK_PACKAGE_NAME_` = NA_character_, NOT_CRAN = NA_character_),
    c(`_R_CHECK_PACKAGE_NAME_` = "link2GI", NOT_CRAN = "true")
  )
  for (context in contexts) {
    withr::with_envvar(context, {
      expect_no_warning(setupProj(td, folders = "data/raw", global = TRUE))
      expect_identical(get("raw", envir = target, inherits = FALSE),
                       file.path(normalizePath(td, winslash = "/"), "data/raw"))
      expect_warning(setupProj(td, folders = "data/raw", global = TRUE), "already exists")
      expect_no_error(setupProj(td, folders = character(), global = TRUE))
      rm("raw", envir = target)
    })
  }
})

test_that("CRAN checks suppress global exports and still return project paths", {
  withr::local_envvar(c(`_R_CHECK_PACKAGE_NAME_` = "link2GI", NOT_CRAN = NA_character_))
  td <- withr::local_tempdir()
  before <- ls(globalenv(), all.names = TRUE)
  dirs <- setupProj(td, folders = "data/link2gi_cran_path", global = TRUE)
  expect_true(dir.exists(dirs$link2gi_cran_path))
  root <- file.path(td, "project")
  project <- initProj(root, standard_setup = "base", global = TRUE)
  expect_true(file.exists(file.path(project$src, "main-control.R")))
  expect_identical(ls(globalenv(), all.names = TRUE), before)
  testthat::local_mocked_bindings(
    setup_default = function(default) list(global = TRUE),
    .package = "link2GI"
  )
  preset <- setupProj(td, folders = "data/link2gi_preset_path", standard_setup = "custom")
  expect_true(dir.exists(preset$link2gi_preset_path))
  expect_identical(ls(globalenv(), all.names = TRUE), before)
})

test_that("explicit local environments remain writable during CRAN checks", {
  withr::local_envvar(c(`_R_CHECK_PACKAGE_NAME_` = "link2GI", NOT_CRAN = NA_character_))
  target <- new.env(parent = baseenv())
  expect_no_warning(makeGlobalVariable("raw", list("original"), envir = target))
  expect_identical(target$raw, "original")
  expect_warning(makeGlobalVariable("raw", list("replacement"), envir = target), "already exists")
  expect_identical(target$raw, "original")
  expect_no_error(makeGlobalVariable(character(), list(), envir = target))
})
