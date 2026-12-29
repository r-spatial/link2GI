test_that("additional folders preserve project bootstrap aliases", {
  td <- withr::local_tempdir()
  root <- file.path(td, "project")
  dirs <- initProj(root, standard_setup = "base", folders = c("extra/functions", "extra/configs", "extra/src"))
  for (name in c("src", "functions", "configs")) {
    relative <- if (name == "src") "src" else file.path("src", name)
    expect_identical(dirs[[name]], file.path(root, relative))
  }
  expect_true(file.exists(file.path(root, "src", "main-control.R")))
  expect_true(file.exists(file.path(root, "src", "functions", "000_setup.R")))
  withr::local_dir(root)
  env <- new.env(parent = globalenv())
  expect_no_error(sys.source(file.path(root, "src", "main-control.R"), env))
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

test_that("global paths ignore inherited names and empty sets are valid", {
  td <- withr::local_tempdir()
  before <- if (exists("raw", .GlobalEnv, inherits = FALSE)) get("raw", .GlobalEnv) else NULL
  if (!is.null(before)) rm("raw", envir = .GlobalEnv)
  withr::defer({
    if (exists("raw", .GlobalEnv, inherits = FALSE)) rm("raw", envir = .GlobalEnv)
    if (!is.null(before)) assign("raw", before, envir = .GlobalEnv)
  })
  expect_no_warning(setupProj(td, folders = "data/raw", global = TRUE))
  expect_identical(get("raw", .GlobalEnv, inherits = FALSE), file.path(td, "data/raw"))
  expect_warning(setupProj(td, folders = "data/raw", global = TRUE), "already exists")
  expect_no_error(setupProj(td, folders = character(), global = TRUE))
})
