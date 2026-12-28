# Standalone regression tests for the source check; no installed package needed.
script_arg <- grep("^--file=", commandArgs(), value = TRUE)
script <- sub("^--file=", "", script_arg[[1]])
checks <- new.env(parent = baseenv())
sys.source(file.path(dirname(script), "check-source.R"), checks)

local({
  root <- tempfile("source check ")
  dir.create(file.path(root, "R"), recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE))
  first <- file.path(root, "R", "first.R")
  second <- file.path(root, "R", "second.R")
  failure <- function(pattern) {
    error <- tryCatch(checks$check_source_hygiene(root), error = identity)
    stopifnot(inherits(error, "error"), grepl(pattern, conditionMessage(error), fixed = TRUE))
  }

  writeLines(c("first <- function() { helper <- function() 1; helper() }",
               "second <- function() { helper <- function() 2; helper() }",
               "`%or%` <- function(a, b) a"), first)
  definitions <- checks$check_source_hygiene(root)
  stopifnot(identical(definitions$name, c("first", "second", "%or%")))

  writeLines("first <- function() 3", second)
  failure("Duplicate package-level function definitions:")
  failure("second.R:1")

  writeLines("`%or%` <- function(a, b) b", second)
  failure("%or%")

  writeLines(c("{", "third = function() 1", "third <- function() 2", "}"), second)
  failure("third")

  writeLines(c("single <- function() 1", "single <- function() 2"), second)
  failure("single")

  writeLines("unclosed <- function(", second)
  failure("unexpected end of input")
  unlink(c(first, second))
  failure("No R source files")
})
message("Source check regression tests passed.")
