otb_fixture <- function() {
  readLines(testthat::test_path("fixtures", "otb", "DimensionalityReduction-9.1.1.txt"))
}

readable_otb_preview <- function(command) {
  if (!grepl("-EncodedCommand", command, fixed = TRUE)) return(command)
  token <- utils::tail(strsplit(command, "[[:space:]]+")[[1]], 1L)
  token <- gsub("^[\"']|[\"']$", "", token)
  raw <- jsonlite::base64_dec(token)
  script <- iconv(list(raw), from = "UTF-16LE", to = "UTF-8")[[1]]
  gsub('"', "", script, fixed = TRUE)
}

local_otb_fixture <- function(.local_envir = parent.frame()) {
  testthat::local_mocked_bindings(
    .otb_help_text = function(...) otb_fixture(),
    .package = "link2GI", .env = .local_envir
  )
  list(exist = TRUE, launcher = "otbApplicationLauncherCommandLine")
}

local_cli_script <- function(lines, .local_envir = parent.frame()) {
  td <- tempfile("link2gi process ")
  dir.create(td)
  withr::defer(unlink(td, recursive = TRUE), envir = .local_envir)
  script <- file.path(td, "probe.R")
  writeLines(lines, script)
  list(command = file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"),
       script = script, dir = td)
}

local_otb_process <- function(lines, .local_envir = parent.frame()) {
  testthat::skip_on_os("windows")
  probe <- local_cli_script(lines, .local_envir)
  dir.create(file.path(probe$dir, "bin"))
  dir.create(file.path(probe$dir, "lib", "otb", "applications"), recursive = TRUE)
  launcher <- file.path(probe$dir, "bin", "launcher")
  writeLines(c("#!/bin/sh", paste("exec", shQuote(probe$command), shQuote(probe$script), '"$@"')), launcher)
  Sys.chmod(launcher, "0755")
  list(exist = TRUE, otbRoot = probe$dir, launcher = launcher)
}
