test_that("Windows help queries feed the common parser without global environment changes", {
  td <- withr::local_tempdir()
  bin <- make_otb_installation(file.path(td, "OTB-9.1.1"), windows = TRUE, env = "ps1")
  gili <- link2GI:::.linkOTB_windows(bin_OTB = bin)
  call <- NULL
  local_mocked_bindings(.cli_run = function(command, args, env = NULL, ...) {
    call <<- list(command = command, args = args)
    list(status = 1L, stdout = otb_fixture(), stderr = character())
  }, .package = "link2GI")
  before <- Sys.getenv(c("PATH", "OTB_APPLICATION_PATH"), unset = NA_character_)
  spec <- otb_args_spec("DimensionalityReduction", gili)
  expect_true(spec$required[spec$key == "in"])
  expect_identical(call$command, "powershell.exe")
  expect_true("-EncodedCommand" %in% call$args)
  raw <- jsonlite::base64_dec(utils::tail(call$args, 1L))
  script <- iconv(list(raw), from = "UTF-16LE", to = "UTF-8")[[1]]
  expect_match(script, "DimensionalityReduction", fixed = TRUE)
  expect_false(grepl("ReadImageInfo", script, fixed = TRUE))
  expect_match(script, "-help", fixed = TRUE)
  expect_identical(Sys.getenv(names(before), unset = NA_character_), before)
})

test_that("Windows environment scripts and native argument payloads are explicit", {
  td <- withr::local_tempdir()
  bin <- make_otb_installation(file.path(td, "OTB-9.1.1"), windows = TRUE, env = "bat")
  gili <- link2GI:::.linkOTB_windows(bin_OTB = bin)
  script <- paste(link2GI:::.otb_windows_script(gili, c("BandMath", "-exp", 'im1b1 * (im1b2 + 1)', "a'b", "")), collapse = "\n")
  expect_match(script, "RedirectStandardOutput = $true", fixed = TRUE)
  expect_match(script, "ProcessStartInfo", fixed = TRUE)
  expect_match(script, "UseShellExecute = $false", fixed = TRUE)
  expect_match(script, "im1b1 * (im1b2 + 1)", fixed = TRUE)
  expect_match(script, "a''b", fixed = TRUE)
  gili$envScript <- NA_character_
  expect_error(link2GI:::.otb_windows_script(gili, "BandMath", require_env = TRUE), "envScript not found")
})

test_that("Windows native process arguments and environment isolation work end to end", {
  skip_if(.Platform$OS.type != "windows", "Requires Windows and PowerShell")
  probe <- local_cli_script(c("writeLines(commandArgs(TRUE))", "cat(Sys.getenv('LINK2GI_NATIVE_TEST'), '\\n', sep='')"))
  args <- c(probe$script, "a path with spaces", "a'b\"c", "%PATH%", "a&b", "")
  before <- Sys.getenv("LINK2GI_NATIVE_TEST", unset = NA_character_)
  for (ext in c("ps1", "bat")) {
    env <- file.path(probe$dir, paste0("otbenv.", ext))
    writeLines(if (ext == "ps1") "$env:LINK2GI_NATIVE_TEST = 'child value'" else 'set "LINK2GI_NATIVE_TEST=child value"', env)
    gili <- list(platform = "Windows", launcher = probe$command, envScript = env)
    call <- link2GI:::.otb_process_call(gili, args, require_env = TRUE)
    result <- link2GI:::.cli_run(call$command, call$args, call$env)
    expect_identical(result$status, 0L, info = paste(result$stderr, collapse = "\n"))
    expect_identical(result$stdout, c(args[-1], "child value"))
    expect_identical(Sys.getenv("LINK2GI_NATIVE_TEST", unset = NA_character_), before)
  }
})
