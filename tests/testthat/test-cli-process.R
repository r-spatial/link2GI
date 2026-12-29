test_that("process calls preserve literal arguments and environment values", {
  probe <- local_cli_script(c(
    "cat(Sys.getenv('LINK2GI_TEST_VALUE'), '\\n', sep='')",
    "writeLines(commandArgs(TRUE))",
    "cat('diagnostic\\n', file=stderr())"
  ))
  args <- c(probe$script, "input with spaces.tif", "im1b1 * (im1b2 + 1)", "a'b\"c", "~/literal", "")
  before <- Sys.getenv("LINK2GI_TEST_VALUE", unset = NA_character_)
  result <- link2GI:::.cli_run(probe$command, args,
                             env = c(LINK2GI_TEST_VALUE = "a value with spaces & symbols", OMIT = NA_character_))
  expect_identical(result$status, 0L)
  expect_identical(result$stdout, c("a value with spaces & symbols", args[-1]))
  expect_identical(result$stderr, "diagnostic")
  expect_identical(Sys.getenv("LINK2GI_TEST_VALUE", unset = NA_character_), before)
})

test_that("a Unix command preview reproduces the process call", {
  skip_on_os("windows")
  probe <- local_cli_script("writeLines(c(Sys.getenv('LINK2GI_TEST_VALUE'), commandArgs(TRUE)))")
  line <- link2GI:::.cli_command(probe$command, c(probe$script, "a b", "a'b", ""),
                                env = c(LINK2GI_TEST_VALUE = "x y"))
  expect_identical(system(line, intern = TRUE), c("x y", "a b", "a'b", ""))
})

test_that("GDAL passes its environment as assignments and preserves failure diagnostics", {
  probe <- local_cli_script(c(
    "cat(Sys.getenv('LINK2GI_TEST_VALUE'), '\\n', sep='')",
    "writeLines(commandArgs(TRUE))",
    "cat('failure detail\\n', file=stderr())",
    "quit(status=7)"
  ))
  ctx <- gdal_context(dirname(probe$command), env = c(LINK2GI_TEST_VALUE = "correct value"))
  result <- run_gdal(ctx, probe$command, args = c(probe$script, "input with spaces.tif"), log = FALSE)
  expect_identical(result$status, 7L)
  expect_identical(result$stdout, c("correct value", "input with spaces.tif"))
  expect_identical(result$stderr, "failure detail")
  expect_identical(result$call$args, c(probe$script, "input with spaces.tif"))
})

test_that("process launch failures retain a diagnostic", {
  missing <- tempfile("missing-executable-")
  result <- link2GI:::.cli_run(missing)
  expect_true(result$status != 0L)
  expect_true(length(result$stderr) > 0L)
  expect_error(link2GI:::.cli_stop_status(result, "Probe"), class = "link2gi_process_error")
})

test_that("silent nonzero process statuses preserve launch warnings or add context", {
  run <- link2GI:::.cli_run
  environment(run) <- list2env(list(system2 = function(...) {
    warning("Windows process could not be started")
    127L
  }), parent = environment(run))
  expect_no_warning(result <- run("missing-probe"))
  expect_identical(result$status, 127L)
  expect_identical(result$stderr, "Windows process could not be started")

  environment(run)$system2 <- function(...) 7L
  result <- run("silent-probe")
  expect_identical(result$status, 7L)
  expect_match(result$stderr, "status 7: silent-probe", fixed = TRUE)
})
