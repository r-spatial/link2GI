test_that("GDAL run logs preserve literal arguments and diagnostics as JSON", {
  td <- withr::local_tempdir(pattern = "gdal logging ")
  probe <- local_cli_script(c(
    "writeLines(commandArgs(TRUE))",
    "cat('diagnostic\\n', file = stderr())"
  ))
  ctx <- gdal_context(dirname(probe$command), log_file = file.path(td, "runs.ndjson"))
  args <- c(probe$script, "a path with spaces", "a\"b\\c", "a\tb")
  result <- run_gdal(ctx, probe$command, args)
  record <- jsonlite::fromJSON(readLines(ctx$log_file))
  expect_identical(record$args, args)
  expect_identical(record$exit_code, 0L)
  expect_identical(record$stderr, "diagnostic")
  expect_identical(record$context_id, ctx$id)
  expect_identical(result$call$args, args)
  expect_length(readLines(ctx$log_file), 1L)
})
