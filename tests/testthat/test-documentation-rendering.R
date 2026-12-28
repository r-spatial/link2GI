test_that("rendered CLI articles include their shared example code without configured binaries", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render the articles")
  withr::local_envvar(c(LINK2GI_OTB_BIN = "", LINK2GI_GDAL_BIN = ""))
  td <- tempfile("link2gi articles ")
  dir.create(td)
  withr::defer(unlink(td, recursive = TRUE))
  code_markers <- list(
    link2GI2 = c("applications", "edge_result", "edge_paths"),
    link2GI4 = c("edge_command", "pca_result", "edge_paths"),
    link2GI6 = c("gdal_args", "gdal_result", "fingerprint"),
    link2GI5 = c("project_example", "folder_preview", "initProj"),
    link2GI3 = c("vector_points", "vector_map", "vector_result")
  )
  for (name in names(code_markers)) {
    source <- system.file("vignettes", paste0(name, ".Rmd"), package = "link2GI")
    if (!nzchar(source)) source <- system.file("doc", paste0(name, ".Rmd"), package = "link2GI")
    skip_if(!nzchar(source), "Article sources are not installed; run from the source checkout or built package")
    output <- rmarkdown::render(
      source, output_dir = td, intermediates_dir = td, knit_root_dir = td,
      envir = new.env(parent = asNamespace("link2GI")), quiet = TRUE
    )
    html <- paste(readLines(output, warn = FALSE), collapse = "\n")
    for (marker in code_markers[[name]]) {
      expect_true(grepl(marker, html, fixed = TRUE), info = paste(name, marker))
    }
  }
})

test_that("the README command example executes as displayed", {
  readme <- system.file("README.md", package = "link2GI")
  skip_if(!nzchar(readme), "README is available in the source checkout")
  lines <- readLines(readme)
  first <- match("<!-- example: otb-preview -->", lines)
  last <- match("<!-- /example: otb-preview -->", lines)
  expect_false(is.na(first))
  expect_false(is.na(last))
  code <- lines[seq.int(first + 2L, last - 2L)]
  env <- new.env(parent = baseenv())
  invisible(capture.output(eval(parse(text = code), env)))
  expect_type(env$edge_command, "character")
  expect_match(readable_otb_preview(env$edge_command), "edge image.tif", fixed = TRUE)
})
