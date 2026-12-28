# Locate and set up GDAL command-line bindings

An explicit bin_GDAL directory or gdalinfo executable takes precedence
over discovery. Candidates must contain an executable gdalinfo. Every
successful selection prepends its bin directory to PATH and resolves
local GDAL data.

## Usage

``` r
linkGDAL(
  bin_GDAL = NULL,
  searchLocation = NULL,
  ver_select = FALSE,
  quiet = TRUE,
  returnPaths = TRUE
)
```

## Arguments

- bin_GDAL:

  Optional bin directory or full gdalinfo executable path.

- searchLocation:

  Search roots passed to findGDAL() when bin_GDAL is NULL.

- ver_select:

  FALSE selects the newest numeric version, with path order breaking
  ties; TRUE prompts interactively when several installations exist; a
  positive integer selects a row. Unknown versions use lexical path
  order.

- quiet:

  Suppress selection messages.

- returnPaths:

  Return the descriptor when TRUE; FALSE applies environment setup
  invisibly.

## Value

A list with path, bin, py, installed, version and exist. Invalid
explicit paths return exist=FALSE without falling back to another
installation.

## Examples

``` r
# Set LINK2GI_GDAL_BIN to the directory containing your GDAL executables.
gdal_bin <- Sys.getenv("LINK2GI_GDAL_BIN")
if (nzchar(gdal_bin)) {
  workdir <- tempfile("link2gi gdal ")
  dir.create(workdir)
  ctx <- link2GI::gdal_context(
    binDir = gdal_bin,
    log_file = file.path(workdir, "gdal-run.ndjson"),
    help_cache_dir = file.path(workdir, "help")
  )
  version <- link2GI::run_gdal(ctx, "gdalinfo", "--version")
  stopifnot(version$status == 0L)
  print(version$stdout)

  # Reuse an existing linkGDAL() result when one is already available.
  gdal_link <- link2GI::linkGDAL(bin_GDAL = gdal_bin)
  stopifnot(isTRUE(gdal_link$exist))
  linked_ctx <- link2GI::gdal_context_from_link(
    gdal_link, log_file = ctx$log_file, help_cache_dir = ctx$help_cache_dir
  )

  help_text <- link2GI::gdal_help(ctx, "gdal_translate")
  skel <- link2GI::gdal_skeleton(ctx, "gdal_translate")
  infile <- system.file("ex/elev.tif", package = "terra")
  outfile <- file.path(workdir, "translated image.tif")
  args <- link2GI::gdal_build_args(
    skel, opts = list(of = "GTiff", ot = "Float32"),
    positional = c(infile, outfile)
  )
  translated <- link2GI::run_gdal(ctx, "gdal_translate", args)
  if (translated$status != 0L) stop(paste(translated$stderr, collapse = "\n"))
  gdal_result <- terra::rast(outfile)
  print(terra::nlyr(gdal_result))

  # Fingerprinting also probes ogrinfo and gdalsrsinfo when available.
  fingerprint <- link2GI::gdal_fingerprint(ctx)
  print(fingerprint$gdalinfo_version)
}
#> [1] "GDAL 3.8.4, released 2024/02/08"
#> [1] 1
#> [1] "GDAL 3.8.4, released 2024/02/08"
```
