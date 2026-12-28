# Create a GDAL CLI context from linked binaries

Resolves executable paths for GDAL utilities (e.g., gdalinfo, gdalwarp,
ogr2ogr) under a specific binDir and prepares a per-call environment
(PATH + optional vars).

## Usage

``` r
gdal_context(
  binDir,
  env = character(),
  log_file = file.path(tempdir(), "gdal-run.ndjson"),
  help_cache_dir = file.path(tempdir(), "gdal-help-cache")
)
```

## Arguments

- binDir:

  Character. Directory containing GDAL executables.

- env:

  Named character vector. Additional env vars (e.g., GDAL_DATA,
  PROJ_LIB).

- log_file:

  Character. NDJSON log file path (default: "gdal-run.ndjson" in
  tempdir()).

- help_cache_dir:

  Character. Directory for cached help texts (default: "gdal-help-cache"
  in tempdir()).

## Value

A list (class "gdal_context") with resolved executables and env.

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
  gdal_link <- link2GI::linkGDAL(searchLocation = gdal_bin)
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
