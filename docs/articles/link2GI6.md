# A Deterministic GDAL CLI Context for Reproducible Workflows

The GDAL CLI helpers use the external executables from a selected
directory. Their versions can differ from GDAL libraries linked into
`sf` or `terra`. The examples below are also included in the function
help pages and executed by the documentation tests. They use the
elevation raster shipped with `terra`.

## Arguments remain literal tokens

Argument construction needs no installed GDAL. Supply each value as its
own vector element, including paths containing spaces. Do not pre-quote
values; the runner quotes them at the process boundary.

``` r
# Argument assembly itself does not require installed GDAL binaries.
# For an actual run, obtain the skeleton with gdal_skeleton(ctx, "gdal_translate").
skel <- list(cmd = "gdal_translate")
gdal_args <- link2GI::gdal_build_args(
  skel,
  opts = list(of = "GTiff", ot = "Float32"),
  positional = c("input image.tif", "output image.tif")
)
print(gdal_args)
#> [1] "-of"              "GTiff"            "-ot"              "Float32"
#> [5] "input image.tif"  "output image.tif"
```

For actual calls,
[`gdal_skeleton()`](https://r-spatial.github.io/link2GI/reference/gdal_skeleton.md)
obtains a minimal skeleton from the selected executable’s `--help`. It
extracts flags and usage text without validating all GDAL-specific
option combinations.
[`gdal_build_args()`](https://r-spatial.github.io/link2GI/reference/gdal_build_args.md)
assembles the requested options; GDAL performs the final semantic
validation.

## Configure and run the external tools

Set `LINK2GI_GDAL_BIN` to the directory containing `gdalinfo` and
`gdal_translate`. For example, set the variable in `.Renviron` or with
[`Sys.setenv()`](https://rdrr.io/r/base/Sys.setenv.html). The script
skips external calls when it is unset. `ogrinfo` and `gdalsrsinfo` are
additionally used by the optional fingerprint probes.

The example first builds a context directly from this explicit
directory. It also demonstrates converting a
[`linkGDAL()`](https://r-spatial.github.io/link2GI/reference/linkGDAL.md)
result with
[`gdal_context_from_link()`](https://r-spatial.github.io/link2GI/reference/gdal_context_from_link.md).
Existing
[`linkGDAL()`](https://r-spatial.github.io/link2GI/reference/linkGDAL.md)
discovery may configure global state for some installations; direct
[`gdal_context()`](https://r-spatial.github.io/link2GI/reference/gdal_context.md)
construction avoids that step. The GDAL runner itself supplies a
process-local environment.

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

The workflow creates a GeoTIFF with a filename containing spaces and
reads it back as a
[`terra::SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html).
Inputs, outputs, help cache, and logs use the package example data or a
temporary directory; no download is required.

## Results and errors

[`run_gdal()`](https://r-spatial.github.io/link2GI/reference/run_gdal.md)
returns a list containing `status`, `stdout`, `stderr`, `call`, and
`meta`. Check `status == 0L` before using the output. A nonzero GDAL
exit remains available in the result and log; the example raises an R
error explicitly when translation fails. This differs from
[`runOTB()`](https://r-spatial.github.io/link2GI/reference/runOTB.md),
which raises a `link2gi_process_error` for a nonzero process exit.

With `capture=FALSE`, diagnostics are printed after completion and the
returned output vectors are empty. `timeout` is passed to
[`system2()`](https://rdrr.io/r/base/system2.html) in seconds.

## Reproducibility records

The context fixes executable paths and supplies environment values per
process. A fingerprint records GDAL version, available formats, and a
coordinate-system probe. Each logged call appends one NDJSON record with
the executable, literal arguments, selected environment values, working
directory, timing, exit code, and captured diagnostics. The example uses
its own log and help-cache paths.

Equivalent contexts and binaries are prerequisites for comparable
results; the wrapper cannot make different GDAL versions behave
identically.
