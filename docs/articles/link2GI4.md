# OTB Wrapper in link2GI

The OTB interface reads an installed application’s CLI help, builds an
editable command list, and runs it with an explicit process environment.
The examples below are the same scripts used in the function help pages
and integration tests. They require only `link2GI`, its imported
packages, and an OTB installation. No data download is needed.

## Configure the installation

Set `LINK2GI_OTB_BIN` to your installation’s **bin directory** before
running the examples. You can set it in `.Renviron` or with
[`Sys.setenv()`](https://rdrr.io/r/base/Sys.setenv.html). The examples
pass this path directly to `linkOTB(bin_OTB = ...)`, avoiding a full
filesystem search. External OTB calls are skipped when the variable is
unset.

Windows discovery and help queries use the same parameter parser as
Linux and macOS. Windows execution requires PowerShell and the native
OTB launcher; `otbenv.ps1` or `otbenv.bat` is loaded in the child
process when detected.
[`runOTB_isolated()`](https://r-spatial.github.io/link2GI/reference/runOTB_isolated.md)
explicitly requires an environment script on Windows. No parent R
environment variables are changed by the OTB child setup. Native Windows
argument/isolation tests are included, but a Linux test run does not
substitute for running those tests on Windows or for a live macOS run.

## Preview a command without OTB

This example only constructs a command string. Its lightweight
descriptor cannot be used to execute OTB. Paths with spaces remain
single arguments.

``` r
# A command preview needs no installed OTB. This descriptor is for previews only.
otb_preview <- list(
  exist = TRUE,
  launcher = "otbApplicationLauncherCommandLine",
  otbCmd = "otbcli"
)
edge_cmd <- list(
  "EdgeExtraction",
  "in" = "input image.tif",
  out = c("edge image.tif", "float"),
  filter = "touzi"
)
edge_command <- link2GI::runOTB(edge_cmd, otb_preview, retCommand = TRUE)
cat(edge_command, "\n")
#> otbApplicationLauncherCommandLine EdgeExtraction -in 'input image.tif' -out 'edge image.tif' float -filter touzi
```

For a real Unix installation, `retCommand=TRUE` also includes the
explicit environment. Windows previews contain an encoded PowerShell
command, preserving literal quotes and percent signs. A preview may
contain unfilled placeholders; actual execution checks required values
first.

## Discover applications and inspect one application

[`parseOTBAlgorithms()`](https://r-spatial.github.io/link2GI/reference/parseOTBAlgorithms.md)
returns a character vector of application names.
`otb_capabilities(algo, gili)` describes **one named application**; it
is not an application-listing function.
[`otb_args_spec()`](https://r-spatial.github.io/link2GI/reference/otb_api.md)
exposes the normalized metadata.

``` r
# Set LINK2GI_OTB_BIN to the bin directory of your OTB installation.
otb_bin <- Sys.getenv("LINK2GI_OTB_BIN")
if (nzchar(otb_bin)) {
  otb <- link2GI::linkOTB(bin_OTB = otb_bin)
  stopifnot(isTRUE(otb$exist))

  installations <- link2GI::findOTB(searchLocation = otb_bin)

  # Discovery returns application names; capabilities describe ONE application.
  applications <- link2GI::parseOTBAlgorithms(otb)
  print(grep("Edge|Dimensionality", applications, value = TRUE))
  caps <- link2GI::otb_capabilities("DimensionalityReduction", otb)
  spec <- link2GI::otb_args_spec("DimensionalityReduction", otb)
  print(spec[, c("key", "mandatory", "has_default", "active", "required")])

  required <- link2GI::otb_required("DimensionalityReduction", otb)
  required_with_output <- link2GI::otb_required_with_output("DimensionalityReduction", otb)
  optional <- link2GI::otb_optional("DimensionalityReduction", otb)
  print(required)
  print(required_with_output)
  overview <- link2GI::otb_show("EdgeExtraction", otb)
}
#> [1] "DimensionalityReduction"       "EdgeExtraction"
#> [3] "ImageDimensionalityReduction"  "TrainDimensionalityReduction"
#> [5] "VectorDimensionalityReduction"
#>                          key mandatory has_default active required
#> 1                         in      TRUE       FALSE   TRUE     TRUE
#> 2                        out     FALSE       FALSE   TRUE    FALSE
#> 3                    rescale     FALSE        TRUE   TRUE    FALSE
#> 4      rescale.minmax.outmin      TRUE        TRUE  FALSE    FALSE
#> 5      rescale.minmax.outmax      TRUE        TRUE  FALSE    FALSE
#> 6                     outinv     FALSE       FALSE   TRUE    FALSE
#> 7                     method      TRUE        TRUE   TRUE    FALSE
#> 8  method.pca.outeigenvalues     FALSE       FALSE   TRUE    FALSE
#> 9          method.pca.whiten     FALSE        TRUE   TRUE    FALSE
#> 10      method.napca.radiusx      TRUE        TRUE  FALSE    FALSE
#> 11      method.napca.radiusy      TRUE        TRUE  FALSE    FALSE
#> 12           method.ica.iter     FALSE        TRUE  FALSE    FALSE
#> 13             method.ica.mu     FALSE        TRUE  FALSE    FALSE
#> 14              method.ica.g      TRUE        TRUE  FALSE    FALSE
#> 15                    nbcomp     FALSE        TRUE   TRUE    FALSE
#> 16                 normalize      TRUE        TRUE   TRUE    FALSE
#> 17                 outmatrix     FALSE       FALSE   TRUE    FALSE
#> 18                        bv     FALSE       FALSE   TRUE    FALSE
#> 19                       ram     FALSE        TRUE   TRUE    FALSE
#> 20                  progress     FALSE        TRUE   TRUE    FALSE
#> 21                      help     FALSE       FALSE   TRUE    FALSE
#> [1] "in"
#> [1] "in"  "out"
#>
#> [OTB] EdgeExtraction
#> Help lines: 33
#> Parameters parsed: 9
#>
#>                   key        type mandatory has_pixel pixel_default has_default
#>                    in      string      TRUE     FALSE          <NA>       FALSE
#>                   out      string      TRUE      TRUE         float       FALSE
#>               channel       int32      TRUE     FALSE          <NA>        TRUE
#>                filter      string      TRUE     FALSE          <NA>        TRUE
#>  filter.touzi.xradius       int32      TRUE     FALSE          <NA>        TRUE
#>  filter.touzi.yradius       int32      TRUE     FALSE          <NA>        TRUE
#>                   ram       int32     FALSE     FALSE          <NA>        TRUE
#>              progress     boolean     FALSE     FALSE          <NA>        TRUE
#>                  help string list     FALSE     FALSE          <NA>       FALSE
#>   default                 class
#>      <NA>             mandatory
#>      <NA>             mandatory
#>         1             mandatory
#>  gradient             mandatory
#>         1             mandatory
#>         1             mandatory
#>       256 optional_with_default
#>     false optional_with_default
#>      <NA>              optional
#>                                                                                                                                          desc
#>                                                                                                                      Input Image  (mandatory)
#>  Feature Output Image  [pixel=uint8/uint16/int16/uint32/int32/float/double/cint16/cint32/cfloat/cdouble] (default value is float) (mandatory)
#>                                                                                             Selected Channel  (mandatory, default value is 1)
#>                                                                    Edge feature [gradient/sobel/touzi] (mandatory, default value is gradient)
#>                                                                                 X radius of the neighborhood  (mandatory, default value is 1)
#>                                                                                 Y radius of the neighborhood  (mandatory, default value is 1)
#>                                                                          Available RAM (MB)  (optional, off by default, default value is 256)
#>                                                                                                                               Report progress
#>                                                                             Display long help (empty list), or help for given parameters keys
#>       choices branch parent active required
#>                 <NA>   <NA>   TRUE     TRUE
#>                 <NA>   <NA>   TRUE     TRUE
#>                 <NA>   <NA>   TRUE    FALSE
#>  gradient....   <NA>   <NA>   TRUE    FALSE
#>                touzi filter  FALSE    FALSE
#>                touzi filter  FALSE    FALSE
#>                 <NA>   <NA>   TRUE    FALSE
#>                 <NA>   <NA>   TRUE    FALSE
#>                 <NA>   <NA>   TRUE    FALSE
```

The columns have distinct meanings:

| Column                        | Meaning                                                                               |
|:------------------------------|:--------------------------------------------------------------------------------------|
| `mandatory`                   | OTB declares the parameter mandatory, possibly within a choice branch.                |
| `has_default`                 | OTB supplies a value when the parameter is omitted.                                   |
| `active`                      | The parameter belongs to the default choice branch; `NA` means the branch is unknown. |
| `required`                    | The parameter is active, mandatory, and has no default.                               |
| `has_pixel` / `pixel_default` | The output accepts a pixel type such as `float`.                                      |

[`otb_required()`](https://r-spatial.github.io/link2GI/reference/otb_api.md)
lists values still needed for the default branch.
[`otb_required_with_output()`](https://r-spatial.github.io/link2GI/reference/otb_api.md)
additionally selects a recognized output key when available.
[`otb_show()`](https://r-spatial.github.io/link2GI/reference/otb_api.md)
prints the help/spec overview.

## PCA with four input bands

The example creates a small four-band raster and requests three
principal components. A single-band elevation image cannot demonstrate
this reduction. All outputs go into a temporary directory, including
filenames with spaces.

``` r
# Set LINK2GI_OTB_BIN to the bin directory of your OTB installation.
otb_bin <- Sys.getenv("LINK2GI_OTB_BIN")
if (nzchar(otb_bin)) {
  otb <- link2GI::linkOTB(bin_OTB = otb_bin)
  stopifnot(isTRUE(otb$exist))

  # PCA needs multiple input bands to produce three components.
  # Synthetic data keeps this example small and independent of downloads.
  set.seed(42)
  input <- terra::rast(nrows = 12, ncols = 12, nlyrs = 4)
  terra::values(input) <- matrix(stats::runif(12 * 12 * 4), ncol = 4)
  workdir <- tempfile("link2gi pca ")
  dir.create(workdir)
  infile <- file.path(workdir, "input image.tif")
  terra::writeRaster(input, infile)

  cmd <- link2GI::otb_build_cmd(
    "DimensionalityReduction", otb, include_optional = "defaults"
  )
  cmd[["in"]] <- infile
  cmd$method <- "pca"
  cmd$nbcomp <- 3
  cmd <- link2GI::otb_set_out(cmd, otb, path = file.path(workdir, "pca image.tif"))

  # Store the full command, including the Unix environment, for inspection.
  pca_command <- link2GI::runOTB(cmd, otb, retCommand = TRUE)
  pca_result <- link2GI::runOTB(cmd, otb, retRaster = TRUE)
  print(terra::nlyr(pca_result))

  # Re-running with retRaster=FALSE returns the output path instead.
  pca_paths <- link2GI::runOTB(cmd, otb, retRaster = FALSE)
  print(basename(pca_paths))
}
#> [1] 3
#> [1] "pca image.tif"
```

`include_optional="none"` retains active mandatory placeholders.
`"defaults"` fills available defaults; `"all_na"` adds active optional
placeholders.
[`otb_set_out()`](https://r-spatial.github.io/link2GI/reference/otb_api.md)
stores a pixel-typed output as `c(path, pixel_type)`. Consequently, use
`cmd$out[1]` when you need just the filename.

`runOTB(..., retRaster=TRUE)` returns the first detectable raster output
as a
[`terra::SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html).
With `retRaster=FALSE`, it returns output paths. Applications without
detectable output paths return an invisible status code. A nonzero
process exit raises `link2gi_process_error` with `status`, `stdout`,
`stderr`, and `command`. `quiet=FALSE` prints captured diagnostics after
completion.

## Editing a choice after building a template

The command keeps its specification in attributes. Before execution, the
runner recomputes active branches from edited selectors such as
`method`, `filter`, or `rescale`. Unchanged automatic defaults from
inactive branches are omitted. Explicitly changed inactive values cause
an error. Add the newly selected branch’s required values according to
the spec rather than reusing another branch’s parameters.

## Legacy commands

[`parseOTBFunction()`](https://r-spatial.github.io/link2GI/reference/parseOTBFunction.md)
is a compatibility interface using the same parser and validation as the
newer helpers. It retains `"mandatory"` placeholders and a list-valued
`$help`. Fill the placeholders before execution; the runner never
serializes the help metadata.
[`parseOTBAlgorithms()`](https://r-spatial.github.io/link2GI/reference/parseOTBAlgorithms.md)
remains the supported application-listing function and has no
replacement in
[`otb_capabilities()`](https://r-spatial.github.io/link2GI/reference/otb_api.md).

``` r
# Set LINK2GI_OTB_BIN to the bin directory of your OTB installation.
otb_bin <- Sys.getenv("LINK2GI_OTB_BIN")
if (nzchar(otb_bin)) {
  otb <- link2GI::linkOTB(bin_OTB = otb_bin)
  stopifnot(isTRUE(otb$exist))
  cmd <- link2GI::parseOTBFunction("EdgeExtraction", otb)

  # $help remains available for inspection and is not passed to the CLI.
  print(names(cmd$help))
  cmd[["in"]] <- system.file("ex/elev.tif", package = "terra")
  cmd$filter <- "touzi"
  cmd$channel <- 1
  cmd <- link2GI::otb_set_out(
    cmd, otb, path = tempfile("legacy edge ", fileext = ".tif")
  )
  edge_result <- link2GI::runOTB(cmd, otb)
  print(terra::nlyr(edge_result))

  # The isolated runner returns paths, rather than a raster object.
  edge_paths <- link2GI::runOTB_isolated(cmd, otb)
  print(file.exists(edge_paths))
}
#> [1] "in"                   "out"                  "channel"
#> [4] "filter"               "filter.touzi.xradius" "filter.touzi.yradius"
#> [7] "ram"                  "progress"             "help"
#> [1] 1
#> [1] TRUE
```

On Linux/macOS,
[`runOTB_isolated()`](https://r-spatial.github.io/link2GI/reference/runOTB_isolated.md)
uses the same process environment as
[`runOTB()`](https://r-spatial.github.io/link2GI/reference/runOTB.md)
and returns output paths. The example verifies the resulting files
instead of trying to plot a status code.

OTB keys may begin with a digit. For example, the `2wgs84` key in
`HomologousPointsExtraction` is accessed as `cmd[["2wgs84"]]`. The
parser and command validator use the same key grammar. The optional
schema integration test checks templates for every application found in
the configured installation.
