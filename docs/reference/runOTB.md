# Run an OTB application

Executes an Orfeo ToolBox application via the launcher/wrapper described
by `gili` (typically returned by
[`linkOTB()`](https://r-spatial.github.io/link2GI/reference/linkOTB.md)).
This wrapper is non-invasive: it does not permanently modify PATH or the
user environment.

## Usage

``` r
runOTB(
  otbCmdList,
  gili = NULL,
  retRaster = TRUE,
  retCommand = FALSE,
  quiet = TRUE
)
```

## Arguments

- otbCmdList:

  List. OTB command list. The first element must be the algorithm name;
  remaining named elements are parameter keys/values.

- gili:

  List. OTB installation descriptor as returned by
  [`linkOTB()`](https://r-spatial.github.io/link2GI/reference/linkOTB.md).
  If `NULL`,
  [`linkOTB()`](https://r-spatial.github.io/link2GI/reference/linkOTB.md)
  is called.

- retRaster:

  Logical. If `TRUE`, return a
  [`terra::SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
  for the primary raster output (when detectable). If `FALSE`, return
  the output path(s). When no output is detectable, return an invisible
  status code. On Windows, both runners use the same child-process
  environment and native argument handling. runOTB_isolated()
  additionally requires an environment script. Command previews use an
  encoded PowerShell payload to preserve literal arguments, including
  quotes and percent signs.

- retCommand:

  Logical. If `TRUE`, do not execute; return the exact CLI command
  string that would be run, including the explicit Unix environment.
  Missing required placeholders are permitted in previews.

- quiet:

  Logical. If `TRUE`, suppress console output from OTB (best-effort).

## Value

Depending on `retCommand` / `retRaster`, returns either a command
string, a
[`terra::SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html),
or a character vector/status describing the produced output.

## Details

The command is provided as a list in "link2GI style":

- `otbCmdList[[1]]` is the application name (e.g.,
  `"DimensionalityReduction"`)

- named elements are OTB parameter keys (without leading `-`)

Parameter values can be:

- character/numeric values (converted to character), including vectors
  for lists

- logical values (serialized as `true` or `false`)

- `NA` / `NA_character_` to omit the parameter

- for pixel-typed outputs: a character vector of length 2
  `c("<path>", "<pixel_type>")` (e.g. `c("out.tif","float")`)

Templates from
[`otb_build_cmd()`](https://r-spatial.github.io/link2GI/reference/otb_api.md)
carry a parameter spec in attributes. Required values, choices, types
and active branches are checked before execution. Legacy list-valued
`$help` is metadata and is never passed to OTB; unfilled legacy
`"mandatory"` markers cause an error. Plain lists remain supported and
receive structural validation; OTB validates their application-specific
parameters.

Nonzero exit status raises a `link2gi_process_error` containing
`status`, `stdout`, `stderr` and `command`. Output files are checked
after successful execution. Console output requested with `quiet=FALSE`
is printed after the process finishes.

## Examples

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
