# Retrieve the argument list from an OTB application

Legacy convenience wrapper that returns a list containing:

- first element: algo name

- named entries: parameter defaults (if any) and "mandatory" markers

- `$help`: per-parameter help text (if available)

## Usage

``` r
parseOTBFunction(algo = NULL, gili = NULL)
```

## Arguments

- algo:

  Character. OTB application name (see
  [`parseOTBAlgorithms()`](https://r-spatial.github.io/link2GI/reference/parseOTBAlgorithms.md)).

- gili:

  Optional list returned by
  [`linkOTB()`](https://r-spatial.github.io/link2GI/reference/linkOTB.md).
  If `NULL`,
  [`linkOTB()`](https://r-spatial.github.io/link2GI/reference/linkOTB.md)
  is called.

## Value

List (legacy format).

## Details

Under the hood this uses the NEW Self-describing API:
[`otb_capabilities()`](https://r-spatial.github.io/link2GI/reference/otb_api.md)
and
[`otb_args_spec()`](https://r-spatial.github.io/link2GI/reference/otb_api.md).

## Examples

``` r
# Set LINK2GI_OTB_BIN to the bin directory of your OTB installation.
otb_bin <- Sys.getenv("LINK2GI_OTB_BIN")
if (nzchar(otb_bin) && .Platform$OS.type != "windows") {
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
