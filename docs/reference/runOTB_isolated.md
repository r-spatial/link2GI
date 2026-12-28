# Execute an OTB application in an isolated OTB environment (mainly Windows)

- Windows: dot-sources `otbenv.ps1` (preferred) or calls `otbenv.bat`,
  then runs `otbcli` within the same shell session.

- Linux/macOS: delegates to
  [`runOTB()`](https://r-spatial.github.io/link2GI/reference/runOTB.md)
  (launcher + explicit env already used).

## Usage

``` r
runOTB_isolated(otbCmdList, gili = NULL, retCommand = FALSE, quiet = TRUE)
```

## Arguments

- otbCmdList:

  Non-empty list. `otbCmdList[[1]]` is the OTB application name. Named
  entries are parameter keys without leading dashes.

- gili:

  Optional list from
  [`linkOTB()`](https://r-spatial.github.io/link2GI/reference/linkOTB.md).
  If `NULL`,
  [`linkOTB()`](https://r-spatial.github.io/link2GI/reference/linkOTB.md)
  is called.

- retCommand:

  Logical. If `TRUE`, returns the exact shell command that would be
  executed instead of running it.

- quiet:

  Logical. If `TRUE`, suppresses stdout/stderr (best-effort).

## Value

If `retCommand=TRUE`, a character scalar command line. Otherwise output
paths, or an invisible status code when no output is detectable. Process
failures raise a `link2gi_process_error` as in
[`runOTB()`](https://r-spatial.github.io/link2GI/reference/runOTB.md).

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
