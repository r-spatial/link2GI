# Search for OTB installations on Windows

Find native OTB launchers in a bounded directory traversal. Environment
scripts otbenv.ps1 and otbenv.bat are detected in the root or bin
directory. The native launcher is retained even when only
application-specific wrappers are present.

## Usage

``` r
searchOTBW(searchLocation = NULL, DL = NULL, maxdepth = 8L, quiet = FALSE)
```

## Arguments

- searchLocation:

  Optional character vector of roots. NULL uses configured, user-program
  and conventional installation locations, as in findOTB().

- DL:

  Deprecated alias, used when searchLocation is NULL.

- maxdepth:

  Maximum directory depth, enforced before descending.

- quiet:

  Suppress search messages.

## Value

Installation table, including an empty table if nothing is found.

## Examples

``` r
otb_bin <- Sys.getenv("LINK2GI_OTB_BIN")
if (.Platform$OS.type == "windows" && nzchar(otb_bin)) {
  searchOTBW(searchLocation = otb_bin, quiet = TRUE)
}
```
