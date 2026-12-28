# Locate and describe Orfeo ToolBox (OTB) API bindings

Public wrapper that dispatches to OS-specific implementations. No PATH
mutation, no environment setup here.

Dispatcher that selects the platform-specific OTB locator. This function
is non-invasive: it does NOT modify PATH or ENV.

## Usage

``` r
linkOTB(
  bin_OTB = NULL,
  root_OTB = NULL,
  type_OTB = NULL,
  searchLocation = NULL,
  ver_select = FALSE,
  quiet = TRUE,
  returnPaths = TRUE
)

linkOTB(
  bin_OTB = NULL,
  root_OTB = NULL,
  type_OTB = NULL,
  searchLocation = NULL,
  ver_select = FALSE,
  quiet = TRUE,
  returnPaths = TRUE
)
```

## Arguments

- bin_OTB:

  Optional. Path to the OTB `bin/` directory.

- root_OTB:

  Optional OTB root. If bin_OTB is omitted, its bin subdirectory is
  used.

- type_OTB:

  Optional installation type filter (if available from discovery).

- searchLocation:

  Search roots for autodetection. `NULL` uses the same bounded roots as
  [`findOTB()`](https://r-spatial.github.io/link2GI/reference/findOTB.md).

- ver_select:

  `FALSE` selects the newest numeric version (ties use lexical path
  order); `TRUE` prompts in interactive sessions; a positive integer
  selects a table row.

- quiet:

  Logical. If FALSE, print selection tables and messages.

- returnPaths:

  Logical. If TRUE, return the gili descriptor.

## Value

A descriptor with launcher, environment script, path aliases,
selected_version and the installations table. A nonmatching type filter
returns exist=FALSE.

## Examples

``` r
otb_bin <- Sys.getenv("LINK2GI_OTB_BIN")
if (nzchar(otb_bin)) {
  otb <- linkOTB(bin_OTB = otb_bin)
  stopifnot(isTRUE(otb$exist))
}
```
