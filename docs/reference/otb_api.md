# Orfeo ToolBox (OTB) helpers: introspection and command construction

Public helpers to introspect OTB applications (by parsing `-help`
output) and to build/modify command lists consumable by
[`runOTB()`](https://r-spatial.github.io/link2GI/reference/runOTB.md).

Calls the OTB application with `-help` and parses the `Parameters:`
block into a parameter table.

Normalizes the parsed parameter table (from `otb_capabilities()`) into a
stable schema used for command building.

Convenience accessor based on `otb_args_spec()`.

Like `otb_required()`, but can ensure that a best-effort output key is
included.

Convenience accessor based on `otb_args_spec()`. Returns a named list of
optional parameters with `NA_character_` placeholders or default values.

Creates a command list suitable for
[`runOTB()`](https://r-spatial.github.io/link2GI/reference/runOTB.md),
with mandatory parameters in active choice branches present as
`NA_character_` placeholders. In `"defaults"` mode, mandatory parameters
with defaults use those defaults and optional parameters are included
only when they have defaults. `"all_na"` includes every active optional
parameter as a placeholder. The list carries an `otb_spec` attribute
used by
[`runOTB()`](https://r-spatial.github.io/link2GI/reference/runOTB.md) to
validate values and re-evaluate choice branches after edits.

Prints a compact overview (help line count, parameter count) and the
full normalized parameter spec table.

Updates `cmd[[key]]` to a normalized output path. If the parameter is
pixel-typed (`[pixel]` in OTB help), the value is set as
`c(path, pixel_type)`.

## Usage

``` r
otb_capabilities(algo, gili = NULL, include_param_help = FALSE)

otb_args_spec(algo, gili = NULL)

otb_required(algo, gili = NULL)

otb_required_with_output(algo, gili = NULL, enforce_output = TRUE)

otb_optional(algo, gili = NULL, with_defaults = TRUE)

otb_build_cmd(
  algo,
  gili = NULL,
  include_optional = c("none", "defaults", "all_na"),
  require_output = TRUE
)

otb_show(algo, gili = NULL)

otb_set_out(
  cmd,
  gili = NULL,
  key = "out",
  path,
  pixel_type = NULL,
  overwrite = TRUE,
  create_dir = TRUE
)
```

## Arguments

- algo:

  Character scalar. OTB application name.

- gili:

  Optional list from
  [`linkOTB()`](https://r-spatial.github.io/link2GI/reference/linkOTB.md).
  If `NULL`,
  [`linkOTB()`](https://r-spatial.github.io/link2GI/reference/linkOTB.md)
  is called.

- include_param_help:

  Logical. If `TRUE`, additionally queries `-help <param>` for each
  parameter and returns these blocks as a named list.

- enforce_output:

  Logical. If `TRUE`, attempts to add an output key from a small set of
  common output parameter names (e.g. `"out"`, `"io.out"`).

- with_defaults:

  Logical. If `TRUE`, populate optional parameters with their default
  where available; otherwise use `NA_character_`.

- include_optional:

  One of `"none"`, `"defaults"`, `"all_na"`.

- require_output:

  Logical. If `TRUE`, ensures that a best-effort output key placeholder
  exists if the application exposes one of the common output keys.

- cmd:

  Command list as produced by `otb_build_cmd()`.

- key:

  Character scalar. Output parameter key to set (default `"out"`).

- path:

  Character scalar. Output file path.

- pixel_type:

  Optional character scalar pixel type (e.g. `"float"`). Only used if
  the output parameter is pixel-typed; if `NULL`, uses the pixel default
  from spec or `"float"` as fallback.

- overwrite:

  Logical. If `FALSE`, error if the file already exists.

- create_dir:

  Logical. If `TRUE`, create the output directory if missing.

## Value

A list with components:

- `text`: character vector of help lines.

- `params`: data.frame parsed from the `Parameters:` block.

- `param_help`: `NULL` or named list of character vectors (per-parameter
  help).

A data.frame with (at least) the columns: `key`, `type`, `mandatory`,
`has_pixel`, `pixel_default`, `has_default`, `default`, `class`, `desc`,
`choices`, `parent`, `branch`, `active`, `required`. `mandatory` records
OTB's declaration; `required` identifies active parameters without
defaults. `active` reflects the default choices and can be `NA` if a
parent choice is unknown.

Character vector of active mandatory keys without defaults.

Character vector of required parameter keys (including output if
enforced).

Named list of optional parameters.

A command list with `cmd[[1]] == algo` and named entries for parameters.

Invisibly returns a list with components `caps` and `spec`.

The modified command list.

## Details

The functions in this family are **non-invasive**: they do not mutate
`PATH` or global environment variables. They rely on a valid OTB
descriptor as returned by
[`linkOTB()`](https://r-spatial.github.io/link2GI/reference/linkOTB.md).
Examples run when `LINK2GI_OTB_BIN` is configured. Windows help queries
use PowerShell and the detected OTB environment script in a child
process. On Linux/macOS the implementation expects a working launcher
(`gili$launcher`) and uses an explicit environment map internally.

The common command representation is a list where:

- `cmd[[1]]` is the application name (character scalar), e.g.
  `"DimensionalityReduction"`.

- subsequent named entries represent CLI parameters **without** a
  leading dash, e.g. `cmd[["in"]]`, `cmd[["out"]]`, `cmd[["method"]]`.
  Keys may start with a digit, as in `cmd[["2wgs84"]]` for
  HomologousPointsExtraction.

- values are character scalars, `NA_character_` (placeholder), or for
  pixel-typed output parameters a character vector
  `c(path, pixel_type)`.

- templates carry their parameter spec and automatic defaults in
  attributes; these attributes are never passed to the CLI. A legacy
  list-valued `$help` is also treated as metadata, while
  character-valued `help` remains a CLI key.

The spec distinguishes OTB's `mandatory` declaration, `has_default`, and
`required` (active mandatory parameters without defaults). Choice
branches are inferred from selector keys and enumerated choices in help.
Unknown branches are omitted from templates. At execution, active
branches are recomputed from edited selector values. Unchanged automatic
defaults in inactive branches are discarded; explicitly changed inactive
parameters cause an error.

This function performs basic checks on directory existence and overwrite
policy.

## Introspection

- `otb_capabilities()` returns the raw help text and a parsed parameter
  table.

- `otb_args_spec()` normalizes the parsed table into a stable schema
  used by the helper functions below.

## Command helpers

- `otb_required()`, `otb_required_with_output()`, `otb_optional()`

- `otb_build_cmd()` creates a template command list using the spec.

- `otb_set_out()` sets/validates an output parameter path (optionally
  pixel-typed).

- `otb_show()` prints a compact overview for interactive use.

## See also

[`linkOTB()`](https://r-spatial.github.io/link2GI/reference/linkOTB.md),
[`runOTB()`](https://r-spatial.github.io/link2GI/reference/runOTB.md),
[`runOTB_isolated()`](https://r-spatial.github.io/link2GI/reference/runOTB_isolated.md)

## Examples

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
