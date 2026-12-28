# Locate Orfeo ToolBox installations

Search without changing the environment. The default roots include
LINK2GI_OTB_BIN, OTB_INSTALL_DIR, a launcher found on PATH, user apps
and conventional system directories. linkOTB() uses the same defaults.
Traversal is portable to Linux, macOS and Windows and is bounded to
eight directory levels. Explicit bin or root paths avoid a broad search.

## Usage

``` r
findOTB(searchLocation = NULL, quiet = TRUE)
```

## Arguments

- searchLocation:

  Optional character vector of search roots.

- quiet:

  Suppress search messages.

## Value

Installation table with binDir, baseDir, otbCmd, envScript, launcher,
installation_type and version, or FALSE on Unix when no installation is
found.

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
```
