# Assemble args from a skeleton and a named list

Assemble args from a skeleton and a named list

## Usage

``` r
gdal_build_args(skel, opts = list(), positional = character())
```

## Arguments

- skel:

  Result of gdal_skeleton().

- opts:

  Named list. Names map to flags without leading dash, e.g.
  list(t_srs="EPSG:25832").

- positional:

  Character. Additional positional args (e.g. input/output files).

## Value

Character vector of CLI args.

## Examples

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
