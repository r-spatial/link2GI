# Export a GRASS vector map as an sf object

Uses the same map-name normalization as sf2gvec(). Export failures are
propagated with their diagnostics.

## Usage

``` r
gvec2sf(x, obj_name, gisdbase, location, gisdbase_exist = TRUE)
```

## Arguments

- x:

  Spatial reference object used when a new location must be created.

- obj_name:

  GRASS map name, using the same value as for sf2gvec().

- gisdbase:

  GRASS database directory; NULL uses the temporary directory.

- location:

  GRASS location name.

- gisdbase_exist:

  Link an existing location when TRUE.

## Value

An sf object containing the exported vector data.

## Examples

``` r
# Set LINK2GI_RUN_GRASS_EXAMPLES=true to run against an installed GRASS/rgrass.
vector_points <- sf::st_sf(
  value = c(1, 2),
  geometry = sf::st_sfc(sf::st_point(c(4000000, 3000000)),
                        sf::st_point(c(4000100, 3000100)), crs = 3035)
)
vector_map <- "Zensus_Bevoelkerung_100m"
vector_result <- NULL
if (identical(Sys.getenv("LINK2GI_RUN_GRASS_EXAMPLES"), "true") &&
    requireNamespace("rgrass", quietly = TRUE)) {
  grass_workdir <- tempfile("grass vector ")
  dir.create(grass_workdir)
  imported_map <- link2GI::sf2gvec(
    vector_points, obj_name = vector_map, gisdbase = grass_workdir,
    location = "vector_example"
  )
  stopifnot(identical(imported_map, vector_map))
  vector_result <- link2GI::gvec2sf(
    vector_points, obj_name = vector_map, gisdbase = grass_workdir,
    location = "vector_example", gisdbase_exist = TRUE
  )
  stopifnot(inherits(vector_result, "sf"), nrow(vector_result) == nrow(vector_points))
}
#> Projection information updated
```
