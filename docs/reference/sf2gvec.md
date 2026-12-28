# Import a vector object into GRASS

Converts the input to sf, links the GRASS location, and imports the
vector. File names are separate from GRASS map names. Case is preserved;
characters outside letters, digits and underscores become underscores,
and names starting with another character receive a v\_ prefix. The same
mapping is used by gvec2sf().

## Usage

``` r
sf2gvec(x, epsg = NULL, obj_name, gisdbase, location, gisdbase_exist = FALSE)
```

## Arguments

- x:

  An sf, sfc or convertible sp vector object.

- epsg:

  Optional EPSG identifier; inferred from x when omitted.

- obj_name:

  GRASS vector map name, normalized as described above.

- gisdbase:

  GRASS database directory; NULL uses the temporary directory.

- location:

  GRASS location name.

- gisdbase_exist:

  Link an existing location when TRUE; otherwise initialize one.

## Value

Invisibly, the imported GRASS map name. Import failures are propagated.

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
