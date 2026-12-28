# Basic usage of link2GI

## Brute force search

Automatic searching and finding of installed GIS software binaries is
done by the `find` functions. Depending on your operating system and the
number of installed versions you will get a data frame with the binary
and module folders.

``` r
# find all SAGA GIS installations at the default search location
require(link2GI)
saga <- link2GI::findSAGA()
saga
```

Same with `GRASS` and `OTB`

``` r
require(link2GI)
if (Sys.info()["sysname"] == "Windows") {
grass <- link2GI::findGRASS(searchLocation = "C:/")
otb <- link2GI::findOTB(searchLocation = "C:/")
} else {
grass <- link2GI::findGRASS(searchLocation = "/usr/bin",quiet = FALSE)
otb <- link2GI::findOTB(searchLocation = "~/apps/", quiet = FALSE)
}
grass
otb
```

The \`find’ functions provide an overview of the installed software.
These functions do not create links or change settings.

## Setting up project structures

If you are just calling link2GI on the fly, i.e. for a single temporary
operation, there is no need to set up folders and project structures. If
you are working on a more complex project, it might be helpful to have a
fixed structure. The same goes for existing `GRASS` projects that need
to be in specific mapsets and locations.

A simple (you can call it dirty) approach is the `initProj` function,
which creates folder structures (if not existing) and sets global
variables (if desired) containing the paths as strings.

``` r
require(link2GI)
dirs <- link2GI::initProj(
  root_folder    = tempdir(),
  standard_setup = "baseSpatial"
)

dirs <- link2GI::setupProj(
  root_folder = getwd(),
  folders     = c("data/level0", "data/level1", "output", "run"),
  code_subfolder = c("src", "src/functions")
)

dirs
```

## linkSAGA - Find and set up ‘SAGA’ API bindings

In the past it was quite tedious to link the correct `SAGA GIS` version.
Since version 1.x.x of `RSAGA` things are much better. The new
`RSAGA::rsaga.env()` function is to get the first `RSAGA` version in the
search path. It is also possible to pass the version number as shown
below. Storing the result in appropriate variables will even allow you
to easily switch between different `SAGA GIS` installations.

``` r
require(link2GI)
# find all SAGA GIS installations and take the first one
saga1 <- link2GI::linkSAGA()
saga1
```

## Find and set up GRASS 7/8 API bindings

### Important note: GRASS runtime environment

GRASS GIS relies on a correctly initialized **runtime environment**
(PATH, GISBASE, PROJ, GDAL, Python bindings).

R (or RStudio) must be started from an environment where these variables
are already set. Otherwise, `rgrass` and GRASS command-line calls may
fail.

#### Windows (OSGeo4W)

If GRASS is installed via **OSGeo4W**, R or RStudio **must be started
from the OSGeo4W Shell**.

OSGeo4W initializes required variables such as `OSGEO4W_ROOT`, `PATH`,
`PROJ_LIB`, and `GDAL_DATA`.

#### Linux

On Linux, GRASS environment variables are usually set by system startup
scripts or shell profiles.

If GRASS was installed manually, via custom builds, containers, or
non-standard locations, R must be started from the same shell session
where GRASS is available (e.g. after `grass --text` or sourcing GRASS
startup scripts).

#### macOS

When using Homebrew or standalone GRASS installations, R must be started
from a shell that has GRASS on the PATH. GUI launches may miss required
environment variables.

### `linkGRASS`

`linkGRASS` initializes the session environment and system paths for
easy access to `GRASS GIS 7.x./8.x`. The correct setting of spatial and
projection parameters is done automatically either by using an existing
and valid `raster` or `terra`, `sp` or `sf` object or manually by
providing a list of minimum required parameters. These properties are
used to initialize either a temporary or a permanent `rgrass`
environment, including the correct `GRASS 7/8` database structure. If
you do not specify any of the above, `linkGRASS` will create an
EPSG:4326 worldwide site.

The most time consuming part on Windows systems is the search process.
This can easily take 10 minutes or more. To speed up this process, you
can also provide a correct parameter set. The best way to do this is to
call `findGRASS` manually. Then call `linkGRASS` with the returned
version arguments of your choice.

The `linkGRASS` function tries to find all valid `GRASS GIS` binaries by
analyzing the `GRASS GIS` startup script files. After identifying the
`GRASS GIS` binaries, all necessary system variables and settings are
generated and passed to a temporary `R` environment.

If you have more than one valid installation and run `linkGRASS` with
the arguments `select_ver = TRUE`, you will be asked to select one.

#### Standard full search usage

The most common use of `GRASS` is for a single call or algorithm. The
user is not interested in setting all the parameters.
`linkGRASS`/`findGRASS` does an automatic search and finds all the
`GRASS` binaries using the georeferenced-dataset object for spatial
referencing and other necessary settings. **NOTE:** This is the highly
recommended linking procedure for all on-the-fly invocations of `GRASS`.
Please also note that if more than one `GRASS` installation is found,
the one with the highest version number is automatically selected.

Take a look at the following examples, which show a typical call for the
well-known `sp` and `sf` vector data objects.

Starting with `sp`.

``` r
# get meuse data as sp object and link it temporary to GRASS
require(link2GI)
require(sf)
require(sp)
crs = 28992
# get data
data(meuse)
meuse_sf = st_as_sf(meuse, coords = c("x", "y"), crs = crs, agr = "constant")

# Automatic search and find of GRASS binaries
# using the meuse sp data object for spatial referencing
# This is the highly recommended linking procedure for on the fly jobs
# NOTE: if more than one GRASS installation is found the highest version will be selected

link2GI::linkGRASS(meuse_sf,epsg = crs,quiet = FALSE)
```

Now do the same with `sf` based data.

``` r
 require(link2GI)
 require(sf)

 # get  data
 nc <- st_read(system.file("shape/nc.shp", package="sf"))
terra::crs(nc)
 # Automatic search and find of GRASS binaries
 # using the nc sf data object for spatial referencing
 # This is the highly recommended linking procedure for on the fly jobs
 # NOTE: if more than one GRASS installation is found the highest version will be selected

 grass<-linkGRASS(nc,returnPaths = TRUE)
```

The second most common situation is to use an existing `GRASS` site and
project, either with existing data sets or manually provided parameters.

``` r
 require(link2GI)
 require(sf)

 # proj folders
 root_folder<-tempdir()
 paths<-link2GI::createFolders(root_folder = root_folder,
                          folders = c("project1/"))

 # get  data
 nc <- st_read(system.file("shape/nc.shp", package="sf"))

 # CREATE and link to a permanent GRASS folder at "root_folder", location named "project1"
 linkGRASS(nc, gisdbase = root_folder, location = "project1", quiet = FALSE)

 # ONLY LINK to a permanent GRASS folder at "root_folder", location named "project1"
 linkGRASS(gisdbase = root_folder, location = "project1", gisdbase_exist = TRUE, quiet = FALSE )


 # setting up GRASS manually with spatial parameters of the nc data
 epsg = 28992
 proj4_string <- sp::CRS(paste0("+init=epsg:",epsg))

 linkGRASS(spatial_params = c(178605,329714,181390,333611,proj4_string@projargs),epsg=epsg,quiet = FALSE)

 # creating a GRASS gisdbase manually with spatial parameters of the nc data
 # additionally using a peramanent directory "root_folder" and the location "nc_spatial_params "
 epsg = 4267
 proj4_string <- sp::CRS(paste0("+init=epsg:",epsg))@projargs
 linkGRASS(gisdbase = root_folder,
            location = "nc_spatial_params",
            spatial_params = c(-84.32385, 33.88199,-75.45698,36.58965,proj4_string),epsg = epsg)
```

#### Typical for specified search paths and OS

The full disk search can be tedious, especially on Windows it can easily
take 10 minutes or more. So it is helpful to specify a search path to
narrow down the search. To search for `GRASS` installations in the home
directory, you can use the following command.

**Manual Linking Linux**

``` r
# Link the GRASS installation and define the search location
 linkGRASS(nc, search_path = "/usr/bin")
```

If you already did a full search and kow your installation fo example
using the command `findGRASS` you can use the result directly for
linking.

``` r
findGRASS()
```

         instDir version installation_type
    1 /usr/lib/grass83   8.3.2             grass

``` r
linkGRASS(nc,c("/usr/lib/grass83","8.3.2","grass"),epsg = 4267, quiet = FALSE)
```

**Manual Linking Windows**

``` r
# Link the GRASS installation and define the search location
 linkGRASS(nc, search_path = "C:", quiet = FALSE)
```

If you already did a full search and kow your installation fo example
using the command `findGRASS` you can use the result directly for
linking.

``` r
findGRASS()
```

         instDir version installation_type
    1                                   C:/OSGeo4W   8.4.1           osgeo4w

``` r
linkGRASS(nc,c("C:/OSGeo4W","8.4.1","osgeo4w"),epsg = 4267, quiet = FALSE)
```

#### Specific examples

Finally, some more specific examples related to interactive selection or
OS-specific settings.

##### Manual version selection

Manually select the `GRASS` installation and use the meuse `sf` object
for spatial referencing. If you only have one installation it is
directly selected.

``` r
linkGRASS(nc, ver_select = TRUE)
```

##### Creating a permanent gisdbase folder

Create and link a permanent `GRASS` gisdbase (folder structure) in
“~/temp3” with the default mapset “PERMANENT”” and the location
“project1”. Use the `sf` object for all spatial attributes.

``` r
linkGRASS(x = nc,
                     gisdbase = "~/temp3",
                     location = "project1")
```

##### Using a permanent gisdbase folder

Link to the permanent `GRASS` gisdbase (folder structure) in “~/temp3”
with the default mapset “PERMANENT” and the location named “project1”.
Use the formerly referencend nc `sf` object parameter for all spatial
attributes.

``` r
linkGRASS(gisdbase = "~/temp3", location = "project1",
                     gisdbase_exist = TRUE)
```

##### Manual Setup of the spatial attributes

Setting up `GRASS` manually with spatial parameters of the meuse data

``` r
 linkGRASS(spatial_params = c(178605,329714,181390,333611,
                              "+proj=sterea +lat_0=52.15616055555555
                               +lon_0=5.38763888888889 +k=0.9999079
                               +x_0=155000 +y_0=463000 +no_defs
                               +a=6377397.155 +rf=299.1528128
                               +towgs84=565.4171,50.3319,465.5524,
                                -0.398957,0.343988,-1.8774,4.0725
                               +to_meter=1"),epsg = 28992)
```

## A typical use case for the Orfeo Toolbox wrapper

Set `LINK2GI_OTB_BIN` to the bin directory of your OTB installation. The
following examples run when that variable is set. Windows uses
PowerShell and the detected OTB environment script for the same parser
and command interface.

The first script lists application names with
[`parseOTBAlgorithms()`](https://r-spatial.github.io/link2GI/reference/parseOTBAlgorithms.md),
then passes one explicit application name to
[`otb_capabilities()`](https://r-spatial.github.io/link2GI/reference/otb_api.md).
A capabilities call cannot replace application discovery.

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
```

    ## [1] "DimensionalityReduction"       "EdgeExtraction"
    ## [3] "ImageDimensionalityReduction"  "TrainDimensionalityReduction"
    ## [5] "VectorDimensionalityReduction"
    ##                          key mandatory has_default active required
    ## 1                         in      TRUE       FALSE   TRUE     TRUE
    ## 2                        out     FALSE       FALSE   TRUE    FALSE
    ## 3                    rescale     FALSE        TRUE   TRUE    FALSE
    ## 4      rescale.minmax.outmin      TRUE        TRUE  FALSE    FALSE
    ## 5      rescale.minmax.outmax      TRUE        TRUE  FALSE    FALSE
    ## 6                     outinv     FALSE       FALSE   TRUE    FALSE
    ## 7                     method      TRUE        TRUE   TRUE    FALSE
    ## 8  method.pca.outeigenvalues     FALSE       FALSE   TRUE    FALSE
    ## 9          method.pca.whiten     FALSE        TRUE   TRUE    FALSE
    ## 10      method.napca.radiusx      TRUE        TRUE  FALSE    FALSE
    ## 11      method.napca.radiusy      TRUE        TRUE  FALSE    FALSE
    ## 12           method.ica.iter     FALSE        TRUE  FALSE    FALSE
    ## 13             method.ica.mu     FALSE        TRUE  FALSE    FALSE
    ## 14              method.ica.g      TRUE        TRUE  FALSE    FALSE
    ## 15                    nbcomp     FALSE        TRUE   TRUE    FALSE
    ## 16                 normalize      TRUE        TRUE   TRUE    FALSE
    ## 17                 outmatrix     FALSE       FALSE   TRUE    FALSE
    ## 18                        bv     FALSE       FALSE   TRUE    FALSE
    ## 19                       ram     FALSE        TRUE   TRUE    FALSE
    ## 20                  progress     FALSE        TRUE   TRUE    FALSE
    ## 21                      help     FALSE       FALSE   TRUE    FALSE
    ## [1] "in"
    ## [1] "in"  "out"
    ##
    ## [OTB] EdgeExtraction
    ## Help lines: 33
    ## Parameters parsed: 9
    ##
    ##                   key        type mandatory has_pixel pixel_default has_default
    ##                    in      string      TRUE     FALSE          <NA>       FALSE
    ##                   out      string      TRUE      TRUE         float       FALSE
    ##               channel       int32      TRUE     FALSE          <NA>        TRUE
    ##                filter      string      TRUE     FALSE          <NA>        TRUE
    ##  filter.touzi.xradius       int32      TRUE     FALSE          <NA>        TRUE
    ##  filter.touzi.yradius       int32      TRUE     FALSE          <NA>        TRUE
    ##                   ram       int32     FALSE     FALSE          <NA>        TRUE
    ##              progress     boolean     FALSE     FALSE          <NA>        TRUE
    ##                  help string list     FALSE     FALSE          <NA>       FALSE
    ##   default                 class
    ##      <NA>             mandatory
    ##      <NA>             mandatory
    ##         1             mandatory
    ##  gradient             mandatory
    ##         1             mandatory
    ##         1             mandatory
    ##       256 optional_with_default
    ##     false optional_with_default
    ##      <NA>              optional
    ##                                                                                                                                          desc
    ##                                                                                                                      Input Image  (mandatory)
    ##  Feature Output Image  [pixel=uint8/uint16/int16/uint32/int32/float/double/cint16/cint32/cfloat/cdouble] (default value is float) (mandatory)
    ##                                                                                             Selected Channel  (mandatory, default value is 1)
    ##                                                                    Edge feature [gradient/sobel/touzi] (mandatory, default value is gradient)
    ##                                                                                 X radius of the neighborhood  (mandatory, default value is 1)
    ##                                                                                 Y radius of the neighborhood  (mandatory, default value is 1)
    ##                                                                          Available RAM (MB)  (optional, off by default, default value is 256)
    ##                                                                                                                               Report progress
    ##                                                                             Display long help (empty list), or help for given parameters keys
    ##       choices branch parent active required
    ##                 <NA>   <NA>   TRUE     TRUE
    ##                 <NA>   <NA>   TRUE     TRUE
    ##                 <NA>   <NA>   TRUE    FALSE
    ##  gradient....   <NA>   <NA>   TRUE    FALSE
    ##                touzi filter  FALSE    FALSE
    ##                touzi filter  FALSE    FALSE
    ##                 <NA>   <NA>   TRUE    FALSE
    ##                 <NA>   <NA>   TRUE    FALSE
    ##                 <NA>   <NA>   TRUE    FALSE

The second script demonstrates edge extraction from the elevation raster
shipped with `terra`. It fills the legacy command’s mandatory values and
uses
[`otb_set_out()`](https://r-spatial.github.io/link2GI/reference/otb_api.md)
to set an explicit output file.
[`runOTB()`](https://r-spatial.github.io/link2GI/reference/runOTB.md)
returns a raster that can be plotted;
[`runOTB_isolated()`](https://r-spatial.github.io/link2GI/reference/runOTB_isolated.md)
returns output paths.

``` r
# Set LINK2GI_OTB_BIN to the bin directory of your OTB installation.
otb_bin <- Sys.getenv("LINK2GI_OTB_BIN")
if (nzchar(otb_bin)) {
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
```

    ## [1] "in"                   "out"                  "channel"
    ## [4] "filter"               "filter.touzi.xradius" "filter.touzi.yradius"
    ## [7] "ram"                  "progress"             "help"
    ## [1] 1
    ## [1] TRUE

For the current command-builder API and a complete multiband PCA
example, see [OTB Wrapper in
link2GI](https://r-spatial.github.io/link2GI/articles/link2GI4.md). The
same example scripts are exercised by the integration tests.

## Usecases presented on the GEOSTAT August 2018

> **Important note**
>
> The use cases presented at **GEOSTAT (August 2018)** are **outdated**.
> They reflect the software ecosystem, interfaces, and platform
> assumptions available at that time and should **not** be interpreted
> as representing the current state of `link2GI`, GRASS GIS, or related
> toolchains.

During the GEOSTAT 2018 (see <https://opengeohub.org>) in Prague some
more complex use cases have been presented.

### Find slides and materials

- [Presentation
  slides](https://gisma.github.io/link2gi2018/link2gi2018.html#1)
- [Github Repository](https://github.com/gisma/link2gi2018)

### The examples

- Basic usage of `SAGA` and `OTB` calls - [SAGA & OTB basic
  usecase](https://github.com/gisma/link2gi2018/blob/master/R/usecases/saga-otb/useCaseSAGA-OTB.R)
- Wrapping a [GRASS GIS
  example](https://neteler.gitlab.io/grass-gis-analysis/02_grass-gis_ecad_analysis/)
  of Markus Neteler as presented on GEOSTAT 2018 - [Analysing the ECA&D
  climatic data -
  reloaded](https://github.com/gisma/link2gi2018/blob/master/R/usecases/grass/useCaseGRASS-Neteler2018.R)
- Performing a `GRASS` based cost analysis on a huge cost raster -
  [Beetle spread over high
  asia](https://github.com/gisma/link2gi2018/blob/master/R/usecases/cost-analysis/useCaseBeetle.R)
- Deriving a canopy height model using a mixed API approach - [Canopy
  Height Model from UAV derived point
  clouds](https://github.com/gisma/link2gi2018/blob/master/R/usecases/uav-pc/useCaseCHM.R)
