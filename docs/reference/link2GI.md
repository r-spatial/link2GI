# Bridges from R to external GIS command-line tools

Locate installations of GRASS GIS, SAGA GIS, Orfeo ToolBox (OTB), and
GDAL. Describe their executable paths and prepare the environment needed
to call them from R. External GIS software must be installed separately.

## Details

[`linkGRASS()`](https://r-spatial.github.io/link2GI/reference/linkGRASS.md)
initializes a GRASS session for use with rgrass.
[`linkSAGA()`](https://r-spatial.github.io/link2GI/reference/linkSAGA.md)
provides paths for SAGA wrappers and command-line calls.
[`linkOTB()`](https://r-spatial.github.io/link2GI/reference/linkOTB.md)
returns an installation descriptor; the
[otb_api](https://r-spatial.github.io/link2GI/reference/otb_api.md)
helpers parse application help and construct commands for
[`runOTB()`](https://r-spatial.github.io/link2GI/reference/runOTB.md).
OTB environments are configured in child processes.
[`gdal_context()`](https://r-spatial.github.io/link2GI/reference/gdal_context.md)
and
[`run_gdal()`](https://r-spatial.github.io/link2GI/reference/run_gdal.md)
provide explicit GDAL executable selection, process diagnostics and
optional run logs.

[`initProj()`](https://r-spatial.github.io/link2GI/reference/initProj.md)
creates project folders, scripts and YAML configuration.
[`setupProj()`](https://r-spatial.github.io/link2GI/reference/setupProj.md)
reconstructs the runtime setup for an existing project. Optional R
packages and external tools are needed only for the corresponding
workflows; see the function documentation for their requirements.

## See also

[`findGRASS()`](https://r-spatial.github.io/link2GI/reference/findGRASS.md),
[`findSAGA()`](https://r-spatial.github.io/link2GI/reference/findSAGA.md),
[`findOTB()`](https://r-spatial.github.io/link2GI/reference/findOTB.md),
[`findGDAL()`](https://r-spatial.github.io/link2GI/reference/findGDAL.md)

## Author

Chris Reudenbach, Tim Appelhans
