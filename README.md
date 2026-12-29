# `link2GI` 
## Linking Geographic Information Systems, Remote Sensing and Other Command Line Tools <img src="man/figures/logo.png" align="right" alt="hexsticker link2GI" width="350" />

[![R-CMD-check](https://github.com/r-spatial/link2GI/actions/workflows/R-CMD-check.yaml/badge.svg?branch=master)](https://github.com/r-spatial/link2GI/actions/workflows/R-CMD-check.yaml)
[![cran
checks](https://badges.cranchecks.info/worst/link2GI.svg)](https://cran.r-project.org/web/checks/check_results_link2GI.html)
![monthly](https://cranlogs.r-pkg.org/badges/link2GI)![total](https://cranlogs.r-pkg.org/badges/grand-total/link2GI)[![CRAN](https://img.shields.io/cran/v/link2GI?color=009999)](https://cran.r-project.org/package=link2GI)
[![Stars](https://img.shields.io/github/stars/r-spatial/link2GI?style=flat)](https://github.com/r-spatial/link2GI)
[![License](https://img.shields.io/badge/license-GPL%20%28%3E=%203%29-lightgrey.svg?style=flat)](https://www.gnu.org/licenses/gpl-3.0.html)

  Package website: [release](https://r-spatial.github.io/link2GI/)

`link2GI` provide some functions which make it a bit easier to connect
straightforward the common open source GI software packages to the
R-biotop. It supports both the use of wrapper packages and the direct
API-use via system calls. The package is tested on Linux, Windows and
macOS (Intel).

If you have several versions installed or if you want to use the full
power of the GI software it will be a nice and helpful tool to deal with
some strange behaviours and requirements. Especially helpful is the
support of `OTB`, the `GDAL` command-line tools and linking `SAGA`
installations through `linkSAGA`. Explicit installation paths and version
selection help keep an existing workflow tied to the intended GIS tools.

## Installation

Install the current GitHub version:

```r
# install.packages("remotes")
remotes::install_github("r-spatial/link2GI")
```

The version available from CRAN can be installed with:

```r
install.packages("link2GI")
```

## Third Party software

To utilize the power of the open source GI tools from within `R` you
need to install them first. As a first promising opportunity to do
fulfill most of the requirements you may install `QGIS, GRASS`,
`SAGA-GIS` and `Orfeo-toolbox`. For further Information have a look at
the [Installation guide for link2GI related
Software](https://r-spatial.github.io/link2GI/articles/link2GI7.html).

## New Features

The shared OTB, GDAL, GRASS vector and project examples are also run by the test
suite. The examples in the function help and articles therefore exercise the
same workflows used in existing projects.

For existing projects, the [workflow adaptation guide](https://r-spatial.github.io/link2GI/articles/link2GI8.html)
explains return values, error handling, saved OTB commands and installation
selection, with links to the relevant function help and articles.

### GDAL CLI wrapper

`link2GI` now provides a minimal `GDAL` CLI wrapper for cases where system-linked `GDAL` binaries must be used deterministically, independent of what is compiled into packages like `sf` or `terra`. This is not a replacement for existing GDAL-based R tools, but a reproducibility-oriented layer that exposes the exact `GDAL` pipeline used on a given system, with explicit environment control, lightweight fingerprinting, help-driven skeletons, and optional NDJSON logging [ GDAL CLI for Reproducible Workflows](https://r-spatial.github.io/link2GI/articles/link2GI6.html).

Explicit `linkGDAL(bin_GDAL=...)` paths take precedence over discovery. Calls
preserve arguments containing spaces, use the selected installation and retain
the exit status and diagnostics when a process fails. The translation example
checks that raster geometry and cell values are preserved and that the call is
recorded in the run log.

### OTB CLI wrapper

The OTB helpers discover application names, parse one application's help, and
build editable command lists. Required parameters, default values and nested
choices are handled consistently by the parser and command builder. Missing
required values and explicitly supplied inactive parameters are reported before
execution; automatically inserted defaults from inactive branches are omitted.

Both the parser-based workflow and legacy command lists from
`parseOTBFunction()` are supported. The documented four-band PCA and edge
extraction workflows run with OTB 9.1.1 and 10.0.0 on Linux and Windows. Windows
calls load the OTB environment in a PowerShell child process, preserving native
arguments without changing the calling R session's environment.

This command preview runs without installed OTB:

<!-- example: otb-preview -->
```r
# A command preview needs no installed OTB. This descriptor is for previews only.
otb_preview <- list(
  exist = TRUE,
  launcher = "otbApplicationLauncherCommandLine",
  otbCmd = "otbcli"
)
edge_cmd <- list(
  "EdgeExtraction",
  "in" = "input image.tif",
  out = c("edge image.tif", "float"),
  filter = "touzi"
)
edge_command <- link2GI::runOTB(edge_cmd, otb_preview, retCommand = TRUE)
cat(edge_command, "\n")
```
<!-- /example: otb-preview -->

For execution, set `LINK2GI_OTB_BIN` to your OTB bin directory and follow the
[complete four-band PCA and legacy examples](https://r-spatial.github.io/link2GI/articles/link2GI4.html).
`parseOTBAlgorithms()` lists applications; `otb_capabilities()` requires one
application name. `runOTB()` returns a raster or output paths and raises an error
with diagnostics for failed processes. The examples are shared between the
function help, articles, and integration tests.

For the GDAL example, set `LINK2GI_GDAL_BIN` to a directory containing `gdalinfo`
and `gdal_translate`. [The GDAL article](https://r-spatial.github.io/link2GI/articles/link2GI6.html)
shows a complete translation, help inspection, fingerprint, and run log.

To run the examples against local binaries during testing, set
`LINK2GI_TEST_OTB_BIN` and `LINK2GI_TEST_GDAL_BIN` before running
`testthat::test_local()`. Tests also check the unconfigured examples offline.

### GRASS and SAGA linking

GRASS locations created from raster files retain the inferred projection;
an explicit EPSG value has priority. Vector import and export use the same
normalized GRASS map name. The small local vector example checks that the
returned `sf` object retains its CRS, coordinates and attributes.

SAGA executables are validated before selection. Automatic selection compares
numeric versions, and invalid selections leave the environment unchanged.
The live GRASS round trip and SAGA linking are tested on Linux.

For live GRASS regression tests, install `rgrass` and set
`LINK2GI_TEST_GRASS=true`. Set `LINK2GI_RUN_GRASS_EXAMPLES=true` to execute the
vector round trip in the function help and GRASS article.


### Lightweight framework for reproducible projects
`initProj` provides a lightweight but robust setup for reproducible GI projects.  
It creates a clear folder structure, initial scripts, configuration templates,
and optionally a Git repository and an `renv` environment. An RStudio project
file is generated automatically, supporting fast and consistent project startup.

The function generates a minimal workflow skeleton
(`main-control.R`, `pre-processing.R`, `processing.R`, `post-processing.R`)
with YAML-based configuration files in `src/configs/`.
All project-specific settings are centralized in
`src/functions/000_setup.R`.
Project paths are exposed via a single `dirs` list, enabling simple,
reproducible data handling.

For details, see the article [Reproducible Projects](https://r-spatial.github.io/link2GI/articles/link2GI5.html).

In RStudio, a new project can be created via  
***File → New Project → New Directory → Create Project Structure (link2GI)***.


The `base` project preset needs only link2GI, yaml and rprojroot. Git, renv and
opening RStudio are opt-in. The optional renv and rstudioapi packages are checked
when requested. Preset library references are expanded before loading, and
additional package names are preserved. See the [executable project lifecycle](https://r-spatial.github.io/link2GI/articles/link2GI5.html).

Project paths remain consistent through symbolic links and Windows short paths.
The canonical `src`, `functions`, and `configs` aliases remain stable with
additional folders. Generated projects are tested from creation through startup
and phase configuration. A failing helper stops startup and identifies the
script that needs attention.

Release-check commands and the CI matrix are documented in `CRAN-TESTS.md` in
the source checkout. Start with `Rscript --vanilla tools/check-cran.R --preflight`.

The package website is built and published by GitHub Actions after pushes to
`master`. Changes to the README, function help and articles are included
automatically.
