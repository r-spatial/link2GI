#' Bridges from R to external GIS command-line tools
#'
#' Locate installations of GRASS GIS, SAGA GIS, Orfeo ToolBox (OTB), and GDAL.
#' Describe their executable paths and prepare the environment needed to call
#' them from R. External GIS software must be installed separately.
#'
#' @details
#' [linkGRASS()] initializes a GRASS session for use with rgrass.
#' [linkSAGA()] provides paths for SAGA wrappers and command-line calls.
#' [linkOTB()] returns an installation descriptor; the [otb_api] helpers parse
#' application help and construct commands for [runOTB()]. OTB environments are
#' configured in child processes. [gdal_context()] and [run_gdal()] provide
#' explicit GDAL executable selection, process diagnostics and optional run logs.
#'
#' [initProj()] creates project folders, scripts and YAML configuration.
#' [setupProj()] reconstructs the runtime setup for an existing project.
#' Optional R packages and external tools are needed only for the corresponding
#' workflows; see the function documentation for their requirements.
#'
#' @name link2GI
#' @md
#' @author Chris Reudenbach, Tim Appelhans
#' @seealso [findGRASS()], [findSAGA()], [findOTB()], [findGDAL()]
"_PACKAGE"
