# R/otb_parse_legacy.R
#
# Public (LEGACY names, kept for API stability):
# - parseOTBAlgorithms()
# - parseOTBFunction()
#
# NEW workflow (C) underneath:
# Linux/macOS: lists plugin libs \verb{otbapp_*.so}, \verb{otbapp_*.dylib}, \verb{otbapp_*.dll}
# Windows: lists wrappers \verb{otbcli_<Algo>.ps1}, \verb{otbcli_<Algo>.bat}, \verb{otbcli_<Algo>.exe}#
# Policy:
# - keep return shapes compatible with old link2GI usage where feasible
# - do NOT do env mutation
# - do NOT shell out to "otbcli -print_applications"

# ------------------------ exported: parseOTBAlgorithms ------------------------

#' Retrieve available OTB applications
#'
#' Linux/macOS: lists `otbapp_*.\{so,dylib,dll\}` under OTB_APPLICATION_PATH derived
#' from OTB root.
#'
# Windows: lists wrappers `otbcli_<Algo>.\{ps1,bat,exe\}` in `gili$pathOTB` (binDir).
#'
#' @param gili Optional list returned by [linkOTB()]. If `NULL`, [linkOTB()] is called.
#' @return Character vector of application names.
#' @md
#' @example inst/examples/otb-introspection.R
#' @export
parseOTBAlgorithms <- function(gili = NULL) {
  
  if (is.null(gili)) gili <- link2GI::linkOTB()
  if (is.null(gili) || !isTRUE(gili$exist)) {
    stop("No valid OTB installation found (gili$exist is FALSE).")
  }
  
  sys <- Sys.info()[["sysname"]]
  
  if (identical(sys, "Windows")) {
    
    # bin directory
    bin <- NULL
    if (!is.null(gili$binDir) && nzchar(gili$binDir)) bin <- gili$binDir
    if (is.null(bin) && !is.null(gili$pathOTB) && nzchar(gili$pathOTB)) bin <- gili$pathOTB
    if (is.null(bin)) stop("gili does not provide a valid OTB bin directory (binDir/pathOTB).")
    
    bin <- utils::shortPathName(bin)
    
    f <- list.files(
      path        = bin,
      pattern     = "^otbcli_.+\\.(ps1|bat|exe)$",
      full.names  = FALSE,
      ignore.case = TRUE
    )
    if (!length(f)) return(character(0))
    
    base  <- sub("\\.(ps1|bat|exe)$", "", f, ignore.case = TRUE)
    algos <- sub("^otbcli_", "", base, ignore.case = TRUE)
    algos <- algos[nzchar(algos)]
    
    return(sort(unique(algos)))
  }
  
  # Linux/macOS: derive from application plugin libraries
  otb_root  <- .otb_root_from_gili(gili)
  env_named <- .otb_env_linux(otb_root)
  
  app_path <- env_named[["OTB_APPLICATION_PATH"]]
  if (is.null(app_path) || !nzchar(app_path)) stop("OTB_APPLICATION_PATH could not be derived.")
  app_dirs <- strsplit(app_path, ":", fixed = TRUE)[[1]]
  app_dirs <- app_dirs[dir.exists(app_dirs)]
  if (!length(app_dirs)) stop("OTB_APPLICATION_PATH resolves to no existing directories.")
  
  files <- unlist(lapply(app_dirs, function(d) {
    list.files(d, pattern = "^otbapp_.*\\.(so|dylib|dll)$", full.names = FALSE)
  }), use.names = FALSE)
  
  if (!length(files)) return(character(0))
  
  algos <- sub("^otbapp_", "", files)
  algos <- sub("\\.(so|dylib|dll)$", "", algos, ignore.case = TRUE)
  
  sort(unique(algos))
}

# ------------------------ exported: parseOTBFunction ------------------------

#' Retrieve the argument list from an OTB application
#'
#' Legacy convenience wrapper that returns a list containing:
#' - first element: algo name
#' - named entries: parameter defaults (if any) and "mandatory" markers
#' - `$help`: per-parameter help text (if available)
#'
#' Under the hood this uses the NEW Self-describing API:
#' [otb_capabilities()] and [otb_args_spec()].
#'
#' @param algo Character. OTB application name (see [parseOTBAlgorithms()]).
#' @param gili Optional list returned by [linkOTB()]. If `NULL`, [linkOTB()] is called.
#' @return List (legacy format).
#' @md
#' @example inst/examples/otb-legacy.R
#' @export
parseOTBFunction <- function(algo = NULL, gili = NULL) {
  
  if (is.null(gili)) gili <- linkOTB()
  caps <- otb_capabilities(algo, gili, include_param_help = TRUE)
  spec <- .otb_spec_from_params(caps$params)
  # Build once from the same spec used for introspection. Keep the historical
  # list-valued $help and mandatory markers at this compatibility boundary.
  ocmd <- .otb_cmd_from_spec(algo, spec, "defaults", require_output = FALSE)
  for (k in names(ocmd)[-1]) {
    if (all(is.na(ocmd[[k]]))) ocmd[[k]] <- "mandatory"
  }
  ocmd$help <- caps$param_help
  ocmd
}

# ------------------------------------------------------------------
# FOOTER — Migration / Workflow Information
# ------------------------------------------------------------------
# File:     R/otb_parse_legacy.R
# Workflow: C (new consolidated OTB workflow)
#
# Role:
#   - parseOTBAlgorithms(): legacy export; enumerates apps without executing OTB:
#       * Windows: wrapper enumeration (otbcli_<Algo>.*)
#       * Linux/macOS: plugin enumeration (otbapp_*.so|dylib|dll) via .otb_env_linux()
#   - parseOTBFunction(): legacy export; rebuilds old list shape from:
#       * otb_capabilities() + otb_args_spec() (new introspection core)
#   - No env mutation; no reliance on otbcli -print_applications.
#
# ------------------------------------------------------------------
