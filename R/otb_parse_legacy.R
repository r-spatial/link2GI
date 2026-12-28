# Compatibility API built on the shared OTB parser and discovery helpers.

#' Retrieve available OTB applications
#'
#' Lists OTB plugin libraries under the installation's application directories
#' on all platforms. On Windows, falls back to application wrappers in the bin
#' directory when no plugin libraries are found.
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
  
  root <- .otb_root_from_gili(gili)
  dirs <- .otb_application_dirs(root)
  files <- unlist(lapply(dirs, list.files, pattern = "^otbapp_.+[.](so|dylib|dll)$",
                          ignore.case = TRUE), use.names = FALSE)
  if (length(files)) return(sort(unique(sub("[.](so|dylib|dll)$", "", sub("^otbapp_", "", files, ignore.case = TRUE), ignore.case = TRUE))))
  platform <- gili$platform
  if (is.null(platform)) platform <- .otb_platform()
  if (identical(platform, "Windows")) {
    bin <- if (!is.null(gili$binDir)) gili$binDir else gili$pathOTB
    wrappers <- list.files(bin, pattern = "^otbcli_.+[.](ps1|bat|exe)$", ignore.case = TRUE)
    return(sort(unique(sub("[.](ps1|bat|exe)$", "", sub("^otbcli_", "", wrappers, ignore.case = TRUE), ignore.case = TRUE))))
  }
  character()
}

# ------------------------ exported: parseOTBFunction ------------------------

#' Retrieve the argument list from an OTB application
#'
#' Legacy convenience wrapper that returns a list containing:
#' - first element: algo name
#' - named entries: parameter defaults (if any) and "mandatory" markers
#' - `$help`: per-parameter help text (if available)
#'
#' Uses the shared introspection API:
#' [otb_capabilities()] and [otb_args_spec()].
#'
#' @param algo Character. OTB application name (see [parseOTBAlgorithms()]).
#' @param gili Optional list returned by [linkOTB()]. If `NULL`, [linkOTB()] is called.
#' @return List (legacy format).
#' @md
#' @example inst/examples/otb-legacy.R
#' @export
parseOTBFunction <- function(algo = NULL, gili = NULL) {
  if (!is.character(algo) || length(algo) != 1L || is.na(algo) || !nzchar(algo)) {
    stop("`algo` must be a non-empty character scalar.", call. = FALSE)
  }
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
