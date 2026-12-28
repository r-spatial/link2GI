# R/otb_linux_link.R
# Internal implementation: linkOTB_linux()
# Drop-in version (Workflow C): includes new-core aliases + defensive selection

# --- helpers (internal) -------------------------------------------------------

#' @keywords internal
.otb_root_from_gili <- function(gili) {
  stopifnot(isTRUE(gili$exist))
  
  # prefer canonical/alias root fields
  if (!is.null(gili$otbRoot) && nzchar(gili$otbRoot)) {
    return(normalizePath(gili$otbRoot, mustWork = TRUE))
  }
  if (!is.null(gili$rootDir) && nzchar(gili$rootDir)) {
    return(normalizePath(gili$rootDir, mustWork = TRUE))
  }
  
  # prefer canonical/alias bin fields
  bin <- NULL
  if (!is.null(gili$pathOTB) && nzchar(gili$pathOTB)) bin <- gili$pathOTB
  if (is.null(bin) && !is.null(gili$binDir) && nzchar(gili$binDir)) bin <- gili$binDir
  
  p <- normalizePath(bin, mustWork = TRUE)            # .../bin/
  normalizePath(file.path(p, ".."), mustWork = TRUE)  # .../
}

#' @keywords internal
.otb_application_dirs <- function(root) {
  lib <- file.path(root, "lib")
  multiarch <- if (dir.exists(lib)) list.dirs(lib, recursive = FALSE, full.names = TRUE) else character()
  multiarch <- multiarch[grepl("linux-gnu|darwin", basename(multiarch))]
  dirs <- file.path(c(lib, file.path(root, "lib64"), multiarch), "otb", "applications")
  unique(dirs[dir.exists(dirs)])
}

.otb_env_linux <- function(otb_root, platform = .otb_platform()) {
  root <- normalizePath(otb_root, mustWork = TRUE)
  apps <- .otb_application_dirs(root)
  if (!length(apps)) stop("No OTB applications dir found under: ", root)
  lib_paths <- unique(dirname(dirname(apps)))
  join <- function(x) paste(unique(x[!is.na(x) & nzchar(x)]), collapse = ":")
  env <- c(
    OTB_INSTALL_DIR = root, CMAKE_PREFIX_PATH = root,
    OTB_APPLICATION_PATH = join(apps), GDAL_DRIVER_PATH = "disable", LC_NUMERIC = "C",
    PATH = join(c(file.path(root, "bin"), Sys.getenv("PATH"))),
    PYTHONPATH = join(c(file.path(root, "lib", "otb", "python"), Sys.getenv("PYTHONPATH")))
  )
  if (dir.exists(file.path(root, "share", "gdal"))) env[["GDAL_DATA"]] <- file.path(root, "share", "gdal")
  if (dir.exists(file.path(root, "share", "proj"))) {
    env[["PROJ_LIB"]] <- env[["PROJ_DATA"]] <- file.path(root, "share", "proj")
  }
  if (identical(platform, "Darwin")) {
    env[["DYLD_LIBRARY_PATH"]] <- join(c(lib_paths, Sys.getenv("DYLD_LIBRARY_PATH")))
    env[["DYLD_FALLBACK_LIBRARY_PATH"]] <- join(c(lib_paths, Sys.getenv("DYLD_FALLBACK_LIBRARY_PATH")))
  } else env[["LD_LIBRARY_PATH"]] <- join(c(lib_paths, Sys.getenv("LD_LIBRARY_PATH")))
  env
}

# --- public-ish internal (called by linkOTB wrapper) --------------------------

#' Locate and describe Orfeo ToolBox (OTB) bindings (Linux/macOS)
#'
#' Internal OS-specific implementation. Returns a gili list with a valid
#' `launcher` (otbApplicationLauncherCommandLine) if present.
#'
#' @param bin_OTB Optional. Path to OTB bin directory.
#' @param root_OTB Optional. Path to OTB root directory.
#' @param type_OTB Optional installation type filter.
#' @param searchLocation Search roots; NULL uses the same defaults as findOTB().
#' @param ver_select Selection logic (FALSE = newest, TRUE = interactive, numeric = row).
#' @param quiet Logical.
#' @param returnPaths Logical.
#' @return gili list.
#' @keywords internal
linkOTB_linux <- function(bin_OTB = NULL, root_OTB = NULL, type_OTB = NULL,
                          searchLocation = NULL, ver_select = FALSE, quiet = TRUE,
                          returnPaths = TRUE) {
  if (identical(.otb_platform(), "Windows")) stop("linkOTB_linux() called on Windows.")
  .otb_link_installation(bin_OTB, root_OTB, type_OTB, searchLocation,
                         ver_select, quiet, returnPaths)
}
