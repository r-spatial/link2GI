#' Locate and set up SAGA GIS bindings
#'
#' @description
#' Detects available SAGA GIS installations and configures the environment for
#' calling the SAGA command line interface (`saga_cmd` / `saga_cmd.exe`).
#' Optionally prepares variables commonly used by wrappers such as \pkg{RSAGA}.
#'
#' The function relies on [findSAGA()] to discover installations (unless a
#' predefined installation table is provided via `default_SAGA`).
#'
#' @details
#' The selection strategy is:
#' \itemize{
#'   \item If exactly one installation is found, it is used.
#'   \item If multiple are found and `ver_select` is numeric, the indexed installation is used.
#'   \item If multiple are found and `ver_select = TRUE`, an interactive selection is requested.
#'   \item If multiple are found and `ver_select = FALSE`, the newest numeric version is chosen.
#'         Ties and unknown versions use lexical path order.
#' }
#'
#' On Windows, SAGA uses different module folder conventions depending on version
#' (e.g., `tools/` vs `modules/`). This function tries to derive the correct module
#' directory from existing module paths or tools/modules subdirectories. Invalid
#' candidates and invalid row selections do not modify environment variables.
#'
#' @param default_SAGA Optional. Either `NULL` (default; triggers [findSAGA()]) or a
#'   `data.frame`-like object describing installations (at least a first column with
#'   bin directory paths; a second column may provide module paths on Unix).
#' @param searchLocation Character. Search root or hint passed to [findSAGA()].
#'   Use `"default"` to search standard locations.
#' @param ver_select Logical or numeric. If numeric, select the indexed installation.
#'   If `TRUE`, interactive selection. If `FALSE`, automatic selection.
#' @param quiet Logical. Suppress messages.
#' @param returnPaths Logical. If `TRUE`, return the selection list. If `FALSE`, only
#'   perform environment setup (side effects).
#'
#' @return
#' A list with elements:
#' \describe{
#'   \item{sagaPath}{Selected SAGA bin directory.}
#'   \item{sagaModPath}{Selected SAGA module directory (may be empty on Unix in this legacy logic).}
#'   \item{sagaCmd}{Full path to the `saga_cmd` executable.}
#'   \item{installed}{The detected installation table.}
#'   \item{exist}{Logical; `TRUE` if a valid installation was selected.}
#' }
#'
#' @keywords internal
#' @export



linkSAGA <- function(default_SAGA = NULL,
                     searchLocation = "default",
                     ver_select = FALSE,
                     quiet = TRUE,
                     returnPaths = TRUE) {
  if (identical(ver_select, "T")) ver_select <- TRUE
  if (identical(ver_select, "F")) ver_select <- FALSE
  table <- if (is.null(default_SAGA)) findSAGA(searchLocation, quiet = quiet) else as.data.frame(default_SAGA)
  absent <- function() if (returnPaths) list(exist = FALSE) else invisible(NULL)
  if (identical(table, FALSE) || !is.data.frame(table) || !nrow(table)) return(absent())
  if (!"binDir" %in% names(table)) names(table)[1] <- "binDir"
  windows <- identical(Sys.info()[["sysname"]], "Windows")
  executable <- if (windows) "saga_cmd.exe" else "saga_cmd"
  paths <- path.expand(as.character(table$binDir))
  exe <- file.path(paths, executable)
  valid <- which(file.exists(exe) & !dir.exists(exe) & (windows | file.access(exe, 1L) == 0L))
  if (!length(valid)) return(absent())
  table <- table[valid, , drop = FALSE]
  table$binDir <- normalizePath(paths[valid], winslash = "/", mustWork = TRUE)
  exe <- file.path(table$binDir, executable)
  if (!"version" %in% names(table)) table$version <- NA_character_
  table$version <- as.character(table$version)
  unknown <- is.na(table$version) | !grepl("^[0-9]+([.][0-9]+)*$", table$version)
  table$version[unknown] <- vapply(exe[unknown], .cli_version, character(1), label = "SAGA")
  index <- .cli_select_row(table$binDir, table$version, ver_select, quiet, "SAGA")
  bin <- table$binDir[index]
  candidates <- c(if ("moduleDir" %in% names(table)) as.character(table$moduleDir[index]),
                  file.path(bin, c("tools", "modules")))
  candidates <- candidates[!is.na(candidates) & dir.exists(candidates)]
  module <- if (length(candidates)) normalizePath(candidates[1], winslash = "/", mustWork = TRUE) else ""
  Sys.setenv(SAGA_MLB = module)
  add2Path(bin)
  descriptor <- list(exist = TRUE, sagaPath = bin, sagaModPath = module,
                     sagaCmd = file.path(bin, executable), installed = table)
  if (returnPaths) return(descriptor)
  invisible(NULL)
}
