#' Run an OTB application
#'
#' Executes an Orfeo ToolBox application via the launcher/wrapper described by
#' `gili` (typically returned by [linkOTB()]). This wrapper is non-invasive: it
#' does not permanently modify PATH or the user environment.
#'
#' The command is provided as a list in "link2GI style":
#' - `otbCmdList[[1]]` is the application name (e.g., `"DimensionalityReduction"`)
#' - named elements are OTB parameter keys (without leading `-`)
#'
#' Parameter values can be:
#' - character/numeric values (converted to character), including vectors for lists
#' - logical values (serialized as `true` or `false`)
#' - `NA` / `NA_character_` to omit the parameter
#' - for pixel-typed outputs: a character vector of length 2
#'   `c("<path>", "<pixel_type>")` (e.g. `c("out.tif","float")`)
#'
#' Templates from [otb_build_cmd()] carry a parameter spec in attributes. Required
#' values, choices, types and active branches are checked before execution. Legacy
#' list-valued `$help` is metadata and is never passed to OTB; unfilled legacy
#' `"mandatory"` markers cause an error. Plain lists remain supported and receive
#' structural validation; OTB validates their application-specific parameters.
#'
#' Nonzero exit status raises a `link2gi_process_error` containing `status`,
#' `stdout`, `stderr` and `command`. Output files are checked after successful
#' execution. Console output requested with `quiet=FALSE` is printed after the
#' process finishes.
#'
#' @param otbCmdList List. OTB command list. The first element must be the
#'   algorithm name; remaining named elements are parameter keys/values.
#' @param gili List. OTB installation descriptor as returned by [linkOTB()].
#'   If `NULL`, [linkOTB()] is called.
#' @param retRaster Logical. If `TRUE`, return a `terra::SpatRaster` for the
#'   primary raster output (when detectable). If `FALSE`, return the output
#'   path(s). When no output is detectable, return an invisible status code.
#' @param retCommand Logical. If `TRUE`, do not execute; return the exact CLI
#'   command string that would be run, including the explicit Unix environment.
#'   Missing required placeholders are permitted in previews.
#' @param quiet Logical. If `TRUE`, suppress console output from OTB (best-effort).
#' @return Depending on `retCommand` / `retRaster`, returns either a command
#'   string, a `terra::SpatRaster`, or a character vector/status describing the
#'   produced output.
#' @md
#' @example inst/examples/otb-preview.R
#' @example inst/examples/otb-pca.R
#' @export
runOTB <- function(otbCmdList,
                   gili = NULL,
                   retRaster = TRUE,
                   retCommand = FALSE,
                   quiet = TRUE) {
  stopifnot(is.list(otbCmdList), length(otbCmdList) > 0)
  command <- .otb_normalize_cmd(otbCmdList, validate_required = !retCommand)
  if (is.null(gili)) gili <- linkOTB()
  if (!isTRUE(gili$exist)) stop("No valid OTB installation found.")
  windows <- identical(Sys.info()[["sysname"]], "Windows")
  launcher <- if (windows) gili$otbCmd else gili$launcher
  if (isTRUE(retCommand) && is.null(launcher)) launcher <- gili$otbCmd
  env <- NULL
  if (!windows) {
    # Lightweight descriptors used only for previews need no local installation.
    has_root <- any(c("otbRoot", "rootDir", "pathOTB", "binDir") %in% names(gili))
    if (!isTRUE(retCommand) || has_root) env <- .otb_env_linux(.otb_root_from_gili(gili))
  }
  args <- c(command$algo, command$args)
  if (isTRUE(retCommand)) return(.cli_command(launcher, args, env))
  result <- .cli_run(launcher, args = args, env = env, echo_output = !quiet)
  .cli_stop_status(result, paste0("OTB application '", command$algo, "'"))
  .otb_result(command, result$status, retRaster)
}

#' Execute an OTB application in an isolated OTB environment (mainly Windows)
#'
#' - Windows: dot-sources `otbenv.ps1` (preferred) or calls `otbenv.bat`, then runs
#'   `otbcli` within the same shell session.
#' - Linux/macOS: delegates to [runOTB()] (launcher + explicit env already used).
#'
#' @param otbCmdList Non-empty list. `otbCmdList[[1]]` is the OTB application name.
#'   Named entries are parameter keys without leading dashes.
#' @param gili Optional list from [linkOTB()]. If `NULL`, [linkOTB()] is called.
#' @param retCommand Logical. If `TRUE`, returns the exact shell command that would
#'   be executed instead of running it.
#' @param quiet Logical. If `TRUE`, suppresses stdout/stderr (best-effort).
#'
#' @return If `retCommand=TRUE`, a character scalar command line. Otherwise output
#'   paths, or an invisible status code when no output is detectable. Process
#'   failures raise a `link2gi_process_error` as in [runOTB()].
#'
#' @md
#' @example inst/examples/otb-legacy.R
#' @export
runOTB_isolated <- function(otbCmdList,
                            gili = NULL,
                            retCommand = FALSE,
                            quiet = TRUE) {
  
  stopifnot(is.list(otbCmdList), length(otbCmdList) > 0)
  otbCmdList_0 <- otbCmdList
  command <- .otb_normalize_cmd(otbCmdList, validate_required = !retCommand)
  
  if (is.null(gili)) gili <- linkOTB()
  if (!isTRUE(gili$exist)) stop("No valid OTB installation found.")
  
  algo <- command$algo
  args <- command$args

  sys <- Sys.info()[["sysname"]]
  
  # Linux/macOS: workflow C already isolates via launcher + explicit env in runOTB()
  
  if (!identical(sys, "Windows")) {
    return(runOTB(
      otbCmdList = otbCmdList_0,
      gili = gili,
      retRaster = FALSE,
      retCommand = retCommand,
      quiet = quiet
    ))
  }
  
  # Windows: require envScript for true isolation
  envScript <- gili$envScript
  if (is.null(envScript) || is.na(envScript) || !nzchar(envScript) || !file.exists(envScript)) {
    stop("runOTB_isolated(): gili$envScript not found. Provide an OTB standalone bundle with otbenv.ps1/.bat or set gili$envScript.", call. = FALSE)
  }
  if (is.null(gili$otbCmd) || is.na(gili$otbCmd) || !nzchar(gili$otbCmd) || !file.exists(gili$otbCmd)) {
    stop("runOTB_isolated(): gili$otbCmd not found.", call. = FALSE)
  }
  
  envScript <- normalizePath(envScript, winslash = "\\", mustWork = FALSE)
  otbCmd    <- normalizePath(gili$otbCmd, winslash = "\\", mustWork = FALSE)
  
  ext <- tolower(tools::file_ext(envScript))
  
  if (identical(ext, "ps1")) {
    ps_quote <- function(x) paste0("'", gsub("'", "''", x, fixed = TRUE), "'")
    ps <- paste0(
      "& { . ", ps_quote(envScript), "; & ", ps_quote(otbCmd), " ",
      paste(ps_quote(c(algo, args)), collapse = " "), "; exit $LASTEXITCODE }"
    )
    executable <- "powershell.exe"
    shell_args <- c("-NoProfile", "-ExecutionPolicy", "Bypass", "-Command", ps)
  } else if (identical(ext, "bat")) {
    cmdline <- paste0("call ", shQuote(envScript), " && ", shQuote(otbCmd), " ",
                      paste(shQuote(c(algo, args)), collapse = " "))
    executable <- "cmd.exe"
    shell_args <- c("/d", "/s", "/c", cmdline)
  } else {
    stop("runOTB_isolated(): Unsupported envScript extension: ", ext, call. = FALSE)
  }
  if (isTRUE(retCommand)) return(.cli_command(executable, shell_args))
  result <- .cli_run(executable, shell_args, echo_output = !quiet)
  .cli_stop_status(result, paste0("OTB application '", algo, "'"))
  .otb_result(command, result$status, retRaster = FALSE)
}

# ------------------------------------------------------------------
# FOOTER — Migration / Workflow Information
# ------------------------------------------------------------------
# File:     R/otb_run.R
# Workflow: C (new consolidated OTB workflow)
#
# Role:
#   - Unified execution logic
#   - Linux uses launcher + explicit env (matches otb_capabilities/spec stack)
#   - Windows: runOTB() keeps direct otbcli call; runOTB_isolated() provides env-script isolation
# ------------------------------------------------------------------
