# Reproducible release checks. No packages are installed by this script.
cran_options <- function(args) {
  out <- list(integration = character(), offline = FALSE, preflight = FALSE,
              manual = FALSE, output = NULL, help = FALSE)
  seen <- character()
  flags <- c("offline", "preflight", "manual", "help")
  values <- c("output", "otb-bin", "otb-root", "gdal-bin", "grass-bin", "saga-bin")
  for (arg in args) {
    if (!startsWith(arg, "--")) stop("Unexpected argument: ", arg, call. = FALSE)
    key <- sub("=.*$", "", substring(arg, 3L))
    if (key %in% seen) stop("Repeated option: --", key, call. = FALSE)
    seen <- c(seen, key)
    if (key %in% flags && !grepl("=", arg, fixed = TRUE)) {
      out[[key]] <- TRUE
    } else if (key == "integration") {
      selection <- if (arg == "--integration") "all" else sub("^[^=]*=", "", arg)
      out$integration <- if (selection == "all") c("otb", "gdal", "grass", "saga") else strsplit(selection, ",", fixed = TRUE)[[1]]
      if (!length(out$integration) || any(!out$integration %in% c("otb", "gdal", "grass", "saga"))) {
        stop("Integration selection must contain otb, gdal, grass, saga, or all.", call. = FALSE)
      }
      out$integration <- unique(out$integration)
    } else if (key %in% values && grepl("=", arg, fixed = TRUE)) {
      out[[key]] <- sub("^[^=]*=", "", arg)
      if (!nzchar(out[[key]])) stop("Empty option: --", key, call. = FALSE)
    } else stop("Unknown option: ", arg, call. = FALSE)
  }
  for (key in intersect(values[-1L], seen)) {
    tool <- sub("-.*$", "", key)
    if (!tool %in% out$integration) stop("--", key, " requires --integration=", tool, call. = FALSE)
  }
  if (!is.null(out[["otb-bin"]]) && !is.null(out[["otb-root"]])) stop("Choose --otb-bin or --otb-root.", call. = FALSE)
  out
}

cran_metadata <- function(root) {
  desc <- read.dcf(file.path(root, "DESCRIPTION"))
  version <- desc[1, "Version"]
  news <- readLines(file.path(root, "NEWS.md"), warn = FALSE)
  if (!identical(news[1], paste("##", desc[1, "Package"], version))) {
    stop("DESCRIPTION and the first NEWS.md release header must match.", call. = FALSE)
  }
  if (!identical(readLines(file.path(root, "NEWS"), warn = FALSE), news)) stop("NEWS and NEWS.md differ.", call. = FALSE)
  if (!grepl("^[0-9]+([.-][0-9]+)+$", version)) stop("Invalid release version.", call. = FALSE)
  list(package = unname(desc[1, "Package"]), version = unname(version), description = desc)
}

cran_gis_env <- function(options, find = Sys.which, getenv = Sys.getenv) {
  env <- c(LINK2GI_OTB_BIN = "", LINK2GI_GDAL_BIN = "", LINK2GI_TEST_OTB_BIN = "",
           LINK2GI_TEST_GDAL_BIN = "", LINK2GI_TEST_SAGA_BIN = "", LINK2GI_TEST_GRASS = "false",
           LINK2GI_RUN_GRASS_EXAMPLES = "false")
  for (tool in options$integration) {
    command <- switch(tool, otb = "otbApplicationLauncherCommandLine", gdal = "gdalinfo", grass = "grass", saga = "saga_cmd")
    bin <- options[[paste0(tool, "-bin")]]
    if (tool == "otb" && !is.null(options[["otb-root"]])) {
      hits <- list.files(path.expand(options[["otb-root"]]), recursive = TRUE, full.names = TRUE,
                         pattern = "^otbApplicationLauncherCommandLine([.]exe)?$", ignore.case = TRUE)
      if (length(hits) != 1L) stop("--otb-root must contain exactly one native OTB launcher.", call. = FALSE)
      bin <- dirname(hits)
    }
    if (is.null(bin)) {
      hint <- if (tool %in% c("otb", "gdal")) getenv(paste0("LINK2GI_TEST_", toupper(tool), "_BIN")) else ""
      if (!nzchar(hint)) hint <- getenv(paste0("LINK2GI_", toupper(tool), "_BIN"))
      exe <- unname(find(command))
      bin <- if (nzchar(hint)) hint else if (length(exe) && nzchar(exe)) dirname(exe) else ""
    }
    if (!nzchar(bin)) stop("Missing ", tool, " executable; supply --", tool, "-bin=PATH.", call. = FALSE)
    bin <- normalizePath(path.expand(bin), winslash = "/", mustWork = TRUE)
    candidates <- file.path(bin, paste0(command, c("", ".exe", if (tool == "grass") ".bat")))
    valid <- file.exists(candidates) & !dir.exists(candidates)
    if (.Platform$OS.type != "windows") valid <- valid & file.access(candidates, 1L) == 0L
    if (!any(valid)) stop("No executable ", command, " found in ", bin, call. = FALSE)
    if (tool == "grass") {
      env[["LINK2GI_TEST_GRASS"]] <- "true"
      env[["PATH"]] <- paste(bin, getenv("PATH"), sep = .Platform$path.sep)
    } else {
      env[[paste0("LINK2GI_TEST_", toupper(tool), "_BIN")]] <- bin
      if (tool %in% c("otb", "gdal")) env[[paste0("LINK2GI_", toupper(tool), "_BIN")]] <- bin
    }
  }
  env
}

cran_check <- function(root, options) {
  previous_libs <- .libPaths()
  on.exit(.libPaths(previous_libs), add = TRUE)
  local_lib <- file.path(root, ".cran-check", "library")
  if (dir.exists(local_lib)) .libPaths(c(local_lib, previous_libs))
  metadata <- cran_metadata(root)
  fields <- intersect(c("Depends", "Imports", "Suggests"), colnames(metadata$description))
  entries <- trimws(unlist(strsplit(paste(metadata$description[1, fields], collapse = ","), ",", fixed = TRUE)))
  packages <- sub("[[:space:]]*[(].*[)]", "", entries)
  missing <- setdiff(unique(c(packages, "rcmdcheck")), c("R", rownames(utils::installed.packages())))
  if (length(missing)) stop("Missing test packages: ", paste(missing, collapse = ", "),
                            ". Install these before running the release check.", call. = FALSE)
  if (options$manual && !nzchar(Sys.which("pdflatex"))) stop("The manual check requires a LaTeX installation (pdflatex).", call. = FALSE)
  env <- cran_gis_env(options)
  checks <- new.env(parent = baseenv())
  sys.source(file.path(root, "tools", "check-source.R"), checks)
  checks$check_source_hygiene(root)
  message(metadata$package, " ", metadata$version, "; ",
          if (length(options$integration)) paste(options$integration, collapse = ", ") else "fixture tests", "; ",
          if (options$offline) "offline incoming checks" else "online CRAN incoming checks")
  if (options$preflight) return(invisible(0L))
  mode <- if (length(options$integration)) paste(options$integration, collapse = "-") else "fixtures"
  output <- options$output
  if (is.null(output)) output <- file.path(root, ".cran-check", paste0(metadata$version, "-", mode, "-", format(Sys.time(), "%Y%m%d-%H%M%S")))
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  output <- normalizePath(output, winslash = "/", mustWork = TRUE)
  profile <- file.path(output, "empty-profile.R")
  writeLines(character(), profile)
  env <- c(env, R_PROFILE_USER = profile, R_PROFILE = profile,
           R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  if (options$offline) env <- c(env, `_R_CHECK_CRAN_INCOMING_REMOTE_` = "false",
                               `_R_CHECK_SYSTEM_CLOCK_` = "false")
  env <- c(env, `_R_CHECK_FORCE_SUGGESTS_` = "true")
  args <- c("--as-cran", if (!options$manual) "--no-manual")
  result <- withr::with_envvar(env, rcmdcheck::rcmdcheck(
    path = root, args = args, build_args = "--no-manual", check_dir = output,
    repos = c(CRAN = "https://cloud.r-project.org"), libpath = .libPaths(),
    error_on = "never", env = env
  ))
  saveRDS(result, file.path(output, "results.rds"))
  writeLines(c(paste(metadata$package, metadata$version), R.version.string,
               paste("Mode:", mode, if (options$offline) "(remote incoming checks disabled)" else "(online)"),
               paste("Errors:", length(result$errors)), paste("Warnings:", length(result$warnings)),
               paste("Notes:", length(result$notes)), "", capture.output(print(result))),
             file.path(output, "summary.txt"))
  message("Check results: ", output)
  invisible(as.integer(length(result$errors) > 0L || length(result$warnings) > 0L))
}

if (sys.nframe() == 0L) {
  options <- cran_options(commandArgs(trailingOnly = TRUE))
  if (options$help) {
    cat("Usage: Rscript --vanilla tools/check-cran.R [--preflight] [--integration[=otb,gdal,grass,saga]]\n",
        "  [--otb-root=PATH | --otb-bin=PATH] [--gdal-bin=PATH] [--grass-bin=PATH] [--saga-bin=PATH]\n",
        "  [--output=PATH] [--offline] [--manual]\n",
        "Default: CRAN-style fixture check; optional GIS tests are disabled.\n",
        "Integration requires all selected tools; missing tools fail before building.\n",
        "--offline disables remote incoming/time checks; NOTES still require review.\n", sep = "")
  } else {
    script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
    root <- dirname(dirname(normalizePath(script, winslash = "/", mustWork = TRUE)))
    quit(status = cran_check(root, options))
  }
}
