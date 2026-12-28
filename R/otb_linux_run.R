# Unix child-process environment and shared OTB help queries.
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

.otb_help_text <- function(gili, algo, param = NULL) {
  call <- .otb_process_call(gili, c(algo, "-help", as.character(param)))
  result <- .cli_run(call$command, call$args, call$env)
  txt <- c(result$stdout, result$stderr)
  if (!is.character(txt) || !length(txt)) {
    stop("OTB help output is empty for: ", algo, call. = FALSE)
  }
  # Parameter-specific help is a shorter block without a Parameters heading.
  if (is.null(param) && !any(grepl("^\\s*Parameters\\s*:", txt))) {
    stop("OTB help could not be parsed for '", algo, "': no Parameters section.\n",
         paste(utils::head(txt, 10L), collapse = "\n"), call. = FALSE)
  }
  txt
}
