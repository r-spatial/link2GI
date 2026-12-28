# Common installation descriptors and selection, shared by every OTB locator.
.otb_platform <- function() Sys.info()[["sysname"]]

.otb_default_roots <- function(platform = .otb_platform()) {
  hints <- c(Sys.getenv("LINK2GI_OTB_BIN"), Sys.getenv("OTB_INSTALL_DIR"))
  home_dirs <- list.dirs(path.expand("~"), recursive = FALSE, full.names = TRUE)
  home_dirs <- home_dirs[grepl("^(otb|orfeo)", basename(home_dirs), ignore.case = TRUE)]
  cli <- unname(Sys.which("otbcli"))
  if (nzchar(cli)) hints <- c(hints, dirname(cli))
  roots <- if (identical(platform, "Windows")) {
    drive <- paste0(Sys.getenv("SystemDrive", "C:"), "/")
    drive_dirs <- list.dirs(drive, recursive = FALSE, full.names = TRUE)
    drive_dirs <- drive_dirs[grepl("^(otb|orfeo)", basename(drive_dirs), ignore.case = TRUE)]
    c("C:/OTB", drive_dirs, Sys.getenv("ProgramFiles", "C:/Program Files"),
      Sys.getenv("ProgramFiles(x86)", "C:/Program Files (x86)"),
      if (nzchar(Sys.getenv("LOCALAPPDATA"))) file.path(Sys.getenv("LOCALAPPDATA"), "Programs"), "~/apps")
  } else {
    c("~/apps", if (identical(platform, "Darwin")) c("/Applications", "/opt/homebrew"),
      "/opt", "/usr/local", "/usr")
  }
  unique(path.expand(c(hints[nzchar(hints)], home_dirs, roots)))
}

.otb_empty_installations <- function() {
  data.frame(binDir = character(), baseDir = character(), otbCmd = character(),
             envScript = character(), launcher = character(),
             installation_type = character(), version = character(),
             stringsAsFactors = FALSE)
}

.otb_first_file <- function(directory, names, ignore_case = FALSE) {
  if (!dir.exists(directory)) return(NA_character_)
  paths <- file.path(directory, names)
  hit <- which(file.exists(paths) & !dir.exists(paths))
  if (length(hit)) return(normalizePath(paths[hit[1]], winslash = "/", mustWork = TRUE))
  if (ignore_case) {
    files <- list.files(directory, full.names = TRUE)
    files <- files[!dir.exists(files)]
    i <- match(tolower(names), tolower(basename(files)))
    i <- i[!is.na(i)]
    if (length(i)) return(normalizePath(files[i[1]], winslash = "/", mustWork = TRUE))
  }
  NA_character_
}

.otb_path_version <- function(path) {
  if (length(path) != 1L || is.na(path) || !nzchar(path)) return(NA_character_)
  parts <- rev(strsplit(gsub("\\\\", "/", path), "/", fixed = TRUE)[[1]])
  for (part in parts) {
    if (!grepl("otb|^[0-9]+([.][0-9]+)+$", part, ignore.case = TRUE)) next
    version <- regmatches(part, regexpr("[0-9]+([.][0-9]+)+", part))
    if (length(version)) return(version)
    # Historical names such as otb911 are unambiguous three-digit versions.
    compact <- regmatches(part, regexpr("(?i)^otb[-_]?([0-9]{3})$", part, perl = TRUE))
    if (length(compact)) return(paste(strsplit(gsub("[^0-9]", "", compact), "")[[1]], collapse = "."))
  }
  NA_character_
}

.otb_installation <- function(bin, root = NULL, platform = .otb_platform()) {
  windows <- identical(platform, "Windows")
  if (!dir.exists(bin)) return(.otb_empty_installations())
  bin <- normalizePath(bin, winslash = "/", mustWork = TRUE)
  if (is.null(root)) root <- dirname(bin)
  if (!dir.exists(root)) return(.otb_empty_installations())
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  launcher <- .otb_first_file(bin, if (windows) "otbApplicationLauncherCommandLine.exe" else
                                c("otbApplicationLauncherCommandLine", "otbApplicationLauncherCommandLine.sh"), windows)
  if (is.na(launcher) || (!windows && file.access(launcher, 1L) != 0L)) return(.otb_empty_installations())
  cli <- .otb_first_file(bin, if (windows) c("otbcli.bat", "otbcli.ps1", "otbcli.exe") else
                           c("otbcli", "otbcli.sh"), windows)
  if (is.na(cli)) cli <- launcher
  env_names <- if (windows) c("otbenv.ps1", "otbenv.bat") else "otbenv.profile"
  env <- .otb_first_file(root, env_names, windows)
  if (is.na(env)) env <- .otb_first_file(bin, env_names, windows)
  type <- if (!windows) "OTB" else if (!is.na(env) && grepl("[.]ps1$", env, ignore.case = TRUE)) {
    "OTB_STANDALONE_PS1"
  } else if (!is.na(env)) "OTB_BAT" else "OTB_EXE"
  data.frame(binDir = bin, baseDir = root, otbCmd = cli, envScript = env,
             launcher = launcher, installation_type = type,
             version = .otb_path_version(root), stringsAsFactors = FALSE)
}

.otb_search <- function(roots = NULL, maxdepth = 8L, quiet = TRUE, platform = .otb_platform()) {
  if (is.null(roots) || identical(roots, "default")) roots <- .otb_default_roots(platform)
  if (!is.character(roots) || anyNA(roots)) stop("OTB search locations must be character paths.", call. = FALSE)
  if (length(maxdepth) != 1L || is.na(maxdepth) || !is.finite(maxdepth) || maxdepth < 0 || maxdepth != as.integer(maxdepth)) {
    stop("`maxdepth` must be a non-negative integer.", call. = FALSE)
  }
  roots <- unique(path.expand(roots[nzchar(roots)]))
  roots[file.exists(roots) & !dir.exists(roots)] <- dirname(roots[file.exists(roots) & !dir.exists(roots)])
  roots <- roots[dir.exists(roots)]
  if (!length(roots)) return(.otb_empty_installations())
  if (!quiet) message("Searching OTB under: ", paste(roots, collapse = ", "))
  # Breadth-first traversal enforces the depth bound before descending and
  # handles spaces without shell parsing. Real paths break directory symlink cycles.
  queue <- roots
  depths <- rep(0L, length(roots))
  seen <- new.env(hash = TRUE, parent = emptyenv())
  rows <- list()
  while (length(queue)) {
    directory <- queue[1]
    depth <- depths[1]
    queue <- queue[-1]
    depths <- depths[-1]
    real <- normalizePath(directory, winslash = "/", mustWork = FALSE)
    if (exists(real, envir = seen, inherits = FALSE)) next
    assign(real, TRUE, envir = seen)
    row <- .otb_installation(directory, platform = platform)
    if (nrow(row)) rows[[length(rows) + 1L]] <- row
    if (depth >= maxdepth) next
    children <- list.dirs(directory, full.names = TRUE, recursive = FALSE)
    children <- children[!startsWith(basename(children), ".")]
    queue <- c(queue, children)
    depths <- c(depths, rep(depth + 1L, length(children)))
  }
  if (!length(rows)) return(.otb_empty_installations())
  out <- do.call(rbind, rows)
  keys <- if (identical(platform, "Windows")) tolower(out$binDir) else out$binDir
  out <- out[!duplicated(keys), , drop = FALSE]
  out <- out[order(tolower(out$binDir), out$binDir), , drop = FALSE]
  rownames(out) <- NULL
  out
}

.otb_descriptor <- function(table, index, platform = .otb_platform()) {
  row <- table[index, , drop = FALSE]
  list(exist = TRUE, pathOTB = row$binDir[[1]], binDir = row$binDir[[1]],
       otbRoot = row$baseDir[[1]], rootDir = row$baseDir[[1]],
       otbCmd = row$otbCmd[[1]], launcher = row$launcher[[1]],
       envScript = row$envScript[[1]], platform = platform,
       selected_version = row$version[[1]], version = table, version_tbl = table)
}

.otb_probe_version <- function(row, platform) {
  gili <- .otb_descriptor(row, 1L, platform)
  tryCatch({
    call <- .otb_process_call(gili, c("ReadImageInfo", "-help"))
    result <- .cli_run(call$command, call$args, call$env)
    text <- c(result$stdout, result$stderr)
    line <- grep("application, version [0-9]", text, value = TRUE)
    if (!length(line)) return(NA_character_)
    sub(".*application, version ([0-9]+([.][0-9]+)+).*", "\\1", line[1])
  }, error = function(e) NA_character_)
}

.otb_link_installation <- function(bin_OTB = NULL, root_OTB = NULL, type_OTB = NULL,
                                   searchLocation = NULL, ver_select = FALSE,
                                   quiet = TRUE, returnPaths = TRUE,
                                   platform = .otb_platform()) {
  if (!is.null(root_OTB) && is.null(bin_OTB)) bin_OTB <- file.path(root_OTB, "bin")
  installations <- if (!is.null(bin_OTB)) {
    if (!is.character(bin_OTB) || length(bin_OTB) != 1L || is.na(bin_OTB) || !nzchar(bin_OTB)) {
      stop("`bin_OTB` must be a non-empty path.", call. = FALSE)
    }
    .otb_installation(path.expand(bin_OTB), if (!is.null(root_OTB)) path.expand(root_OTB), platform)
  } else {
    .otb_search(searchLocation, quiet = quiet, platform = platform)
  }
  if (identical(installations, FALSE)) installations <- .otb_empty_installations()
  if (!is.null(type_OTB)) {
    if (!is.character(type_OTB) || anyNA(type_OTB)) stop("`type_OTB` must contain installation types.", call. = FALSE)
    installations <- installations[tolower(installations$installation_type) %in% tolower(type_OTB), , drop = FALSE]
  }
  if (!nrow(installations)) {
    if (!returnPaths) return(invisible(NULL))
    return(list(exist = FALSE, version = installations, version_tbl = installations))
  }
  if (identical(ver_select, TRUE) && nrow(installations) == 1L) ver_select <- FALSE
  if (identical(ver_select, TRUE)) {
    if (!interactive()) stop("Interactive OTB selection is unavailable; supply a numeric row index.", call. = FALSE)
    print(installations)
    ver_select <- suppressWarnings(as.numeric(readline("Choose an OTB installation: ")))
  }
  if (identical(ver_select, FALSE)) {
    for (i in which(is.na(installations$version))) {
      installations$version[i] <- .otb_probe_version(installations[i, , drop = FALSE], platform)
    }
    index <- .otb_newest_row(installations$version, installations$binDir)
  } else {
    if (!is.numeric(ver_select) || length(ver_select) != 1L || is.na(ver_select) ||
        !is.finite(ver_select) || ver_select != as.integer(ver_select) || ver_select < 1L || ver_select > nrow(installations)) {
      stop("`ver_select` must be FALSE, TRUE, or a valid numeric row index.", call. = FALSE)
    }
    index <- as.integer(ver_select)
  }
  descriptor <- .otb_descriptor(installations, index, platform)
  if (!quiet) message("Selected OTB: ", descriptor$otbRoot)
  if (!returnPaths) return(invisible(NULL))
  descriptor
}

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
