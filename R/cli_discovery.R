# Discovery keeps diagnostic output separate from candidate executable paths.
.cli_valid_executables <- function(paths, platform = Sys.info()[["sysname"]]) {
  paths <- paths[!is.na(paths) & nzchar(paths)]
  paths <- paths[file.exists(paths) & !dir.exists(paths)]
  if (!identical(platform, "Windows")) paths <- paths[file.access(paths, 1L) == 0L]
  unique(file.path(normalizePath(dirname(paths), winslash = "/", mustWork = TRUE), basename(paths)))
}

.cli_find_executables <- function(roots, name, quiet = TRUE, platform = Sys.info()[["sysname"]]) {
  if (!is.character(roots) || anyNA(roots)) stop("Search roots must be character paths without NA.", call. = FALSE)
  roots <- unique(path.expand(roots[nzchar(roots)]))
  roots <- roots[dir.exists(roots)]
  paths <- unlist(lapply(roots, function(root) {
    result <- if (identical(platform, "Windows")) {
      .cli_run("where.exe", c("/R", root, name))
    } else {
      .cli_run("find", c(root, "(", "-type", "f", "-o", "-type", "l", ")", "-name", name, "-print"))
    }
    if (result$status != 0L && !quiet) message("Search under ", root, " returned status ", result$status,
                                             ": ", paste(result$stderr, collapse = "\n"))
    .cli_valid_executables(result$stdout, platform)
  }), use.names = FALSE)
  sort(unique(as.character(paths)))
}

.cli_version <- function(exe, label) {
  result <- .cli_run(exe, "--version")
  pattern <- paste0("(?i)\\b", label, "(?:\\s+version)?\\s*:?\\s*([0-9]+(?:[.][0-9]+)+)")
  text <- c(result$stdout, result$stderr)
  match <- regexec(pattern, text, perl = TRUE)
  values <- regmatches(text, match)
  values <- values[lengths(values) > 1L]
  if (!length(values)) return(NA_character_)
  values[[1]][2]
}

.cli_select_row <- function(paths, versions, ver_select = FALSE, quiet = TRUE, label = "GIS") {
  n <- length(paths)
  if (!n) stop("No valid ", label, " installation found.", call. = FALSE)
  if (identical(ver_select, TRUE) && n > 1L) {
    if (!interactive()) stop("Interactive selection is unavailable; supply a numeric row index.", call. = FALSE)
    print(data.frame(path = paths, version = versions))
    ver_select <- suppressWarnings(as.numeric(readline(paste0("Select ", label, " row: "))))
  } else if (identical(ver_select, TRUE)) ver_select <- FALSE
  if (identical(ver_select, FALSE)) {
    known <- !is.na(versions) & grepl("^[0-9]+([.][0-9]+)*$", versions)
    values <- versions
    values[!known] <- "0"
    numeric <- numeric_version(values)
    candidates <- which(numeric == max(numeric))
    index <- candidates[order(tolower(paths[candidates]), paths[candidates])][1]
  } else {
    if (!is.numeric(ver_select) || length(ver_select) != 1L || is.na(ver_select) ||
        !is.finite(ver_select) || ver_select != floor(ver_select) || ver_select < 1L || ver_select > n) {
      stop("`ver_select` must be FALSE, TRUE, or a valid numeric row index.", call. = FALSE)
    }
    index <- as.integer(ver_select)
  }
  if (!quiet) message("Selected ", label, ": ", paths[index])
  as.integer(index)
}
