# Parse source files without evaluating them. Function-local helper names may
# repeat; package-level definitions must be unique regardless of load order.
source_definitions <- function(root) {
  files <- list.files(file.path(root, "R"), pattern = "[.][Rr]$", full.names = TRUE)
  if (!length(files)) stop("No R source files found under: ", root, call. = FALSE)
  definitions <- lapply(files, function(path) {
    expressions <- parse(path, keep.source = TRUE)
    refs <- attr(expressions, "srcref")
    found <- list()
    collect <- function(expr, line) {
      if (!is.call(expr)) return(invisible(NULL))
      if (as.character(expr[[1]])[1] %in% c("<-", "=") &&
          is.symbol(expr[[2]]) && is.call(expr[[3]]) &&
          identical(expr[[3]][[1]], as.name("function"))) {
        found[[length(found) + 1L]] <<- data.frame(
          name = as.character(expr[[2]]), file = path, line = line,
          stringsAsFactors = FALSE
        )
      } else if (identical(expr[[1]], as.name("{"))) {
        for (child in as.list(expr)[-1L]) collect(child, line)
      }
      invisible(NULL)
    }
    for (i in seq_along(expressions)) collect(expressions[[i]], as.integer(refs[[i]][1]))
    do.call(rbind, found)
  })
  result <- do.call(rbind, definitions)
  if (is.null(result)) stop("No function definitions found under: ", root, call. = FALSE)
  rownames(result) <- NULL
  result
}

check_source_hygiene <- function(root = ".") {
  definitions <- source_definitions(root)
  duplicate <- duplicated(definitions$name) | duplicated(definitions$name, fromLast = TRUE)
  if (any(duplicate)) {
    entries <- definitions[duplicate, ]
    stop("Duplicate package-level function definitions:\n",
         paste(paste0(entries$name, " (", entries$file, ":", entries$line, ")"), collapse = "\n"),
         call. = FALSE)
  }
  invisible(definitions)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  root <- if (length(args)) args[[1]] else "."
  definitions <- check_source_hygiene(root)
  message("Source check passed: ", nrow(definitions), " unique package-level functions.")
}
