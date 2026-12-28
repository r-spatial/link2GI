# Normalize legacy and current command lists at a single boundary. Metadata is
# carried in attributes; a legacy list-valued $help is the only reserved entry.
.otb_key_pattern <- "[A-Za-z0-9_][A-Za-z0-9_.-]*"

.otb_normalize_cmd <- function(cmd, validate_required = TRUE) {
  stopifnot(is.list(cmd), length(cmd) > 0L)
  algo <- cmd[[1]]
  if (!is.character(algo) || length(algo) != 1L || is.na(algo) || !nzchar(algo)) {
    stop("The OTB algorithm must be a non-empty application name.", call. = FALSE)
  }
  params <- cmd[-1]
  legacy <- is.list(params[["help", exact = TRUE]])
  if (legacy) params$help <- NULL
  keys <- names(params)
  if (length(params) && (is.null(keys) || anyNA(keys) ||
      any(!grepl(paste0("^", .otb_key_pattern, "$"), keys)) || anyDuplicated(keys))) {
    stop("OTB parameter keys must be unique names without leading dashes.", call. = FALSE)
  }
  missing_legacy <- character()
  values <- list()
  for (k in keys) {
    v <- params[[k]]
    if (legacy && identical(v, "mandatory")) {
      missing_legacy <- c(missing_legacy, k)
      next
    }
    if (is.null(v) || !length(v)) next
    if (!is.atomic(v) || !is.null(dim(v)) || !(is.character(v) || is.numeric(v) || is.logical(v))) {
      stop("OTB parameter '", k, "' must contain atomic values.", call. = FALSE)
    }
    if (all(is.na(v))) next
    if (anyNA(v)) stop("OTB parameter '", k, "' mixes values with NA.", call. = FALSE)
    values[[k]] <- if (is.logical(v)) tolower(as.character(v)) else as.character(v)
  }

  spec <- attr(cmd, "otb_spec", exact = TRUE)
  if (!is.null(spec)) {
    if (!identical(attr(cmd, "otb_algo", exact = TRUE), algo)) {
      stop("The algorithm changed; rebuild the OTB command template.", call. = FALSE)
    }
    unknown <- setdiff(names(values), spec$key)
    if (length(unknown)) stop("Unknown OTB parameter(s): ", paste(unknown, collapse = ", "), call. = FALSE)
    for (k in intersect(names(values), spec$key)) {
      i <- match(k, spec$key)
      .otb_validate_value(k, values[[k]], spec[i, , drop = FALSE])
    }
    spec$active <- .otb_spec_active(spec, values)
    defaults <- attr(cmd, "otb_auto_defaults", exact = TRUE)
    inactive <- intersect(names(values), spec$key[!spec$active %in% TRUE])
    for (k in inactive) {
      if (!is.null(defaults[[k]]) && identical(values[[k]], defaults[[k]])) {
        values[[k]] <- NULL
      } else {
        stop("OTB parameter '", k, "' is inactive under the selected choices.", call. = FALSE)
      }
    }
    spec$required <- spec$mandatory & !spec$has_default & spec$active %in% TRUE
    required <- spec$key[spec$required]
    output <- attr(cmd, "otb_required_output", exact = TRUE)
    if (length(output)) {
      active_outputs <- .otb_output_keys(spec)
      output <- intersect(output, active_outputs)
      if (!length(output)) output <- utils::head(active_outputs, 1L)
      required <- union(required, output)
    }
    missing_legacy <- union(missing_legacy, setdiff(required, names(values)))
  }
  if (isTRUE(validate_required) && length(missing_legacy)) {
    stop("Missing required OTB parameter(s): ", paste(missing_legacy, collapse = ", "), call. = FALSE)
  }
  args <- unlist(lapply(names(values), function(k) c(paste0("-", k), values[[k]])), use.names = FALSE)
  list(algo = algo, params = values, args = as.character(args), spec = spec)
}

.otb_validate_value <- function(key, value, row) {
  fail <- function(message) stop("OTB parameter '", key, "' ", message, call. = FALSE)
  if (length(row$choices[[1]]) && (length(value) != 1L || !value %in% row$choices[[1]])) {
    fail(paste0("must be one of: ", paste(row$choices[[1]], collapse = ", ")))
  }
  if (isTRUE(row$has_pixel)) {
    if (!length(value) || length(value) > 2L) fail("expects a path and an optional pixel type.")
    pixel_types <- c("uint8", "uint16", "int16", "uint32", "int32", "float", "double",
                     "cint16", "cint32", "cfloat", "cdouble")
    if (length(value) == 2L && !value[2] %in% pixel_types) fail("has an unsupported pixel type.")
    return(invisible(NULL))
  }
  if (!grepl("list", row$type, fixed = TRUE) && length(value) != 1L) fail("expects a scalar value.")
  if (grepl("^(u?int)[0-9]*", row$type) && any(!grepl("^[+-]?[0-9]+$", value))) {
    fail("expects integer values.")
  }
  if (grepl("^(float|double)", row$type) && any(!is.finite(suppressWarnings(as.numeric(value))))) {
    fail("expects finite numeric values.")
  }
  if (identical(row$type, "boolean") && any(!tolower(value) %in% c("0", "1", "true", "false"))) {
    fail("expects true, false, 0 or 1.")
  }
  invisible(NULL)
}

.otb_result <- function(command, status, retRaster) {
  spec <- command$spec
  keys <- if (is.null(spec)) {
    names(command$params)[grepl("(^|[.])out($|[.])|^out(inv|matrix|xml)$", names(command$params))]
  } else {
    .otb_output_keys(spec)
  }
  keys <- intersect(keys, names(command$params))
  if (!length(keys)) return(invisible(status))
  paths <- vapply(keys, function(k) sub("\\?.*$", "", command$params[[k]][1]), character(1))
  missing <- paths[!file.exists(paths)]
  if (length(missing)) {
    stop("OTB reported success but output file(s) are missing: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  raster <- if (is.null(spec)) {
    grepl("[.](tif|tiff|vrt|img|jp2|png|jpe?g|mha|mhd|hdr|kea|nc)$", paths, ignore.case = TRUE)
  } else {
    spec$has_pixel[match(keys, spec$key)]
  }
  if (isTRUE(retRaster) && any(raster)) return(terra::rast(paths[which(raster)[1]]))
  unname(paths)
}
