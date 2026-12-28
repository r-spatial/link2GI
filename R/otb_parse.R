# R/otb_parse.R
# Public API: otb_capabilities(), otb_args_spec(), otb_required*(), otb_optional(),
#             otb_build_cmd(), otb_set_out(), otb_show()

# ------------------------ internal: empty df ---------------------------------

#' @noRd
.otb_empty_params_df <- function() {
  data.frame(
    key = character(0),
    missing = logical(0),
    mandatory = logical(0),
    type = character(0),
    has_pixel = logical(0),
    default = character(0),
    pixel_default = character(0),
    desc = character(0),
    stringsAsFactors = FALSE
  )
}

# ------------------------ internal: parse Parameters block --------------------

#' @noRd
.otb_parse_parameters_block <- function(txt) {
  
  if (!is.character(txt) || !length(txt)) return(.otb_empty_params_df())
  
  i0 <- grep("^\\s*Parameters\\s*:\\s*$", txt)
  if (!length(i0)) i0 <- grep("^\\s*Parameters\\s*:", txt)
  if (!length(i0)) return(.otb_empty_params_df())
  i0 <- i0[1]
  
  i1 <- grep("^\\s*(Examples\\s*:|Authors\\s*:|Limitations\\s*:|See also\\s*:)", txt)
  i1 <- i1[i1 > i0]
  i1 <- if (length(i1)) i1[1] - 1 else length(txt)
  
  if (i0 + 1 > i1) return(.otb_empty_params_df())
  
  block <- txt[(i0 + 1):i1]
  block <- block[nzchar(trimws(block))]
  if (!length(block)) return(.otb_empty_params_df())
  
  pat <- "^\\s*(MISSING\\s+)?(-[A-Za-z0-9_.-]+)\\s+<([^>]+)>\\s*(\\[[^\\]]+\\])?\\s+(.+?)\\s*$"
  
  m  <- regexec(pat, block, perl = TRUE)
  mm <- regmatches(block, m)
  mm <- mm[lengths(mm) > 0]
  if (!length(mm)) return(.otb_empty_params_df())
  
  rows <- lapply(mm, function(x) {
    
    missing <- !is.na(x[2]) && nzchar(x[2])
    key     <- sub("^-", "", x[3])
    type    <- trimws(x[4])
    bracket <- if (!is.na(x[5])) trimws(x[5]) else ""
    rest    <- trimws(x[6])
    
    has_pixel <- identical(bracket, "[pixel]")
    mandatory <- grepl("\\(mandatory\\s*[,)]", rest)
    
    def <- NA_character_
    if (grepl("default value is", rest, fixed = TRUE)) {
      def <- sub(".*default value is\\s*", "", rest)
      def <- sub("\\).*", "", def)
      def <- trimws(def)
      if (!nzchar(def)) def <- NA_character_
    }
    
    pixel_def <- NA_character_
    if (isTRUE(has_pixel) && !is.na(def)) {
      pixel_def <- def
      def <- NA_character_
    }
    
    data.frame(
      key = key,
      missing = missing,
      mandatory = mandatory,
      type = type,
      has_pixel = has_pixel,
      default = def,
      pixel_default = pixel_def,
      desc = rest,
      stringsAsFactors = FALSE
    )
  })
  
  df <- do.call(rbind, rows)
  rownames(df) <- NULL
  df
}

# Keep the OTB declaration (mandatory) separate from the values a caller still
# has to supply (required). Choice parents can themselves be conditional.
.otb_spec_from_params <- function(df) {
  if (!is.data.frame(df) || !nrow(df)) {
    stop("OTB help could not be parsed: no parameters found.", call. = FALSE)
  }
  if (anyDuplicated(df$key)) stop("OTB help contains duplicate parameter keys.", call. = FALSE)
  default <- df$default
  default[!is.na(default) & default %in% c("", "<NA>")] <- NA_character_
  if ("progress" %in% df$key) {
    i <- match("progress", df$key)
    if (is.na(default[i])) default[i] <- "false"
  }
  mandatory <- df$mandatory | df$missing
  has_default <- !is.na(default)
  spec <- data.frame(
    key = df$key, type = df$type, mandatory = mandatory,
    has_pixel = df$has_pixel, pixel_default = df$pixel_default,
    has_default = has_default, default = default,
    class = ifelse(mandatory, "mandatory",
                   ifelse(has_default, "optional_with_default", "optional")),
    desc = df$desc, stringsAsFactors = FALSE
  )
  spec$choices <- I(lapply(spec$desc, function(desc) {
    pattern <- "\\[[A-Za-z0-9_.-]+(/[A-Za-z0-9_.-]+)+\\]"
    hit <- regmatches(desc, regexpr(pattern, desc))
    if (!length(hit)) return(character())
    strsplit(sub("\\]$", "", sub("^\\[", "", hit)), "/", fixed = TRUE)[[1]]
  }))
  spec$parent <- spec$branch <- rep(NA_character_, nrow(spec))
  has_children <- vapply(spec$key, function(k) any(startsWith(spec$key, paste0(k, "."))), logical(1))
  selectors <- which(lengths(spec$choices) > 0L | (spec$type == "string" & has_children))
  for (i in seq_len(nrow(spec))) {
    candidates <- selectors[startsWith(spec$key[i], paste0(spec$key[selectors], "."))]
    candidates <- candidates[order(nchar(spec$key[candidates]), decreasing = TRUE)]
    for (j in candidates) {
      branch <- strsplit(substring(spec$key[i], nchar(spec$key[j]) + 2L), ".", fixed = TRUE)[[1]][1]
      if (!length(spec$choices[[j]]) || branch %in% spec$choices[[j]]) {
        spec$parent[i] <- spec$key[j]
        spec$branch[i] <- branch
        break
      }
    }
  }
  spec$active <- .otb_spec_active(spec)
  spec$required <- spec$mandatory & !spec$has_default & spec$active %in% TRUE
  spec
}

.otb_spec_active <- function(spec, values = list()) {
  active <- rep(NA, nrow(spec))
  # A choice parent is always shorter than its descendants.
  for (i in order(nchar(spec$key))) {
    parent <- spec$parent[i]
    if (is.na(parent)) {
      active[i] <- TRUE
      next
    }
    j <- match(parent, spec$key)
    selected <- values[[parent]]
    if (is.null(selected) || !length(selected) || all(is.na(selected))) selected <- spec$default[j]
    if (identical(active[j], FALSE)) {
      active[i] <- FALSE
    } else if (is.na(active[j]) || length(selected) != 1L || is.na(selected)) {
      active[i] <- NA
    } else {
      active[i] <- identical(as.character(selected), spec$branch[i])
    }
  }
  active
}

.otb_output_keys <- function(spec) {
  common <- c("out", "io.out", "out.xml", "outxml", "mode.vector.out")
  keys <- union(intersect(common, spec$key), spec$key[spec$has_pixel])
  keys[spec$active[match(keys, spec$key)] %in% TRUE]
}

# ------------------------ exported: capabilities ------------------------------

#' Retrieve OTB application capabilities (help text + parsed parameters)
#'
#' Calls the OTB application with `-help` and parses the `Parameters:` block
#' into a parameter table.
#'
#' @param algo Character scalar. OTB application name.
#' @param gili Optional list from [linkOTB()]. If `NULL`, [linkOTB()] is called.
#' @param include_param_help Logical. If `TRUE`, additionally queries
#'   `-help <param>` for each parameter and returns these blocks as a named list.
#'
#' @return A list with components:
#' - `text`: character vector of help lines.
#' - `params`: data.frame parsed from the `Parameters:` block.
#' - `param_help`: `NULL` or named list of character vectors (per-parameter help).
#'
#' @md
#' @rdname otb_api
#' @export
otb_capabilities <- function(algo, gili = NULL, include_param_help = FALSE)  {
  
  if (!is.character(algo) || length(algo) != 1L || is.na(algo) || !nzchar(algo)) {
    stop("`algo` must be a non-empty character scalar.")
  }
  if (is.null(gili)) gili <- link2GI::linkOTB()
  if (is.null(gili) || !isTRUE(gili$exist)) {
    stop("No valid OTB installation found (gili$exist is FALSE).")
  }
  
  sys <- Sys.info()[["sysname"]]
  
  if (identical(sys, "Windows")) {
    stop("Windows implementation not loaded in Linux-only phase.")
  }
  
  txt <- .otb_help_text(gili, algo)
  params <- .otb_parse_parameters_block(txt)
  if (!nrow(params)) {
    stop("OTB help could not be parsed for '", algo, "': no parameters found.\n",
         paste(utils::head(txt, 10L), collapse = "\n"), call. = FALSE)
  }
  
  help_list <- NULL
  if (isTRUE(include_param_help) && nrow(params)) {
    help_list <- stats::setNames(vector("list", nrow(params)), params$key)
    for (k in params$key) {
      out <- .otb_help_text(gili, algo, param = k)
      out <- unique(out)
      out <- out[nzchar(trimws(out))]
      help_list[[k]] <- out
    }
  }
  
  list(text = txt, params = params, param_help = help_list)
}

# ------------------------ exported: args spec --------------------------------

#' Return normalized OTB parameter spec for an application
#'
#' Normalizes the parsed parameter table (from [otb_capabilities()]) into a
#' stable schema used for command building.
#'
#' @param algo Character scalar. OTB application name.
#' @param gili Optional list from [linkOTB()]. If `NULL`, [linkOTB()] is called.
#'
#' @return A data.frame with (at least) the columns:
#' `key`, `type`, `mandatory`, `has_pixel`, `pixel_default`, `has_default`,
#' `default`, `class`, `desc`, `choices`, `parent`, `branch`, `active`, `required`.
#' `mandatory` records OTB's declaration; `required` identifies active parameters
#' without defaults. `active` reflects the default choices and can be `NA` if a
#' parent choice is unknown.
#'
#' @md
#' @rdname otb_api
#' @export
otb_args_spec <- function(algo, gili = NULL){
  
  caps <- otb_capabilities(algo, gili, include_param_help = FALSE)
  .otb_spec_from_params(caps$params)
}

# ------------------------ exported: required/optional/build/set_out/show ------

#' List active parameter keys that require a value
#'
#' Convenience accessor based on [otb_args_spec()].
#'
#' @param algo Character scalar. OTB application name.
#' @param gili Optional list from [linkOTB()].
#'
#' @return Character vector of active mandatory keys without defaults.
#'
#' @md
#' @rdname otb_api
#' @export
otb_required <- function(algo, gili = NULL)  {
  spec <- otb_args_spec(algo, gili)
  if (!is.data.frame(spec) || !nrow(spec)) return(character(0))
  spec$key[spec$required]
}

#' List mandatory parameter keys, optionally enforcing an output parameter
#'
#' Like [otb_required()], but can ensure that a best-effort output key is included.
#'
#' @param algo Character scalar. OTB application name.
#' @param gili Optional list from [linkOTB()].
#' @param enforce_output Logical. If `TRUE`, attempts to add an output key from a
#'   small set of common output parameter names (e.g. `"out"`, `"io.out"`).
#'
#' @return Character vector of required parameter keys (including output if enforced).
#'
#' @md
#' @rdname otb_api
#' @export
otb_required_with_output <- function(algo, gili = NULL, enforce_output = TRUE){
  spec <- otb_args_spec(algo, gili)
  if (!is.data.frame(spec) || !nrow(spec)) return(character(0))
  
  req <- spec$key[spec$required]
  
  if (isTRUE(enforce_output)) {
    out_present <- .otb_output_keys(spec)
    if (length(out_present)) req <- union(req, out_present[1])
  }
  
  req
}

#' List optional parameter keys and defaults
#'
#' Convenience accessor based on [otb_args_spec()]. Returns a named list of
#' optional parameters with `NA_character_` placeholders or default values.
#'
#' @param algo Character scalar. OTB application name.
#' @param gili Optional list from [linkOTB()].
#' @param with_defaults Logical. If `TRUE`, populate optional parameters with
#'   their default where available; otherwise use `NA_character_`.
#'
#' @return Named list of optional parameters.
#'
#' @md
#' @rdname otb_api
#' @export
otb_optional <- function(algo, gili = NULL, with_defaults = TRUE){
  spec <- otb_args_spec(algo, gili)
  
  opt <- spec[!spec$mandatory & spec$active %in% TRUE, , drop = FALSE]
  out <- stats::setNames(vector("list", nrow(opt)), opt$key)
  
  if (!nrow(opt)) return(out)
  
  for (i in seq_len(nrow(opt))) {
    k <- opt$key[i]
    d <- opt$default[i]
    out[[k]] <- if (isTRUE(with_defaults) && !is.na(d)) d else NA_character_
  }
  out
}


#' Build a command template for an OTB application
#'
#' Creates a command list suitable for [runOTB()], with mandatory parameters
#' in active choice branches present as `NA_character_` placeholders. In
#' `"defaults"` mode, mandatory parameters with defaults use those defaults and
#' optional parameters are included only when they have defaults. `"all_na"`
#' includes every active optional parameter as a placeholder.
#' The list carries an `otb_spec` attribute used by [runOTB()] to validate values
#' and re-evaluate choice branches after edits.
#'
#' @param algo Character scalar. OTB application name.
#' @param gili Optional list from [linkOTB()].
#' @param include_optional One of `"none"`, `"defaults"`, `"all_na"`.
#' @param require_output Logical. If `TRUE`, ensures that a best-effort output key
#'   placeholder exists if the application exposes one of the common output keys.
#'
#' @return A command list with `cmd[[1]] == algo` and named entries for parameters.
#'
#' @md
#' @rdname otb_api
#' @export
otb_build_cmd <- function(algo, gili = NULL,
                          include_optional = c("none", "defaults", "all_na"),
                          require_output = TRUE)  {
  include_optional <- match.arg(include_optional)
  
  spec <- otb_args_spec(algo, gili)
  .otb_cmd_from_spec(algo, spec, include_optional, require_output)
}

.otb_cmd_from_spec <- function(algo, spec, include_optional, require_output) {
  cmd <- list(algo)
  include <- spec$mandatory
  if (include_optional == "defaults") include <- include | spec$has_default
  if (include_optional == "all_na") include[] <- TRUE
  include <- include & spec$active %in% TRUE
  defaults <- list()
  for (i in which(include)) {
    k <- spec$key[i]
    value <- if (include_optional == "defaults" && spec$has_default[i]) spec$default[i] else NA_character_
    cmd[[k]] <- value
    if (!is.na(value)) defaults[[k]] <- value
  }
  output <- if (isTRUE(require_output)) utils::head(.otb_output_keys(spec), 1L) else character()
  for (k in output) if (is.null(cmd[[k]])) cmd[[k]] <- NA_character_
  attr(cmd, "otb_spec") <- spec
  attr(cmd, "otb_algo") <- algo
  attr(cmd, "otb_auto_defaults") <- defaults
  attr(cmd, "otb_required_output") <- output
  cmd
}


#' Show OTB help/spec summary for an application
#'
#' Prints a compact overview (help line count, parameter count) and the full
#' normalized parameter spec table.
#'
#' @param algo Character scalar. OTB application name.
#' @param gili Optional list from [linkOTB()].
#'
#' @return Invisibly returns a list with components `caps` and `spec`.
#'
#' @md
#' @rdname otb_api
#' @export
otb_show <- function(algo, gili = NULL){
  caps <- otb_capabilities(algo, gili, include_param_help = FALSE)
  spec <- otb_args_spec(algo, gili)
  
  cat("\n[OTB] ", algo, "\n", sep = "")
  cat("Help lines: ", length(caps$text), "\n", sep = "")
  cat("Parameters parsed: ", nrow(spec), "\n\n", sep = "")
  
  if (nrow(spec)) {
    print(spec, row.names = FALSE)
  } else {
    cat("(No parameters parsed from help output.)\n")
  }
  
  invisible(list(caps = caps, spec = spec))
}

#' Set an output parameter path in a command list
#'
#' Updates `cmd[[key]]` to a normalized output path. If the parameter is pixel-typed
#' (`[pixel]` in OTB help), the value is set as `c(path, pixel_type)`.
#'
#' This function performs basic checks on directory existence and overwrite policy.
#'
#' @param cmd Command list as produced by [otb_build_cmd()].
#' @param gili Optional list from [linkOTB()]. If `NULL`, [linkOTB()] is called.
#' @param key Character scalar. Output parameter key to set (default `"out"`).
#' @param path Character scalar. Output file path.
#' @param pixel_type Optional character scalar pixel type (e.g. `"float"`). Only used
#'   if the output parameter is pixel-typed; if `NULL`, uses the pixel default from spec
#'   or `"float"` as fallback.
#' @param overwrite Logical. If `FALSE`, error if the file already exists.
#' @param create_dir Logical. If `TRUE`, create the output directory if missing.
#'
#' @return The modified command list.
#'
#' @md
#' @rdname otb_api
#' @export
otb_set_out <- function(cmd, gili = NULL, key = "out", path,
                        pixel_type = NULL,
                        overwrite = TRUE,
                        create_dir = TRUE)  {
  
  if (!is.list(cmd) || !length(cmd)) stop("`cmd` must be a non-empty list.")
  if (!is.character(key) || length(key) != 1 || is.na(key) || !nzchar(key)) stop("`key` must be a non-empty character scalar.")
  if (!is.character(path) || length(path) != 1 || is.na(path) || !nzchar(path)) stop("`path` must be a non-empty character scalar.")
  
  algo <- cmd[[1]]
  if (!is.character(algo) || length(algo) != 1 || is.na(algo) || !nzchar(algo)) {
    stop("`cmd[[1]]` must be the OTB algorithm name (character scalar).")
  }
  
  if (!(key %in% names(cmd))) {
    stop("[otb_set_out] Output key not present in command: ", key)
  }
  spec <- attr(cmd, "otb_spec", exact = TRUE)
  if (is.null(spec)) spec <- otb_args_spec(algo, gili)
  i <- match(key, spec$key)
  if (is.na(i)) stop("[otb_set_out] Output key not present in spec: ", key)
  if (!isTRUE(spec$has_pixel[i]) && !key %in% .otb_output_keys(spec)) {
    stop("[otb_set_out] Parameter is not a recognized output: ", key)
  }
  if (!is.null(pixel_type) && (!is.character(pixel_type) || length(pixel_type) != 1L || is.na(pixel_type))) {
    stop("`pixel_type` must be a character scalar.", call. = FALSE)
  }
  if (isTRUE(spec$has_pixel[i])) {
    if (is.null(pixel_type) || !nzchar(pixel_type)) pixel_type <- spec$pixel_default[i]
    if (is.na(pixel_type) || !nzchar(pixel_type)) pixel_type <- "float"
    .otb_validate_value(key, c(path, pixel_type), spec[i, , drop = FALSE])
  }
  
  out_path <- normalizePath(path, mustWork = FALSE)
  dirp <- dirname(out_path)
  
  if (isTRUE(create_dir) && !dir.exists(dirp)) {
    dir.create(dirp, recursive = TRUE, showWarnings = FALSE)
  }
  if (!dir.exists(dirp)) stop("Output directory does not exist: ", dirp)
  
  if (!isTRUE(overwrite) && file.exists(out_path)) {
    stop("Output file exists and overwrite=FALSE: ", out_path)
  }
  
  out_path <- file.path(normalizePath(dirp, mustWork = TRUE), basename(out_path))
  if (isTRUE(spec$has_pixel[i])) {
    cmd[[key]] <- c(out_path, pixel_type)
  } else {
    cmd[[key]] <- out_path
  }
  
  cmd
}

# Footer
# - Neu-Workflow (C): Linux-only Phase -> Windows stop() in capabilities.
# - Alle Parser/Spec-Funktionen hängen an .otb_help_text() (launcher+env).
# - Keine Abhängigkeit von parseOTBFunction/parseOTBAlgorithms nötig.
