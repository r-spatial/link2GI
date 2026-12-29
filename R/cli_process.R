# Shared process boundary for the OTB and GDAL runners. Arguments stay as
# literal tokens until system2(); returned call metadata keeps unquoted tokens.

.cli_env <- function(env = NULL) {
  if (is.null(env) || !length(env)) return(stats::setNames(character(), character()))
  if (is.list(env)) {
    if (any(lengths(env) != 1L)) stop("Environment values must be scalars.", call. = FALSE)
    env <- unlist(env, use.names = TRUE)
  }
  if (!is.character(env)) stop("Environment must be a named character vector.", call. = FALSE)
  nms <- names(env)
  if (is.null(nms)) {
    if (anyNA(env) || any(!grepl("=", env, fixed = TRUE))) {
      stop("Unnamed environment entries must use NAME=VALUE.", call. = FALSE)
    }
    nms <- sub("=.*$", "", env)
    env <- stats::setNames(sub("^[^=]*=", "", env), nms)
  }
  if (anyNA(nms) || any(!grepl("^[A-Za-z_][A-Za-z0-9_]*$", nms)) || anyDuplicated(nms)) {
    stop("Environment names must be unique variable names.", call. = FALSE)
  }
  env[!is.na(env)]
}

.cli_quote <- function(x) {
  x <- as.character(x)
  safe <- nzchar(x) & grepl("^[A-Za-z0-9_./:=,+@%-]+$", x)
  if (identical(.Platform$OS.type, "windows")) safe[] <- FALSE
  x[!safe] <- shQuote(x[!safe])
  x
}

.cli_command <- function(command, args = character(), env = NULL) {
  if (!is.character(command) || length(command) != 1L || is.na(command) || !nzchar(command)) {
    stop("Process command must be a non-empty character scalar.", call. = FALSE)
  }
  env <- .cli_env(env)
  assignments <- paste0(names(env), "=", .cli_quote(unname(env)))
  if (!length(env)) assignments <- character()
  call <- paste(c(.cli_quote(command), .cli_quote(args)), collapse = " ")
  if (identical(.Platform$OS.type, "windows") && length(env)) {
    stop("Environment command previews require a platform-specific Windows wrapper.", call. = FALSE)
  }
  paste(c(assignments, call), collapse = " ")
}

.cli_run <- function(command, args = character(), env = NULL, echo_output = FALSE,
                     timeout = 0) {
  if (!is.character(command) || length(command) != 1L || is.na(command) || !nzchar(command)) {
    stop("Process command must be a non-empty character scalar.", call. = FALSE)
  }
  if (!is.character(args) || anyNA(args)) stop("Process arguments must be character tokens without NA.", call. = FALSE)
  env <- .cli_env(env)
  env_vec <- if (length(env)) paste0(names(env), "=", .cli_quote(unname(env))) else character()

  # system2() does not support arbitrary per-process environments on Windows.
  # Restore every changed variable even when process creation fails.
  if (identical(.Platform$OS.type, "windows") && length(env)) {
    previous <- Sys.getenv(names(env), unset = NA_character_, names = TRUE)
    on.exit({
      Sys.unsetenv(names(previous)[is.na(previous)])
      if (any(!is.na(previous))) do.call(Sys.setenv, as.list(previous[!is.na(previous)]))
    }, add = TRUE)
    do.call(Sys.setenv, as.list(env))
    env_vec <- character()
  }

  out_file <- tempfile("link2gi-stdout-")
  err_file <- tempfile("link2gi-stderr-")
  on.exit(unlink(c(out_file, err_file)), add = TRUE)
  launch_error <- NULL
  launch_warnings <- character()
  status <- tryCatch(
    withCallingHandlers(
      system2(command, args = .cli_quote(args), env = env_vec,
              stdout = out_file, stderr = err_file, timeout = timeout),
      warning = function(w) {
        launch_warnings <<- c(launch_warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      launch_error <<- conditionMessage(e)
      127L
    }
  )
  read_output <- function(path) {
    if (file.exists(path)) readLines(path, warn = FALSE) else character()
  }
  out <- read_output(out_file)
  err <- c(read_output(err_file), launch_error)
  if (status != 0L && !length(err)) {
    err <- if (length(launch_warnings)) launch_warnings else paste0("Process exited with status ", status, ": ", command)
  }
  if (isTRUE(echo_output)) {
    if (length(out)) writeLines(out)
    if (length(err)) writeLines(err, con = stderr())
  }
  list(status = as.integer(status), stdout = out, stderr = err,
       call = list(exe = command, args = args))
}

.cli_stop_status <- function(result, label) {
  if (identical(result$status, 0L)) return(invisible(result))
  detail <- utils::tail(c(result$stdout, result$stderr), 30L)
  message <- paste0(label, " failed with exit status ", result$status,
                    if (length(detail)) paste0(":\n", paste(detail, collapse = "\n")) else ".")
  stop(structure(list(message = message, call = NULL, status = result$status,
                      stdout = result$stdout, stderr = result$stderr,
                      command = result$call),
                 class = c("link2gi_process_error", "error", "condition")))
}
