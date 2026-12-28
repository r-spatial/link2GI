# OTB help queries may return a nonzero status with valid help text.
.otb_run_launcher_linux <- function(gili, args, env = NULL,
                                    stdout = FALSE, stderr = FALSE) {
  launcher <- gili$launcher
  if (is.null(launcher) || length(launcher) != 1L || is.na(launcher) || !file.exists(launcher)) {
    stop("OTB launcher not found (gili$launcher).", call. = FALSE)
  }
  result <- .cli_run(launcher, args = args, env = env,
                     echo_output = !isTRUE(stdout) && !isTRUE(stderr))
  if (isTRUE(stdout) || isTRUE(stderr)) {
    text <- c(if (isTRUE(stdout)) result$stdout, if (isTRUE(stderr)) result$stderr)
    if (result$status != 0L) attr(text, "status") <- result$status
    return(text)
  }
  .cli_stop_status(result, "OTB")
  invisible(result$status)
}

.otb_help_text <- function(gili, algo, param = NULL) {
  root <- .otb_root_from_gili(gili)
  txt <- .otb_run_launcher_linux(
    gili, args = c(algo, "-help", as.character(param)),
    env = .otb_env_linux(root), stdout = TRUE, stderr = TRUE
  )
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
