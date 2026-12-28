documentation_topics <- c(
  "linkOTB", "otb_api", "parseOTBAlgorithms", "parseOTBFunction", "runOTB",
  "runOTB_isolated", "gdal_context", "gdal_context_from_link", "run_gdal",
  "gdal_fingerprint", "gdal_help", "gdal_skeleton", "gdal_build_args",
  "findOTB", "setup_default", "createFolders", "initProj", "setupProj", "linkGDAL", "sf2gvec", "gvec2sf"
)

documentation_example <- function(name) {
  path <- system.file("examples", paste0(name, ".R"), package = "link2GI")
  if (!nzchar(path)) stop("Missing installed example: ", name)
  env <- new.env(parent = baseenv())
  invisible(capture.output(sys.source(path, envir = env)))
  env
}

cleanup_documentation_example <- function(env) {
  if (exists("grass_workdir", envir = env, inherits = FALSE)) unlink(env$grass_workdir, recursive = TRUE)
  if (exists("workdir", envir = env, inherits = FALSE)) unlink(env$workdir, recursive = TRUE)
  if (exists("edge_paths", envir = env, inherits = FALSE)) unlink(env$edge_paths)
  if (exists("project_example", envir = env, inherits = FALSE) && !is.null(env$project_example)) {
    unlink(env$project_example$root, recursive = TRUE)
  }
}

documentation_rd <- function(topic) {
  source <- system.file("man", paste0(topic, ".Rd"), package = "link2GI")
  if (nzchar(source)) return(tools::parse_Rd(source))
  tools::Rd_db("link2GI")[[paste0(topic, ".Rd")]]
}

execute_documentation_rd <- function(topic) {
  rd <- documentation_rd(topic)
  if (is.null(rd)) stop("Missing help topic: ", topic)
  path <- tempfile(fileext = ".R")
  on.exit(unlink(path), add = TRUE)
  tools::Rd2ex(rd, out = path)
  expressions <- parse(path)
  if (!length(expressions)) stop("Missing executable examples: ", topic)
  env <- new.env(parent = asNamespace("link2GI"))
  on.exit(cleanup_documentation_example(env), add = TRUE)
  invisible(capture.output(eval(expressions, envir = env)))
  invisible(TRUE)
}
