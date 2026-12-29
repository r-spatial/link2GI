#' Inspect project presets and resolve library lists
#'
#' Read the YAML presets shipped with link2GI. References such as `@libs_full`
#' are expanded to package names. Unknown and cyclic references raise an error.
#' The function returns settings without modifying the installed configuration.
#' @param default Optional preset name; `NULL` returns all settings.
#' @param new_folder_list Optional custom settings list to add to the returned configuration.
#' @param new_folder_list_name Name for the custom settings list.
#' @return A settings list, or the complete configuration.
#' @md
#' @example inst/examples/project-workflow.R
#' @export
setup_default <- function(default = NULL, new_folder_list = NULL, new_folder_list_name = NULL) {
  config <- yaml::read_yaml(system.file("templates", "config-default-projects.yml", package = "link2GI"))
  if (!is.null(new_folder_list)) {
    if (!is.list(new_folder_list) || !is.character(new_folder_list_name) ||
        length(new_folder_list_name) != 1L || is.na(new_folder_list_name) || !nzchar(new_folder_list_name)) {
      stop("Supply a project settings list and a non-empty settings name.", call. = FALSE)
    }
    config[[new_folder_list_name]] <- new_folder_list
  }
  for (name in names(config)) {
    if (is.list(config[[name]]) && "libs" %in% names(config[[name]])) {
      config[[name]]$libs <- .project_resolve_libraries(config[[name]]$libs, config)
    }
  }
  if (is.null(default) || !is.null(new_folder_list)) return(config)
  if (!is.character(default) || length(default) != 1L || is.na(default) || !default %in% names(config)) {
    stop("Unknown project preset: ", paste(default, collapse = ", "), call. = FALSE)
  }
  config[[default]]
}

.project_resolve_libraries <- function(libs, config, seen = character()) {
  if (is.null(libs)) return(character())
  libs <- trimws(as.character(unlist(libs, use.names = FALSE)))
  if (anyNA(libs)) stop("Project library names must not contain NA.", call. = FALSE)
  out <- character()
  for (lib in libs[nzchar(libs)]) {
    if (startsWith(lib, "@")) {
      name <- substring(lib, 2L)
      if (!name %in% names(config)) stop("Unknown project library reference: ", lib, call. = FALSE)
      if (name %in% seen) stop("Cyclic project library reference: ", lib, call. = FALSE)
      out <- c(out, .project_resolve_libraries(config[[name]], config, c(seen, name)))
    } else out <- c(out, lib)
  }
  unique(out)
}

.project_require_optional <- function(package, feature) {
  if (!.project_library_available(package)) {
    stop(feature, " requires the optional package '", package,
         "'. Install it with install.packages('", package, "').", call. = FALSE)
  }
  invisible(TRUE)
}

.project_root <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)) {
    stop("`root_folder` must be a non-empty path.", call. = FALSE)
  }
  path <- path.expand(path)
  if (!grepl("^(/|[A-Za-z]:[/\\\\]|[/\\\\]{2})", path)) path <- file.path(getwd(), path)
  # Resolve the existing ancestor even when the project itself does not exist.
  # Otherwise symlinks and Windows short paths change after directory creation.
  suffix <- character()
  ancestor <- path
  while (!file.exists(ancestor) && !dir.exists(ancestor)) {
    parent <- dirname(ancestor)
    if (identical(parent, ancestor)) break
    suffix <- c(basename(ancestor), suffix)
    ancestor <- parent
  }
  ancestor <- normalizePath(ancestor, winslash = "/", mustWork = FALSE)
  if (length(suffix)) do.call(file.path, c(list(ancestor), as.list(suffix))) else ancestor
}

#' Calculate or create project directories
#'
#' Return named absolute paths. Trailing separators and repeated paths are
#' normalized; matching basenames receive parent-name prefixes.
#' @param root_folder Project root directory.
#' @param folders Relative subfolder paths.
#' @param create_folders If `FALSE`, only return paths and create no directories.
#' @return A named list of folder paths, for example `dirs$run` for `"data/run"`.
#' @aliases createFolder
#' @md
#' @example inst/examples/project-workflow.R
#' @export
createFolders <- function(root_folder, folders, create_folders = TRUE) {
  root_folder <- .project_root(root_folder)
  if (!is.logical(create_folders) || length(create_folders) != 1L || is.na(create_folders)) {
    stop("`create_folders` must be TRUE or FALSE.", call. = FALSE)
  }
  folders <- as.character(unlist(folders, use.names = FALSE))
  if (anyNA(folders)) stop("Folder paths must not contain NA.", call. = FALSE)
  folders <- sub("[/\\\\]+$", "", folders[nzchar(folders)])
  folders <- gsub("/+", "/", folders)
  paths <- unique(file.path(root_folder, folders))
  out <- as.list(paths)
  if (!length(out)) return(out)
  names(out) <- basename(paths)
  parents <- paths
  while (anyDuplicated(names(out))) {
    parents <- dirname(parents)
    duplicate <- duplicated(names(out)) | duplicated(names(out), fromLast = TRUE)
    names(out)[duplicate] <- paste(basename(parents)[duplicate], names(out)[duplicate], sep = "_")
    if (identical(parents, dirname(parents)) && anyDuplicated(names(out))) {
      names(out) <- make.unique(names(out), sep = "_")
      break
    }
  }
  if (isTRUE(create_folders)) {
    for (path in out) {
      if (!dir.exists(path) && !dir.create(path, recursive = TRUE, showWarnings = FALSE)) {
        stop("Could not create project directory: ", path, call. = FALSE)
      }
    }
  }
  out
}
#' Create a project scaffold
#'
#' Create folders, an RStudio project, configuration files and processing scripts.
#' The start script `src/main-control.R` finds the project root and sources
#' `src/functions/000_setup.R` once. Preset and additional packages are loaded;
#' missing project packages are installed by [setupProj()]. Use the `base` preset
#' for a minimal project needing only link2GI, yaml, and rprojroot.
#'
#' Git, renv and opening RStudio are opt-in. The optional packages renv and
#' rstudioapi are checked only when their features are requested. Existing
#' projects should use [setupProj()] rather than running this generator again.
#' @param root_folder Root directory of the new project.
#' @param folders Additional relative folders.
#' @param init_git Initialize Git when `TRUE`; disabled by default.
#' @param init_renv Initialize renv when `TRUE`; disabled by default.
#' @param code_subfolder Additional code directories. `src`, `src/functions`, and `src/configs` are always included.
#' @param global Export folder variables when `TRUE`. Suppressed during CRAN package checks; the returned path list is unaffected.
#' @param openproject Open the generated project using rstudioapi when `TRUE`.
#' @param newsession Open a new RStudio session; default `TRUE`.
#' @param standard_setup One of `base`, `baseSpatial`, `advancedSpatial`, or a custom YAML preset name. `NULL` selects `base`.
#' @param loc_name Optional site name within data, docs and temporary directories.
#' @param ymlFN YAML file for a custom preset.
#' @param appendlibs Additional package names; empty strings are ignored.
#' @param OpenFiles Reserved for RStudio project-template metadata.
#' @return A named list of project folder paths.
#' @md
#' @example inst/examples/project-workflow.R
#' @export
initProj <- function(root_folder = ".", folders = NULL, init_git = NULL, init_renv = NULL, code_subfolder = c("src", "src/functions",
                                                                                                              "src/configs"), global = FALSE, openproject = NULL, newsession = TRUE, standard_setup = "baseSpatial", loc_name = NULL,
                     ymlFN = NULL, appendlibs = NULL, OpenFiles = NULL) {
  root_folder <- .project_root(root_folder)
  wd <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  if (identical(wd, root_folder) || identical(file.path(wd, basename(wd)), root_folder)) {
    stop("initProj() must not be run from inside an existing project directory.\nUse setupProj(root_folder = getwd(), ...) instead.", call. = FALSE)
  }
  init_git <- isTRUE(init_git)
  init_renv <- isTRUE(init_renv)
  openproject <- isTRUE(openproject)
  if (init_renv) .project_require_optional("renv", "init_renv=TRUE")
  if (openproject) .project_require_optional("rstudioapi", "openproject=TRUE")
  if (is.null(standard_setup)) standard_setup <- "base"
  if (standard_setup %in% c("base", "baseSpatial", "advancedSpatial")) {
    settings <- setup_default(standard_setup)
  } else {
    if (is.null(ymlFN)) stop("Supply ymlFN for a custom project preset.", call. = FALSE)
    config <- yaml::read_yaml(ymlFN)
    settings <- if ("dataFolder" %in% names(config)) config else config[[standard_setup]]
    if (is.null(settings) && length(config) == 1L) settings <- config[[1]]
    if (!is.list(settings)) stop("The YAML file does not contain project settings.", call. = FALSE)
    settings$libs <- .project_resolve_libraries(settings$libs, config)
  }
  libs <- unique(c("link2GI", "yaml", "rprojroot", settings$libs, as.character(appendlibs)))
  libs <- trimws(libs)
  if (anyNA(libs)) stop("Project library names must not contain NA.", call. = FALSE)
  libs <- libs[nzchar(libs)]
  code_subfolder <- unique(c("src", "src/functions", "src/configs", settings$code_subfolder, code_subfolder))
  if (!is.null(loc_name) && (!is.character(loc_name) || length(loc_name) != 1L || is.na(loc_name))) {
    stop("`loc_name` must be a character scalar.", call. = FALSE)
  }
  if (identical(loc_name, "")) loc_name <- NULL
  group_folders <- function(group, entries) {
    parent <- if (is.null(loc_name)) group else file.path(group, loc_name)
    entries <- as.character(entries)
    children <- ifelse(entries == group, parent, file.path(parent, entries))
    c(parent, children)
  }
  project_folders <- unique(c(
    "data", "docs", "tmp", group_folders("data", settings$dataFolder),
    group_folders("docs", settings$docsFolder), group_folders("tmp", settings$tmpFolder),
    as.character(unlist(folders, use.names = FALSE))
  ))
  notes <- TRUE
  dirs <- setupProj(root_folder, folders = project_folders, code_subfolder = code_subfolder,
                    global = global, libs = libs, standard_setup = NULL)
  render <- function(template, destination) {
    brew::brew(system.file("templates", paste0(template, ".brew"), package = "link2GI"), destination)
  }
  render("rstudio_proj", file.path(root_folder, paste0(basename(root_folder), ".Rproj")))
  for (script in c("script_control", "pre-processing", "processing", "post-processing")) {
    filename <- if (script == "script_control") "main-control.R" else paste0(script, ".R")
    render(script, file.path(dirs$src, filename))
  }
  render("config-master-yml", file.path(dirs$configs, "config-master.yml"))
  render("script_setup", file.path(dirs$functions, "000_setup.R"))
  for (phase in c("pre-processing", "processing", "post-processing")) {
    render("yml", file.path(dirs$configs, paste0(phase, ".yml")))
  }
  render("readme", file.path(dirs$configs, "README.md"))
  if (init_git) {
    if (!dir.exists(file.path(root_folder, ".git"))) {
      result <- .cli_run("git", c("init", root_folder))
      .cli_stop_status(result, "Git initialization")
    }
    render("gitignore", file.path(root_folder, ".gitignore"))
  }
  if (init_renv) renv::init(root_folder)
  if (openproject) rstudioapi::openProject(file.path(root_folder, paste0(basename(root_folder), ".Rproj")), newSession = newsession)
  dirs
}
#' Reconstruct a project's directories and runtime setup
#'
#' Create or describe directories, load requested packages and optionally source
#' R helper functions into the calling environment. Helper errors stop startup
#' and identify the failing file. Missing requested packages are installed. Empty package
#' names are ignored. Explicit arguments take precedence over a selected preset.
#' @param root_folder Project root directory.
#' @param folders Relative subfolder paths.
#' @param code_subfolder Relative code subdirectories.
#' @param global Export folder variables when `TRUE`. Suppressed during CRAN package checks; the returned path list is unaffected.
#' @param libs Package names to load; NULL requests no packages unless supplied by a preset.
#' @param setup_script Bootstrap filename excluded from sourcing, preventing recursion.
#' @param fcts_folder Directory containing project helper functions.
#' @param source_functions Source helpers; defaults to TRUE when fcts_folder is supplied.
#' @param standard_setup Optional project preset.
#' @param create_folders FALSE calculates paths without creating directories.
#' @return A named list of folder paths.
#' @md
#' @example inst/examples/project-workflow.R
#' @export
setupProj <- function(root_folder = tempdir(), folders = c("data", "data/tmp"), code_subfolder = NULL, global = FALSE, libs = NULL,
                      setup_script = "000_setup.R", fcts_folder = NULL, source_functions = !is.null(fcts_folder), standard_setup = NULL, create_folders = TRUE) {
  if (!is.null(standard_setup)) {
    defaults <- setup_default(standard_setup)
    if (missing(code_subfolder)) code_subfolder <- defaults$code_subfolder
    if (missing(libs)) libs <- defaults$libs
    if (missing(global)) global <- isTRUE(defaults$global)
    if (missing(create_folders)) create_folders <- !identical(defaults$create_folders, FALSE)
    if (missing(folders)) {
      folders <- unique(c(file.path("data", defaults$dataFolder),
                           file.path("docs", defaults$docsFolder), "tmp"))
    }
  }
  # Add code folders to folders
  if (!is.null(code_subfolder)) {
    folders <- c(folders, code_subfolder)
  }
  # Create folders
  folders <- createFolders(root_folder, folders, create_folders = create_folders)
  # Canonical bootstrap aliases stay stable when extra folders share basenames.
  canonical <- c(src = "src", functions = "src/functions", configs = "src/configs")
  for (alias in names(canonical)) {
    path <- file.path(.project_root(root_folder), canonical[[alias]])
    index <- match(path, unlist(folders, use.names = FALSE))
    if (!is.na(index)) names(folders)[index] <- alias
  }
  # Set global environment if necessary
  if (global)
    makeGlobalVariable(names = names(folders), values = folders)
  # Load and install libraries
  loadLibraries(libs)
  # Source functions
  if (source_functions)
    sourceFunctions(fcts_folder, setup_script, envir = parent.frame())
  return(folders)
}
#' Assign named values to an environment
#'
#' Existing bindings in the target environment are preserved with a warning.
#' Exports to the global environment are suppressed during CRAN package checks.
#' @param names Names of the variables.
#' @param values Values corresponding to the names.
#' @param envir Target environment; the global environment by default.
#' @return Invisibly returns NULL.
#' @name makeGlobalVariable
#' @keywords internal
#' @examples
#' target <- new.env()
#' link2GI:::makeGlobalVariable("path_data", list("~/data"), envir = target)
#' target$path_data
makeGlobalVariable <- function(names, values, envir = globalenv()) {
  if (length(names) != length(values)) stop("Each global name needs one value.", call. = FALSE)
  if (!is.environment(envir)) stop("`envir` must be an environment.", call. = FALSE)
  checking <- nzchar(Sys.getenv("_R_CHECK_PACKAGE_NAME_"))
  not_cran <- identical(tolower(Sys.getenv("NOT_CRAN")), "true")
  if (checking && !not_cran && identical(envir, globalenv())) return(invisible(NULL))
  for (i in seq_along(names)) {
    if (exists(names[i], envir = envir, inherits = FALSE)) {
      warning("The variable ", names[i], " already exists in the target environment", call. = FALSE)
    } else {
      assign(names[i], values[[i]], envir = envir)
    }
  }
  invisible(NULL)
}
#' Extent folder list by git repository
#'
#' @description  Extent folder list by git repository and create subdirectories
#' according to default values.
#'
#' @param folders list of subfolders within the project directory.
#'
#' @name addGitFolders
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' addGitFolders(folders = c('data', 'data/tmp'), git_repository = 'myproject')
#' }
#'
addGitFolders <- function(folders, git_repository = NULL, git_subfolders = NULL) {
  if (is.null(git_subfolders)) {
    folders <- c(folders, git_repository)
  } else {
    folders <- c(folders, file.path(git_repository, git_subfolders))
  }
}
#' Load libraries and try to install missing ones
#'
#' @description  Load libaries in the R environment and try to install misssing
#' ones.
#'
#' @param libs  vector with the  names of libraries
#'
#' @return  List indicating which library has been loaded successfully.
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' link2GI:::loadLibraries(libs = c("link2GI"))
#' }
loadLibraries <- function(libs) {
  libs <- trimws(as.character(unlist(libs, use.names = FALSE)))
  if (anyNA(libs) || any(!grepl("^[A-Za-z][A-Za-z0-9.]*$", libs[nzchar(libs)]))) {
    stop("Project libraries must be R package names; resolve @references first.", call. = FALSE)
  }
  libs <- unique(libs[nzchar(libs)])
  previous <- options(install.packages.check.source = "no")
  on.exit(options(previous), add = TRUE)
  success <- vapply(libs, function(package) {
    if (!.project_library_available(package)) .project_install_library(package)
    if (!isTRUE(.project_load_library(package))) stop("Could not load project package: ", package, call. = FALSE)
    TRUE
  }, logical(1))
  as.list(success)
}

.project_library_available <- function(package) requireNamespace(package, quietly = TRUE)
.project_install_library <- function(package) utils::install.packages(package)
.project_load_library <- function(package) require(package, character.only = TRUE, quietly = TRUE, warn.conflicts = FALSE)

#' Source functions from standard or given directory
#'
#' @description  Source functions into the R environment located in a specified
#' folder.
#'
#' @param fcts_folder path of the folder holding the functions. All files in
#' this folder will be sourced at project start.
#'
#' @param envir Environment receiving the sourced helper definitions.
#' @param setup_script Exact bootstrap basename excluded from sourcing.
#' @return Invisibly, the sourced file paths. Errors identify the failing file.
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' helpers <- tempfile("project_helpers_")
#' dir.create(helpers)
#' writeLines("project_helper <- function() 42", file.path(helpers, "helper.R"))
#' target <- new.env()
#' link2GI:::sourceFunctions(helpers, setup_script = "000_setup.R", envir = target)
#' stopifnot(target$project_helper() == 42)
#' unlink(helpers, recursive = TRUE)
#' }
sourceFunctions <- function(fcts_folder, setup_script, envir = parent.frame()) {
  files <- list.files(fcts_folder, pattern = "[.][Rr]$", full.names = TRUE, recursive = TRUE)
  files <- files[basename(files) != setup_script]
  for (file in files) {
    tryCatch(sys.source(file, envir = envir), error = function(error) {
      stop("Failed to source project helper '", file, "': ", conditionMessage(error), call. = FALSE)
    })
  }
  invisible(files)
}
#' Saves data in rds format and adds a yaml metadata file.
#'
#' @description Saves data in rds format and saves metadata in a corresponding yaml file.
#'
#' @param variable name of the data variable to be saved.
#' @param file_path name and path of the rds file.
#' @param meta name of the metadata list.
#'
#' @return NULL
#'
#' @name saveEnvi
#' @export 
#' @examples
#' \dontrun{
#' a <- 1
#' meta <- list(a = 'a is a variable')
#' saveEnvi(a, file.path(tempdir(), 'test.rds'), meta)
#' }
#'
saveEnvi <- function(variable, file_path, meta) {
  saveRDS(variable, file_path)
  yaml::write_yaml(meta, paste0(tools::file_path_sans_ext(file_path), ".yaml"))
}
#' Create list of metadata from project environment.
#'
#' @description Create list of metadata from project environment.
#'
#' @param prj_name name of the project
#'
#' @return list of metadata.
#'
#' @name createMeta
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' createMeta(tempdir())
#' }
#'
createMeta <- function(prj_name) {
  meta <- list()
  meta$prj <- prj_name
  meta$git_commit <- system("git rev-parse HEAD", intern = TRUE)
  return(meta)
}
#' Load data from rds format and associated yaml metadata file.
#'
#' @description Load data from rds format and associated yaml metadata file.
#'
#' @param file_path name and path of the rds file.
#'
#' @return list of 2 containing data and metadata.
#'
#' @name loadEnvi
#' @export
#' @examples
#' \dontrun{
#' a <- 1
#' meta <- list(a = 'a is a variable')
#' saveEnvi(a, file.path(tempdir(), 'test.rds'), meta)
#' b <- loadEnvi(file.path(tempdir(), 'test.rds'))
#' }
#'
loadEnvi <- function(file_path) {
  dat <- readRDS(file_path)
  meta <- yaml::read_yaml(paste0(tools::file_path_sans_ext(file_path), ".yaml"))
  return(list(dat = dat, meta = meta))
}
#' Create files or scripts from templates
#'
#' @description Create files or scripts from brew templates supplied with the package.
#'
#' @param new_file name of the file to be created
#' @param template template to be used for the new file ('script_function', 'script_control')
#' @param template_path path to template to be used 
#' @param notes logical: include notes from the template in the file
#'
#' @return NULL
#'
#' @name createScript
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' createScript()
#' }
#'
createScript <- function(new_file = file.path(tempdir(), "tmp.R"), template = c("script_function", "script_control"), notes = TRUE,
                         template_path = system.file(sprintf("templates/%s.brew", template[1]), package = "link2GI")) {
  brew::brew(template_path, new_file)
}
