# Reconstruct a project's directories and runtime setup

Create or describe directories, load requested packages and optionally
source R helper functions into the calling environment. Helper errors
stop startup and identify the failing file. Missing requested packages
are installed. Empty package names are ignored. Explicit arguments take
precedence over a selected preset.

## Usage

``` r
setupProj(
  root_folder = tempdir(),
  folders = c("data", "data/tmp"),
  code_subfolder = NULL,
  global = FALSE,
  libs = NULL,
  setup_script = "000_setup.R",
  fcts_folder = NULL,
  source_functions = !is.null(fcts_folder),
  standard_setup = NULL,
  create_folders = TRUE
)
```

## Arguments

- root_folder:

  Project root directory.

- folders:

  Relative subfolder paths.

- code_subfolder:

  Relative code subdirectories.

- global:

  Export folder variables when TRUE.

- libs:

  Package names to load; NULL requests no packages unless supplied by a
  preset.

- setup_script:

  Bootstrap filename excluded from sourcing, preventing recursion.

- fcts_folder:

  Directory containing project helper functions.

- source_functions:

  Source helpers; defaults to TRUE when fcts_folder is supplied.

- standard_setup:

  Optional project preset.

- create_folders:

  FALSE calculates paths without creating directories.

## Value

A named list of folder paths.

## Examples

``` r
# Inspect the preset and calculate paths without creating directories.
settings <- link2GI::setup_default("advancedSpatial")
print(utils::head(settings$libs))
#> [1] "yaml"      "rprojroot" "here"      "fs"        "lubridate" "sf"
preview_root <- tempfile("link2gi folder preview ")
folder_preview <- link2GI::createFolders(
  preview_root, folders = c("data/run", "docs/figures"), create_folders = FALSE
)
print(names(folder_preview))
#> [1] "run"     "figures"

# The base preset needs only link2GI, yaml and rprojroot.
project_example <- NULL
if (requireNamespace("rprojroot", quietly = TRUE)) {
  project_example <- local({
    root <- tempfile("link2gi base project ")
    dirs <- link2GI::initProj(
      root_folder = root, standard_setup = "base", appendlibs = character(),
      folders = c("extra/configs", "extra/functions"),
      init_git = FALSE, init_renv = FALSE, openproject = FALSE
    )
    # Opening the generated .Rproj in RStudio normally sets this directory.
    previous <- getwd()
    on.exit(setwd(previous), add = TRUE)
    setwd(root)
    env <- new.env(parent = globalenv())
    sys.source(file.path(root, "src", "main-control.R"), envir = env)
    list(root = root, dirs = dirs, config = env$config_master)
  })
  print(names(project_example$dirs))
}
#>  [1] "data"            "docs"            "tmp"             "source"
#>  [5] "results"         "clean"           "run"             "figures"
#>  [9] "extra_configs"   "extra_functions" "src"             "functions"
#> [13] "configs"
```
