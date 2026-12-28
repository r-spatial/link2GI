# Create a project scaffold

Create folders, an RStudio project, configuration files and processing
scripts. The start script `src/main-control.R` finds the project root
and sources `src/functions/000_setup.R` once. Preset and additional
packages are loaded; missing project packages are installed by
[`setupProj()`](https://r-spatial.github.io/link2GI/reference/setupProj.md).
Use the `base` preset for a minimal project needing only link2GI, yaml,
and rprojroot.

## Usage

``` r
initProj(
  root_folder = ".",
  folders = NULL,
  init_git = NULL,
  init_renv = NULL,
  code_subfolder = c("src", "src/functions", "src/configs"),
  global = FALSE,
  openproject = NULL,
  newsession = TRUE,
  standard_setup = "baseSpatial",
  loc_name = NULL,
  ymlFN = NULL,
  appendlibs = NULL,
  OpenFiles = NULL
)
```

## Arguments

- root_folder:

  Root directory of the new project.

- folders:

  Additional relative folders.

- init_git:

  Initialize Git when `TRUE`; disabled by default.

- init_renv:

  Initialize renv when `TRUE`; disabled by default.

- code_subfolder:

  Additional code directories. `src`, `src/functions`, and `src/configs`
  are always included.

- global:

  Export folder variables when `TRUE`.

- openproject:

  Open the generated project using rstudioapi when `TRUE`.

- newsession:

  Open a new RStudio session; default `TRUE`.

- standard_setup:

  One of `base`, `baseSpatial`, `advancedSpatial`, or a custom YAML
  preset name. `NULL` selects `base`.

- loc_name:

  Optional site name within data, docs and temporary directories.

- ymlFN:

  YAML file for a custom preset.

- appendlibs:

  Additional package names; empty strings are ignored.

- OpenFiles:

  Reserved for RStudio project-template metadata.

## Value

A named list of project folder paths.

## Details

Git, renv and opening RStudio are opt-in. The optional packages renv and
rstudioapi are checked only when their features are requested. Existing
projects should use
[`setupProj()`](https://r-spatial.github.io/link2GI/reference/setupProj.md)
rather than running this generator again.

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
