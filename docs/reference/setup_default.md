# Inspect project presets and resolve library lists

Read the YAML presets shipped with link2GI. References such as
`@libs_full` are expanded to package names. Unknown and cyclic
references raise an error. The function returns settings without
modifying the installed configuration.

## Usage

``` r
setup_default(
  default = NULL,
  new_folder_list = NULL,
  new_folder_list_name = NULL
)
```

## Arguments

- default:

  Optional preset name; `NULL` returns all settings.

- new_folder_list:

  Optional custom settings list to add to the returned configuration.

- new_folder_list_name:

  Name for the custom settings list.

## Value

A settings list, or the complete configuration.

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
