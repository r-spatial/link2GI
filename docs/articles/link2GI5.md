# Create reproducible project structures in link2GI

[`initProj()`](https://r-spatial.github.io/link2GI/reference/initProj.md)
creates a project once. The generated `src/main-control.R` finds the
RStudio project root, reads the master YAML, and sources `000_setup.R`
once.
[`setupProj()`](https://r-spatial.github.io/link2GI/reference/setupProj.md)
reconstructs directories and runtime settings for an existing project.
Creating a project again from its current working directory raises an
error; it does not intentionally create a nested copy.

## A complete executable lifecycle

The example below is also used in the function help and tests. It first
computes folder paths without creating them, then generates and starts a
minimal project in a temporary directory. In normal use, open the
generated `.Rproj` file and run `src/main-control.R`. The example
temporarily changes the working directory to simulate opening that
project, and restores it on exit.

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

`dirs$run` points to the `data/run` directory.
`createFolders(..., create_folders=FALSE)` returns paths without
creating directories. Trailing slashes and repeated folder requests do
not create duplicate entries. For matching basenames such as `data/raw`
and `docs/raw`, names include their parents (`data_raw` and `docs_raw`).

## Packages and optional features

The `base` preset needs link2GI, yaml and rprojroot. The spatial presets
request additional packages listed by
[`setup_default()`](https://r-spatial.github.io/link2GI/reference/setup_default.md).
References such as `@libs_full` are expanded before package loading and
before the bootstrap script is written. Unknown or cyclic references
raise an error. Empty package names are ignored.

[`setupProj()`](https://r-spatial.github.io/link2GI/reference/setupProj.md)
loads requested libraries and installs missing ones. Additional
`appendlibs` are preserved when a preset is selected. Install the
required packages before working offline; project generation does not
pin package versions automatically.

Git and renv initialization are disabled by default. `init_git=TRUE`
requires the Git executable. `init_renv=TRUE` requires the optional renv
package, while `openproject=TRUE` requires rstudioapi and an available
RStudio API. These packages are not needed merely to load link2GI or to
create a base project.

## Generated files

| Path                            | Purpose                                                                                                                            |
|:--------------------------------|:-----------------------------------------------------------------------------------------------------------------------------------|
| `src/main-control.R`            | Project entry point; locates the root and reads master configuration.                                                              |
| `src/functions/000_setup.R`     | Defines relative folders and libraries and calls [`setupProj()`](https://r-spatial.github.io/link2GI/reference/setupProj.md) once. |
| `src/configs/config-master.yml` | Optional GIS search paths and processing switches.                                                                                 |
| `src/pre-processing.R`          | Reads `config_preprocessing`.                                                                                                      |
| `src/processing.R`              | Reads `config_processing`.                                                                                                         |
| `src/post-processing.R`         | Reads `config_postprocessing`.                                                                                                     |

The phase scripts preserve `config_master`. YAML search locations are
paths or `null`; YAML does not execute strings containing R function
calls.

## Customization

Use `folders` and `appendlibs` in the initial
[`initProj()`](https://r-spatial.github.io/link2GI/reference/initProj.md)
call to extend a preset. After project creation, edit `appendpaths` and
`appendlibs` in `main-control.R` or the generated settings. Additional
libraries and paths are merged with the preset rather than silently
discarded. `loc_name` creates site-specific folders below data, docs and
temporary directories.

For a custom YAML preset, provide its name with `standard_setup` and its
file with `ymlFN`. A configuration may contain a named preset or a
single settings list. Keep data and code paths relative to the project
root.

Additional folders may share basenames with `src/functions` or
`src/configs`; the bootstrap aliases remain stable. Only R helper files
are sourced into the calling environment. A helper error stops startup
and includes the file name. With `global=TRUE`, folder variables are
scalar paths; inherited R functions such as
[`raw()`](https://rdrr.io/r/base/raw.html) do not block those exports.
Existing global bindings are kept and reported with a warning.
