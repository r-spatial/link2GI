# Source functions from standard or given directory

Source functions into the R environment located in a specified folder.

## Usage

``` r
sourceFunctions(fcts_folder, setup_script, envir = parent.frame())
```

## Arguments

- fcts_folder:

  path of the folder holding the functions. All files in this folder
  will be sourced at project start.

- setup_script:

  Exact bootstrap basename excluded from sourcing.

- envir:

  Environment receiving the sourced helper definitions.

## Value

Invisibly, the sourced file paths. Errors identify the failing file.

## Examples

``` r
if (FALSE) { # \dontrun{
# sourceFunctions(fcts_folder = '~/project/src/fcts')
} # }
```
