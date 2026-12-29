## Release

link2GI 0.7-5 fixes GIS discovery, OTB command handling, GRASS projection/vector
handling and project setup. Examples and regression tests were updated.

## Test environments

Local: Linux x86_64, R 4.6.2; OTB 9.1.1, GDAL 3.8.4, GRASS 8.3.2 and SAGA 9.3.1.
Windows, macOS, R-devel and OTB 10.0.0 results are pending the prepared CI runs.

## R CMD check results

Local `R CMD check --as-cran`, including the PDF manual and all four live GIS
integrations: 0 errors, 0 warnings, 3 NOTES. Tests: 764 assertions passed,
0 failures, 0 warnings, 2 Windows-only skips. Examples and vignette rebuilds pass.

Draft: online incoming checks remain pending because the local test environment
cannot reach CRAN. Finalize the platform and reverse-dependency results before
using this report for submission.

The local manual check builds the PDF successfully. The remaining NOTES are:

- renv cannot query CRAN in this network-restricted environment.
- An assignment to .GlobalEnv implements the documented, explicit global=TRUE
  option in initProj(). The default is FALSE; existing global bindings are
  preserved. This behavior has regression tests.
- HTML manual validation is skipped because HTML Tidy is not installed locally.

## External software

OTB, GDAL, GRASS and SAGA are optional. Default checks use local fixtures;
explicit integration jobs exercise installed GIS tools and the documented
examples. Two platform-specific tests require Windows and are skipped on Linux.

## Reverse dependencies

Review current CRAN reverse dependencies and add the check results before
submission.
