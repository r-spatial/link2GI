## Release

link2GI 0.7-5 fixes GIS discovery, OTB command handling, GRASS projection/vector
handling and project setup. Examples and regression tests were updated.

## Test environments

Local: Linux x86_64, R 4.6.2; OTB 9.1.1, GDAL 3.8.4, GRASS 8.3.2 and SAGA 9.3.1.
GitHub Actions on 2026-12-29, commit 4f3c675: all eight jobs passed, covering
Linux release/devel, Windows release, macOS 26 Intel release, and OTB 9.1.1/10.0.0
on Linux and Windows. The Linux OTB 9.1.1 job also checks GDAL, GRASS and SAGA.
Run: https://github.com/r-spatial/link2GI/actions/runs/52495729173

## R CMD check results

Local `R CMD check --as-cran`, including the PDF manual and all four live GIS
integrations: 0 errors, 0 warnings, 4 NOTES. Tests: 798 assertions passed,
0 failures, 0 warnings, 2 Windows-only skips. Examples and vignette rebuilds pass.
The complete check also passes with a symlinked temporary directory, including
project creation, canonical bootstrap aliases and the generated project startup.

The successful CI online integration check reports 0 errors, 0 warnings and
2 NOTES: the explicit global assignment below, and HTTP 502 from the OSGeo4W
Trac URL. The installation article now links to the reachable official OSGeo
project page. Recheck that documentation-only change online before submission.

Draft: reverse-dependency results and final submission checks remain pending.

The local manual check builds the PDF successfully. The remaining NOTES are:

- renv cannot query CRAN in this network-restricted environment.
- An assignment to .GlobalEnv implements the documented, explicit global=TRUE
  option in initProj(). The default is FALSE; existing global bindings are
  preserved. This behavior has regression tests.
- HTML manual validation is skipped because HTML Tidy is not installed locally.
- The gdal_context example slightly exceeds the 5-second combined CPU threshold
  locally (about 5 seconds CPU, under 5 seconds elapsed).

## External software

OTB, GDAL, GRASS and SAGA are optional. Default checks use local fixtures;
explicit integration jobs exercise installed GIS tools and the documented
examples. Two platform-specific tests require Windows and are skipped on Linux.

## Reverse dependencies

Review current CRAN reverse dependencies and add the check results before
submission.
