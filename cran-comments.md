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

Win-builder R-release, Windows Server 2022 x64, R 4.6.2 UCRT, on 2026-12-29:
0 errors, 0 warnings, 1 NOTE on the preceding archive (commit 57a8e90).
The NOTE concerned an explicit global assignment.

The revised implementation preserves the documented global=TRUE option.
Global folder exports are suppressed in CRAN package checks; normal sessions
retain the existing behavior. An explicit target environment is used for
assignment. Tests cover CRAN suppression, normal exports and existing bindings.
Latest local `R CMD check --as-cran`, with NOT_CRAN=false, on 2026-12-29:
0 errors, 0 warnings, 0 NOTES. Tests, examples, vignette rebuilds and both
PDF and HTML manual checks pass (2 minutes 11 seconds). Targeted project
regression tests with NOT_CRAN=true also pass. Updated GitHub and Win-builder
results remain pending.

Draft: updated platform checks, reverse-dependency results and final submission
checks remain pending.

## External software

OTB, GDAL, GRASS and SAGA are optional. Default checks use local fixtures;
explicit integration jobs exercise installed GIS tools and the documented
examples. Two platform-specific tests require Windows and are skipped on Linux.

## Reverse dependencies

Review current CRAN reverse dependencies and add the check results before
submission.
