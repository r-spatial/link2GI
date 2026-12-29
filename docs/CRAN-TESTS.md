# Release tests for link2GI 0.7-5

Install all DESCRIPTION Imports/Suggests and the development tool
`rcmdcheck` in the R library used for testing. The checker reports
missing packages before building and does not install anything. An
optional project-local test library at `.cran-check/library` is
prepended to the R library search path; it is excluded from Git and
package archives.

``` sh
Rscript --vanilla tools/check-cran.R --preflight
Rscript --vanilla tools/check-cran.R
```

The default run builds the source archive, runs `R CMD check --as-cran`,
and stores results under `.cran-check/`. Add `--manual` to check the PDF
manual (requires LaTeX/pdflatex); install HTML Tidy for HTML manual
validation. The checker preserves its library paths in child processes
and uses an empty R startup profile. Review every NOTE before
submission. For a network-restricted preliminary run, add `--offline`;
this disables remote incoming and system-clock checks and is not final
submission validation.

For live GIS tests, install OTB, GDAL, GRASS/rgrass and SAGA:

``` sh
Rscript --vanilla tools/check-cran.R --integration --otb-bin=/path/to/OTB/bin
```

Paths on PATH are detected; `--gdal-bin`, `--grass-bin`, and
`--saga-bin` override them. `--otb-root` finds the launcher in an
extracted OTB distribution. A subset is possible, for example
`--integration=otb`. Requested missing tools stop the check instead of
silently skipping the integration tests.

CI checks R release on Linux, Windows and macOS 26 Intel, plus R devel
on Linux. Separate integration jobs use official OTB 9.1.1 and 10.0.0
binaries on Linux and Windows; the Linux 9.1.1 job also runs the GDAL,
GRASS and SAGA tests. macOS currently runs the fixture checks. The
explicit Intel runner avoids the ARM capacity shortage reported for the
previous macOS job; see the [supported GitHub runner
labels](https://docs.github.com/en/actions/how-tos/write-workflows/choose-where-workflows-run/choose-the-runner-for-a-job).

Before submission: collect successful platform results, run an online
incoming check and the manual check, review reverse dependencies, and
finalize `cran-comments.md`. Push, submission and publication are
separate steps.

CI configuration follows the [r-lib check
workflow](https://github.com/r-lib/actions/blob/v2/examples/check-standard.yaml).
OTB archives come from the [official package
index](https://www.orfeo-toolbox.org/packages/).

Submission requirements: [CRAN Repository
Policy](https://cran.r-project.org/web/packages/policies.html).
