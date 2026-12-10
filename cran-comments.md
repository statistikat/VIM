# VIM 7.5.1

Feature and bug-fix release. The version on CRAN is 7.3.1.

## Main changes since 7.3.1

* New `imputeCellGLoc()`: cellwise-robust estimation of location and scatter
  with a categorical mean structure, including imputation of missing
  categorical cells. `imputeCellMCD()` is deprecated and continues to work.
* New `tabiclImpute()` and `vimpute(method = "tabicl2")`. They need Python and
  the Python package `tabicl`, reached through `reticulate`. Both are optional
  (`SystemRequirements`, `reticulate` in `Suggests`). The check does not run
  Python: the example is in `\dontrun{}`, the unit tests use R doubles of the
  Python models, and the tests of the real models run only when the
  environment variable `VIM_TEST_TABICL` is set.
* `vimpute()` trains each variable's model on exactly the rows in which that
  variable was observed, in every sweep. This fixes three defects and changes
  imputed values.
* `gowerD()` and `kNN()`: a bug fix in the encoding of categorical variables
  (see "Reverse dependencies"), input validation, and a faster nearest-neighbour
  search.
* `hotdeck()` and `matchImpute()`: fixes in donor eligibility and donor order,
  input validation.

`NEWS.md` lists all changes under 7.4.0, 7.4.1, 7.5.0 and 7.5.1.

## Test environments

* local macOS Tahoe 26.0.1 (aarch64), R 4.5.2
* win-builder: R-devel (2026-12-09 r91045) and R-release (R 4.6.2), both
  Status: OK
* GitHub Actions: macOS-latest (R release), windows-latest (R release and
  devel), ubuntu-latest (R devel, release and oldrel-1)

## R CMD check results

0 errors | 0 warnings | 1 note (local only)

Checked on the release tarball, local macOS:

* `R CMD check --as-cran`: one note, "unable to verify current time", which
  comes from the test machine.
* `_R_CHECK_DEPENDS_ONLY_=true R CMD check` (all suggested packages hidden):
  Status: OK.

## Reverse dependencies

We checked 31 reverse dependencies (28 from CRAN, 3 from Bioconductor) with
`revdepcheck`, comparing VIM 7.3.1 and 7.5.1.

* **MAICtools 0.1.1 fails two of its tests with 7.5.1.** This is the effect of
  a bug fix. In 7.3.1 `gowerD()` encoded character columns, and unordered
  factors with different level orders, separately for donors and recipients.
  The same label could therefore get different codes in the two sets, and the
  categorical part of the Gower distance was wrong
  (<https://github.com/statistikat/VIM/issues/111>). MAICtools calls
  `VIM::kNN()` on a data frame with five character columns and compares the
  resulting weights with fixed numbers (`test-MAIC.R`, lines 38 and 49). With
  the corrected distance `kNN()` selects other donors, and the mean control
  weight is 0.45 instead of 0.50. We traced the difference to the commit that
  fixes the encoding: the commit before it reproduces the old values, the
  commit itself the new ones. The maintainer of MAICtools has been informed.
* clusterMI 1.6 could not be installed on the test machine with either VIM
  version (a Fortran runtime library is missing there). It lists VIM in
  `Suggests` only.
* No new problems in the other 29 packages.
