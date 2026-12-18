## Submission

This is a new submission.

## Test environments

* local macOS (aarch64), R 4.6.1
* GitHub Actions: macOS, Windows and Ubuntu with R release; Ubuntu with
  R devel and R oldrel-1
* win-builder: R devel and R release

## R CMD check results

0 errors | 0 warnings | 1 note

* New submission.

## Tests

The full test suite fits about 30 models and renders every plot for each of
them. On CRAN only the tests of the computations run; the rendering matrix
(`tests/testthat/test-plots.R`) is skipped there to keep the check time short.
It runs on every push on GitHub Actions.
