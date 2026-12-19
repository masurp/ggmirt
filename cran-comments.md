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
them, which takes several minutes. On CRAN the rendering matrix
(`tests/testthat/test-plots.R`) and the eight slowest test files are skipped to
keep the check time short. The complete suite runs on every push on GitHub
Actions. The example of `itemSurfacePlot()` is wrapped in `\donttest{}` because
it fits a two-dimensional model (20 s on win-builder).
