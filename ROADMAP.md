# Roadmap

Ideas for improving `ggmirt`, in descending order of priority. Completed items
are ticked and described in [NEWS.md](https://masurp.github.io/ggmirt/news/index.html).

## High priority

- [x] **1. Multiple-group models and DIF plots.** Curves, locations, persons and
      fit by group; `difPlot()` for the size of DIF.
- [x] **2. Empirical vs. model-implied curves.** `tracePlot(empirical = TRUE)`.
- [x] **3. Confidence bands and intervals.** `ci = TRUE` in all plots of curves
      and item locations.
- [ ] **4. CRAN release.** Set up GitHub Actions (`R CMD check` on several
      platforms) first. The vignettes' figures also need to shrink: the
      installed package has 12.7 MB, CRAN expects about 5 MB at most.

## Medium priority

- [x] **5. Local dependence plot.** `localDepPlot()` with Q3 and LD.
- [x] **6. More item fit statistics.** S-X2, X2, G2 and PV-Q1 in `itemfitPlot()`,
      with adjusted p-values and RMSEA.
- [ ] **7. Exported tidy data functions.** Polished versions of the internal
      helpers `trace_data()`, `info_data()`, `score_data()`, `location_data()`.
- [x] **8. Expected item score curves.** `itemScorePlot()`; done as part of 1.
- [ ] **9. Item parameter plot and table.** Discrimination and difficulty with
      intervals, plus a publication-ready table of parameters and fit.
- [ ] **10. General model comparison.** More than two models in
      `testInfoCompare()`; trace lines of several models (1PL, 2PL, 3PL) overlaid.

## Lower priority

- [ ] **11. More multidimensional support.** Information surfaces, contours, a
      loading plot, curves for one dimension with the others held fixed.
- [ ] **12. Person-level plots.** Theta with standard errors (caterpillar plot),
      person response curves, reliable change via `RCI()`.
- [ ] **13. Score conversion plot.** Sum scores to theta with standard errors.
- [ ] **14. Short-form helper.** Information and reliability as items are dropped.
- [ ] **15. Consistent interface.** The same `color`, `items` and `theta_range`
      arguments throughout; possibly `autoplot()` methods.
- [ ] **16. Fewer dependencies.** `patchwork` instead of `cowplot` and `ggpubr`.
- [ ] **17. Visual regression tests** with `vdiffr`.
- [ ] **18. Interactive version or Shiny app**, preferably as a separate package.

## Left open by the completed items

- [ ] Multiple groups in `itempersonMap()`, `summaryPlot()` and
      `testInfoCompare()`.
- [ ] Significance of DIF in `difPlot()`, e.g. from a `mirt::DIF()` result.
- [ ] Report the `extract.group()` problems to `mirt` (see
      `check_extracted_group()` in `R/utils-model.r`).
