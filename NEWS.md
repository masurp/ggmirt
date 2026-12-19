# ggmirt 0.3.0

## Multiple groups

* `tracePlot()`, `itemInfoPlot()`, `testInfoPlot()`, `scaleCharPlot()`,
  `conRelPlot()`, `itemDist()`, `personDist()`, `itemfitPlot()` and
  `personfitPlot()` accept models fitted with `mirt::multipleGroup()` and show
  the groups in different colors, line types or panels.
* New function `difPlot()` shows how large differential item functioning is for
  each item, with the effect sizes by Meade (2010).
* New function `itemScorePlot()` draws the expected score on each item, for one
  or several groups.
* `itemfitPlot()` and `personfitPlot()` stop with an error for groups extracted
  with `mirt::extract.group()` if the lowest response category is not 0, as
  `mirt` returns wrong fit statistics for them. Previously, these wrong values
  were plotted. Pass the full multiple-group model instead.

## Model diagnostics

* `tracePlot()` can add observed response proportions to the curves
  (`empirical = TRUE`), which shows where an item misfits. Persons are weighted
  by the posterior of their theta (Stone, 2000).
* `itemfitPlot()` supports the fit statistics `"S_X2"`, `"X2"`, `"G2"` and
  `"PV_Q1"`. It shows their RMSEA and highlights significantly misfitting
  items, optionally with adjusted p-values (`alpha`, `p.adjust`).
* New function `localDepPlot()` draws a heatmap of the residual associations
  between items (Q3 or LD) to check for local dependence.

## Item parameters

* New function `itemParTable()` returns the item parameters, their confidence
  intervals and an item fit statistic as a data frame, either as numbers or
  (`format = TRUE`) as text that is ready for a publication.
* `itemInfoPlot()` gains the argument `ridges`. With `ridges = TRUE`, each item
  gets a row with its information curve, its location and its discrimination.

## Comparing models

* `testInfoCompare()` accepts more than two models (up to eight), also as a list,
  and models can be labelled by naming them: `testInfoCompare(Long = mod1,
  Short = mod2)`. As a consequence, all other arguments must now be named:
  `testInfoCompare(mod1, mod2, c(-3, 3))` is an error; write `theta_range =
  c(-3, 3)`. The areas under the curves are filled by default only if two models
  are compared.
* New function `traceCompare()` draws the item characteristic curves of several
  models on top of each other, e.g. of a Rasch, a 2PL and a 3PL model.

## Data behind the plots

* New functions `traceData()`, `itemInfoData()`, `itemScoreData()`,
  `testCurveData()` and `itemParData()` return the values that the plots show as
  tidy data frames, at a grid or at chosen values of theta, optionally with
  confidence limits.

## Confidence intervals

* All plots of curves and item locations gain the arguments `ci` and `ci_level`
  to show the uncertainty of the item parameters: `tracePlot()`,
  `itemInfoPlot()`, `itemScorePlot()`, `testInfoPlot()`, `scaleCharPlot()`,
  `conRelPlot()`, `itemDist()`, `itempersonMap()` and `summaryPlot()`. The model
  needs to be fitted with `SE = TRUE`.

## Documentation

* The package itself ships four vignettes: *Getting started* and the tutorials
  on dichotomous models, polytomous models and multiple groups. The other
  tutorials and the guides are on the website only:
  <https://masurp.github.io/ggmirt/>.

* New articles on the website: *Checking a model*, which also explains which item
  fit statistic suits which model, *Understanding the uncertainty*, and *Methods
  and formulas*. New tutorial *Multiple groups and DIF*.

## Other changes

* `personDist()` computes person estimates with mirt's default integration for
  models with one or two dimensions, which is more exact than the quasi-Monte
  Carlo integration used before. Estimates change slightly (by less than .05
  in our test models).

* `itemInfoPlot()`, `testInfoPlot()`, `testInfoCompare()`, `conRelPlot()` and the
  data functions are
  much faster for rating scale (`"grsm"`), sequential, ideal point and spline
  items (a fraction of a second where it took 10 to 20 seconds for four items).
  For these item types the information is now computed with the general
  formula; the values agree with those of mirt to about seven digits.

* New function `itemSurfacePlot()` draws item characteristic surfaces for
  multidimensional models: the probability of a response over two latent
  dimensions, in perspective. It replaces `mirt::itemplot()` for such models
  and returns an ordinary ggplot. Polytomous items get one surface per
  response category. For models with more than two dimensions, `dims` chooses
  the two to show and `fixed` the value of the others. `azimuth` and
  `elevation` set the viewing angle.

# ggmirt 0.2.0

This release makes the package work for all unidimensional `mirt` models,
gives the plots a common design and fixes a number of bugs.

## Polytomous and mixed item types

* All functions now work for polytomous items (graded response, partial
  credit, nominal) and for tests that mix dichotomous and polytomous items.
* `tracePlot()` draws one curve per response category. Previously, only the
  lowest category was shown for partial credit and nominal models.
* `itemDist()`, `itempersonMap()` and `summaryPlot()` show all thresholds of
  an item. They widen the theta axis (up to -6 and 6) if thresholds fall
  outside `theta_range`, and draw more extreme values at the edge of the plot
  with their value as a label.
* These three functions stop with an explanatory error for models without
  item locations (nominal items) and for the item types `"grsm"` and
  `"sequential"`.

## Multidimensional models

* `personDist()`, `itemfitPlot()` and `personfitPlot()` support
  multidimensional models. `personDist()` draws one panel per dimension.
* All other functions stop with a clear error for such models. Previously,
  some of them returned a meaningless plot.

## Design

* All plots share one style, which is exported as `theme_ggmirt()`.
* Colors are consistent and colorblind-safe: one accent color for lines and
  points, a light-to-dark ramp for ordered categories and thresholds, and
  distinct hues for up to eight items or models.
* `testInfoPlot()` shows information and standard error in two stacked panels
  in place of two y-axes in one panel.
* `personfitPlot()` has a legend and axis titles.
* `testInfoCompare()` fills the area under each curve with a transparent
  version of the line color, so that differences between the two tests stand
  out. Set `fill = FALSE` to draw lines only.
* `tracePlot()` and `itemInfoPlot()` show the item legend by default when
  items are drawn in one panel (`facet = FALSE`) and there are up to eight of
  them.

## Bug fixes

* `summaryPlot()` no longer fails for models with more than ten items.
* `tracePlot()` and `itemInfoPlot()` label items with their real names, and
  `tracePlot()` respects `items` for graded response models.
* `personfitPlot()` colors misfitting persons as intended and aligns the
  histogram bins with the cut-offs.
* `personDist()`, `itempersonMap()` and `summaryPlot()` no longer warn about
  removed rows. The histogram bins now span `theta_range` exactly; previously
  the two outermost bars extended beyond the axis and were dropped.
* `itemfitPlot()` gives an error for unsupported `fit_stats` and lists the
  items in their original order.

## Other changes

* `items` in `tracePlot()` and `itemInfoPlot()` accepts item names.
* `testInfoCompare()` gains a `labels` argument.
* `adj_factor` (`testInfoPlot()`, `summaryPlot()`) and `n.answers`
  (`tracePlot()`) are deprecated and ignored.
* Some defaults changed: `color` is now `"#A3302F"` where it was `"red"`, and
  `itemDist()` draws triangles.
* The package requires R >= 4.1 and has a test suite.
* The help page of each plot function has a section on how to read the plot.
* New website with tutorials and guides: <https://masurp.github.io/ggmirt/>.

## Acknowledgements

Thanks to everyone who reported problems and proposed fixes for this release:
@alvinwmtan (#11), @ConalMonaghan and @wesley4546 (#10), @stefaniemeliss (#8),
@betahat (#9), @jakub-jedrusiak (#12) and @njudd (#13).
