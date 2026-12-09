# ggmirt 0.2.0

## New design

All plots share one visual style, taken from the package logo, and the new
exported `theme_ggmirt()`, which you can also add to your own plots.

* Each color has one job: maroon (`#A3302F`) for lines and item points, light
  rose for histograms, a rose-to-maroon ramp for ordered categories (response
  categories, thresholds), distinct colorblind-safe hues for items and models,
  and red versus grey for misfit versus fit. The ramp and the hues were
  checked for color-vision-deficiency separation and contrast.
* Default colors changed accordingly: `color = "red"` defaults are now
  `"#A3302F"`, and `itemDist()` draws triangles by default.
* With more than eight items in one panel (`facet = FALSE` in `tracePlot()`
  and `itemInfoPlot()`), all lines are grey, because more hues cannot be told
  apart. Select items with `items` or use facets to compare them.
* `testInfoPlot()` shows information and standard error as two stacked panels
  that share the theta axis, instead of one panel with two y-axes. Each curve
  is now read off its true scale. `adj_factor` in `testInfoPlot()` and
  `summaryPlot()` is deprecated and ignored.
* `personfitPlot()` has a legend naming fitting and misfitting persons, so
  color is not the only cue, and axis titles.

## Support for polytomous and mixed item types

All plot functions now work for any unidimensional mirt model, including
polytomous items (graded response, (generalized) partial credit, nominal) and
tests that mix dichotomous and polytomous items. Data is extracted through
mirt's item-level API, so support no longer depends on each function's own
assumptions about the model.

* `tracePlot()` shows the probability of every response category for
  polytomous items. Previously, for partial credit and nominal models, only the
  lowest category was plotted. Categories are labelled with the observed
  response values.
* `itemDist()`, `itempersonMap()` and `summaryPlot()` work for polytomous
  models. Previously they failed because `color` was partially matched to the
  `colors` argument.
* `itemDist()`, `itempersonMap()` and `summaryPlot()` widen `theta_range`
  automatically (to whole numbers) when item locations fall outside it, up to
  -6 and 6, so thresholds are no longer silently dropped. Locations beyond
  that, typically from badly estimated items, are drawn at the edge of the
  axis and labelled with their value (e.g. "13.2 >"), so one such item does
  not squash all others. A `theta_range` set wider than +/-6 is kept. The
  panels of `itempersonMap()` and `summaryPlot()` keep a shared axis. Use
  `ggplot2::coord_cartesian(xlim = ...)` to zoom in deliberately.
* `itemDist()`, `itempersonMap()` and `summaryPlot()` give an explanatory
  error for models without item locations (nominal items) or that mirt cannot
  convert to the IRT parameterization (`"grsm"`, `"sequential"`).

## Multidimensional models

Functions that plot along a single theta axis now stop with a clear error for
multidimensional models instead of an obscure mirt error or, for
`scaleCharPlot()` and `itemDist()`, a silently meaningless plot.
`personDist()`, `itemfitPlot()` and `personfitPlot()` continue to support
multidimensional models.

## Bug fixes

* `summaryPlot()` no longer fails for models with more than ten items.
* `tracePlot()` and `itemInfoPlot()` label items with their real names instead
  of "item 1", "item 2", ..., which was also wrong when `items` selected a
  subset.
* `tracePlot()` respects `items` for graded response models.
* `personfitPlot()` colors misfitting persons red and others grey, as
  intended; previously the color names were mapped through the default scale.
* `personfitPlot()` aligns histogram bins with the cut-offs, so no bar
  straddles a cut-off and is drawn half red, half grey.
* `personDist()` shows the dimensions of multidimensional models in separate
  panels. Previously their histograms were stacked, so bar heights summed
  over dimensions.
* `itemfitPlot()` errors for unsupported `fit_stats` instead of returning
  `NULL`.
* `conRelPlot()` no longer relies on copies of mirt internals and its
  compiled code; results are unchanged.

## Other changes

* `items` in `tracePlot()` and `itemInfoPlot()` accepts item names as well as
  indices.
* `tracePlot()`: `n.answers` is deprecated and ignored. `legend` now defaults
  to showing the legend when colors encode response categories.
* `testInfoCompare()` labels the two curves with the expressions passed as
  `model1` and `model2`, or with the new `labels` argument.
* `itemfitPlot()` lists items from top to bottom in their original order.
* The package requires R >= 4.1 and declares all packages it uses (`cowplot`,
  `ggpubr`, `tibble` were missing).
* Added a test suite.

## Acknowledgements

Thanks to everyone who reported problems and proposed fixes that shaped this
release: @alvinwmtan (#11), @ConalMonaghan and @wesley4546 (#10),
@stefaniemeliss (#8), @betahat (#9), @jakub-jedrusiak (#12) and @njudd (#13).
