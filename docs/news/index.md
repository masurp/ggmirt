# Changelog

## ggmirt 0.2.0

### New design

All plots share one visual style, taken from the package logo, and the
new exported
[`theme_ggmirt()`](https://masurp.github.io/ggmirt/reference/theme_ggmirt.md),
which you can also add to your own plots.

- Each color has one job: maroon (`#A3302F`) for lines and item points,
  light rose for histograms, a rose-to-maroon ramp for ordered
  categories (response categories, thresholds), distinct colorblind-safe
  hues for items and models, and red versus grey for misfit versus fit.
  The ramp and the hues were checked for color-vision-deficiency
  separation and contrast.
- Default colors changed accordingly: `color = "red"` defaults are now
  `"#A3302F"`, and
  [`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md)
  draws triangles by default.
- With more than eight items in one panel (`facet = FALSE` in
  [`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
  and
  [`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md)),
  all lines are grey, because more hues cannot be told apart. Select
  items with `items` or use facets to compare them.
- [`testInfoPlot()`](https://masurp.github.io/ggmirt/reference/testInfoPlot.md)
  shows information and standard error as two stacked panels that share
  the theta axis, instead of one panel with two y-axes. Each curve is
  now read off its true scale. `adj_factor` in
  [`testInfoPlot()`](https://masurp.github.io/ggmirt/reference/testInfoPlot.md)
  and
  [`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
  is deprecated and ignored.
- [`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md)
  has a legend naming fitting and misfitting persons, so color is not
  the only cue, and axis titles.

### Support for polytomous and mixed item types

All plot functions now work for any unidimensional mirt model, including
polytomous items (graded response, (generalized) partial credit,
nominal) and tests that mix dichotomous and polytomous items. Data is
extracted through mirt’s item-level API, so support no longer depends on
each function’s own assumptions about the model.

- [`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
  shows the probability of every response category for polytomous items.
  Previously, for partial credit and nominal models, only the lowest
  category was plotted. Categories are labelled with the observed
  response values.
- [`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md),
  [`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
  and
  [`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
  work for polytomous models. Previously they failed because `color` was
  partially matched to the `colors` argument.
- [`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md),
  [`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
  and
  [`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
  widen `theta_range` automatically (to whole numbers) when item
  locations fall outside it, up to -6 and 6, so thresholds are no longer
  silently dropped. Locations beyond that, typically from badly
  estimated items, are drawn at the edge of the axis and labelled with
  their value (e.g. “13.2 \>”), so one such item does not squash all
  others. A `theta_range` set wider than +/-6 is kept. The panels of
  [`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
  and
  [`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
  keep a shared axis. Use `ggplot2::coord_cartesian(xlim = ...)` to zoom
  in deliberately.
- [`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md),
  [`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
  and
  [`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
  give an explanatory error for models without item locations (nominal
  items) or that mirt cannot convert to the IRT parameterization
  (`"grsm"`, `"sequential"`).

### Multidimensional models

Functions that plot along a single theta axis now stop with a clear
error for multidimensional models instead of an obscure mirt error or,
for
[`scaleCharPlot()`](https://masurp.github.io/ggmirt/reference/scaleCharPlot.md)
and
[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md), a
silently meaningless plot.
[`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md),
[`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md)
and
[`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md)
continue to support multidimensional models.

### Bug fixes

- [`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
  no longer fails for models with more than ten items.
- [`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
  and
  [`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md)
  label items with their real names instead of “item 1”, “item 2”, …,
  which was also wrong when `items` selected a subset.
- [`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
  respects `items` for graded response models.
- [`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md)
  colors misfitting persons red and others grey, as intended; previously
  the color names were mapped through the default scale.
- [`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md)
  aligns histogram bins with the cut-offs, so no bar straddles a cut-off
  and is drawn half red, half grey.
- [`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md)
  shows the dimensions of multidimensional models in separate panels.
  Previously their histograms were stacked, so bar heights summed over
  dimensions.
- [`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md)
  errors for unsupported `fit_stats` instead of returning `NULL`.
- [`conRelPlot()`](https://masurp.github.io/ggmirt/reference/conRelPlot.md)
  no longer relies on copies of mirt internals and its compiled code;
  results are unchanged.

### Other changes

- `items` in
  [`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
  and
  [`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md)
  accepts item names as well as indices.
- [`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md):
  `n.answers` is deprecated and ignored. `legend` now defaults to
  showing the legend when colors encode response categories.
- [`testInfoCompare()`](https://masurp.github.io/ggmirt/reference/testInfoCompare.md)
  labels the two curves with the expressions passed as `model1` and
  `model2`, or with the new `labels` argument.
- [`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md)
  lists items from top to bottom in their original order.
- The package requires R \>= 4.1 and declares all packages it uses
  (`cowplot`, `ggpubr`, `tibble` were missing).
- Added a test suite.

### Acknowledgements

Thanks to everyone who reported problems and proposed fixes that shaped
this release: [@alvinwmtan](https://github.com/alvinwmtan)
([\#11](https://github.com/masurp/ggmirt/issues/11)),
[@ConalMonaghan](https://github.com/ConalMonaghan) and
[@wesley4546](https://github.com/wesley4546)
([\#10](https://github.com/masurp/ggmirt/issues/10)),
[@stefaniemeliss](https://github.com/stefaniemeliss)
([\#8](https://github.com/masurp/ggmirt/issues/8)),
[@betahat](https://github.com/betahat)
([\#9](https://github.com/masurp/ggmirt/issues/9)),
[@jakub-jedrusiak](https://github.com/jakub-jedrusiak)
([\#12](https://github.com/masurp/ggmirt/issues/12)) and
[@njudd](https://github.com/njudd)
([\#13](https://github.com/masurp/ggmirt/issues/13)).
