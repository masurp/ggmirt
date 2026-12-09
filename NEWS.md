# ggmirt (development version)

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
