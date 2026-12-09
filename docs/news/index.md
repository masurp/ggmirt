# Changelog

## ggmirt (development version)

- New function
  [`itemSurfacePlot()`](https://masurp.github.io/ggmirt/reference/itemSurfacePlot.md)
  draws item characteristic surfaces for multidimensional models: the
  probability of a response over two latent dimensions, in perspective.
  It replaces
  [`mirt::itemplot()`](https://philchalmers.github.io/mirt/reference/itemplot.html)
  for such models and returns an ordinary ggplot. Polytomous items get
  one surface per response category. For models with more than two
  dimensions, `dims` chooses the two to show and `fixed` the value of
  the others. `azimuth` and `elevation` set the viewing angle.

## ggmirt 0.2.0

This release makes the package work for all unidimensional `mirt`
models, gives the plots a common design and fixes a number of bugs.

### Polytomous and mixed item types

- All functions now work for polytomous items (graded response, partial
  credit, nominal) and for tests that mix dichotomous and polytomous
  items.
- [`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
  draws one curve per response category. Previously, only the lowest
  category was shown for partial credit and nominal models.
- [`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md),
  [`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
  and
  [`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
  show all thresholds of an item. They widen the theta axis (up to -6
  and 6) if thresholds fall outside `theta_range`, and draw more extreme
  values at the edge of the plot with their value as a label.
- These three functions stop with an explanatory error for models
  without item locations (nominal items) and for the item types `"grsm"`
  and `"sequential"`.

### Multidimensional models

- [`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md),
  [`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md)
  and
  [`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md)
  support multidimensional models.
  [`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md)
  draws one panel per dimension.
- All other functions stop with a clear error for such models.
  Previously, some of them returned a meaningless plot.

### Design

- All plots share one style, which is exported as
  [`theme_ggmirt()`](https://masurp.github.io/ggmirt/reference/theme_ggmirt.md).
- Colors are consistent and colorblind-safe: one accent color for lines
  and points, a light-to-dark ramp for ordered categories and
  thresholds, and distinct hues for up to eight items or models.
- [`testInfoPlot()`](https://masurp.github.io/ggmirt/reference/testInfoPlot.md)
  shows information and standard error in two stacked panels in place of
  two y-axes in one panel.
- [`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md)
  has a legend and axis titles.
- [`testInfoCompare()`](https://masurp.github.io/ggmirt/reference/testInfoCompare.md)
  fills the area under each curve with a transparent version of the line
  color, so that differences between the two tests stand out. Set
  `fill = FALSE` to draw lines only.
- [`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
  and
  [`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md)
  show the item legend by default when items are drawn in one panel
  (`facet = FALSE`) and there are up to eight of them.

### Bug fixes

- [`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
  no longer fails for models with more than ten items.
- [`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
  and
  [`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md)
  label items with their real names, and
  [`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
  respects `items` for graded response models.
- [`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md)
  colors misfitting persons as intended and aligns the histogram bins
  with the cut-offs.
- [`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md),
  [`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
  and
  [`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
  no longer warn about removed rows. The histogram bins now span
  `theta_range` exactly; previously the two outermost bars extended
  beyond the axis and were dropped.
- [`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md)
  gives an error for unsupported `fit_stats` and lists the items in
  their original order.

### Other changes

- `items` in
  [`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
  and
  [`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md)
  accepts item names.
- [`testInfoCompare()`](https://masurp.github.io/ggmirt/reference/testInfoCompare.md)
  gains a `labels` argument.
- `adj_factor`
  ([`testInfoPlot()`](https://masurp.github.io/ggmirt/reference/testInfoPlot.md),
  [`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md))
  and `n.answers`
  ([`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md))
  are deprecated and ignored.
- Some defaults changed: `color` is now `"#A3302F"` where it was
  `"red"`, and
  [`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md)
  draws triangles.
- The package requires R \>= 4.1 and has a test suite.
- The help page of each plot function has a section on how to read the
  plot.
- New website with tutorials and guides:
  <https://masurp.github.io/ggmirt/>.

### Acknowledgements

Thanks to everyone who reported problems and proposed fixes for this
release: [@alvinwmtan](https://github.com/alvinwmtan)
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
