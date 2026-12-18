# Package index

## Item and person distributions

Visualize the distribution of item locations (difficulties and
thresholds) and of person ability estimates.

- [`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md)
  : Item difficulty distribution
- [`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md)
  : Person parameter distribution
- [`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
  : Item person map

## Curves

Item characteristic, item information, expected item score, scale
characteristic, test information and conditional reliability curves,
plus comparisons of the curves of several models.

- [`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
  : Plotting item characteristic curves
- [`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md)
  : Plotting item information curves
- [`itemScorePlot()`](https://masurp.github.io/ggmirt/reference/itemScorePlot.md)
  : Plotting expected item scores
- [`scaleCharPlot()`](https://masurp.github.io/ggmirt/reference/scaleCharPlot.md)
  : Scale Characteristic Curve
- [`testInfoPlot()`](https://masurp.github.io/ggmirt/reference/testInfoPlot.md)
  : Plotting test information curve
- [`conRelPlot()`](https://masurp.github.io/ggmirt/reference/conRelPlot.md)
  : Plotting conditional reliability
- [`testInfoCompare()`](https://masurp.github.io/ggmirt/reference/testInfoCompare.md)
  : Comparing test information curves of several models
- [`traceCompare()`](https://masurp.github.io/ggmirt/reference/traceCompare.md)
  : Comparing item characteristic curves of several models

## Item parameters

Table of the discrimination, difficulty and asymptotes of all items,
together with item fit.

- [`itemParTable()`](https://masurp.github.io/ggmirt/reference/itemParTable.md)
  : Table of item parameters and item fit

## Surfaces

Item characteristic surfaces for multidimensional models.

- [`itemSurfacePlot()`](https://masurp.github.io/ggmirt/reference/itemSurfacePlot.md)
  : Plotting item characteristic surfaces

## Fit and local dependence

Item and person fit statistics, and residual associations between items.

- [`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md)
  : Plotting itemfit estimates
- [`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md)
  : Plotting personfit estimates
- [`localDepPlot()`](https://masurp.github.io/ggmirt/reference/localDepPlot.md)
  : Plotting local dependence between items

## Multiple groups

Size of differential item functioning. Most other plots also accept
multiple-group models.

- [`difPlot()`](https://masurp.github.io/ggmirt/reference/difPlot.md) :
  Plotting the size of differential item functioning

## Summary

- [`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
  : A quick summary of IRT analyses

## Data

The values behind the plots as tidy data frames, for your own plots and
tables.

- [`traceData()`](https://masurp.github.io/ggmirt/reference/model-data.md)
  [`itemInfoData()`](https://masurp.github.io/ggmirt/reference/model-data.md)
  [`itemScoreData()`](https://masurp.github.io/ggmirt/reference/model-data.md)
  [`testCurveData()`](https://masurp.github.io/ggmirt/reference/model-data.md)
  [`itemParData()`](https://masurp.github.io/ggmirt/reference/model-data.md)
  : Tidy data behind the plots

## Utilities

- [`sim_irt()`](https://masurp.github.io/ggmirt/reference/sim_irt.md) :
  Helper function to simulate IRT data
- [`theme_ggmirt()`](https://masurp.github.io/ggmirt/reference/theme_ggmirt.md)
  : The ggmirt plot theme
