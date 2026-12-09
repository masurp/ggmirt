# Polytomous models

`ggmirt` works for any unidimensional model fitted with `mirt`,
including polytomous item types such as graded response, (generalized)
partial credit and nominal models — as well as tests that mix
dichotomous and polytomous items.

This article shows what the plots look like for a graded response model
(GRM) fitted to the `Science` data set, which contains four 4-point
Likert items.

``` r

library(mirt)
library(ggmirt)

mod <- mirt(Science, 1, itemtype = "graded", verbose = FALSE)
```

## Item characteristic curves

For dichotomous items,
[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
shows the probability of a correct response. For polytomous items, the
probability of **every response category** is shown, with categories
distinguished by color:

``` r

tracePlot(mod)
```

![](polytomous-models_files/figure-html/unnamed-chunk-3-1.png)

## Item difficulty distribution

For polytomous items,
[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md)
shows every threshold as a separately colored point, from light (lowest)
to dark (highest):

``` r

itemDist(mod)
```

![](polytomous-models_files/figure-html/unnamed-chunk-4-1.png)

The item-person map works the same way — it shows every threshold
instead of a single difficulty:

``` r

itempersonMap(mod)
```

![](polytomous-models_files/figure-html/unnamed-chunk-5-1.png)

## Mixed models

Tests that mix dichotomous and polytomous items are supported as well.
[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
shows the category probabilities of the polytomous items and the
correct-response probability of the dichotomous ones, and
[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md)
shows difficulties and thresholds together:

``` r

set.seed(1)
lsat <- expand.table(LSAT7)
data <- cbind(Science, lsat[sample(nrow(lsat), nrow(Science)), 1:3])
mod_mixed <- mirt(data, 1, verbose = FALSE)

tracePlot(mod_mixed)
```

![](polytomous-models_files/figure-html/unnamed-chunk-6-1.png)

``` r

itemDist(mod_mixed)
```

![](polytomous-models_files/figure-html/unnamed-chunk-7-1.png)

## Nominal models

Nominal-response items have unordered categories and therefore no item
locations. For such models, the location-based plots
([`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md),
[`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md),
[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md))
stop with an explanatory error. All other plots work as usual:

``` r

mod_nominal <- mirt(Science, 1, itemtype = "nominal", verbose = FALSE)
tracePlot(mod_nominal)
```

![](polytomous-models_files/figure-html/unnamed-chunk-8-1.png)

## Note on the theta axis

[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md),
[`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
and
[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
widen the theta range automatically (to whole numbers) when item
locations fall outside it, up to -6 and 6. Locations beyond that are
drawn at the edge of the axis and labelled with their value. If you want
to zoom in deliberately, add `ggplot2::coord_cartesian(xlim = ...)` to
the returned plot.
