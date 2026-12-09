# Getting started

`ggmirt` extends [`mirt`](https://github.com/philchalmers/mirt) with
publication-ready plots for item response theory (IRT) analyses. This
article walks through the basic workflow: fit a model with `mirt`, then
visualize the results with `ggmirt`. For deeper tutorials on specific
model families, see the
[articles](https://masurp.github.io/ggmirt/articles/index.html).

## Installation

`ggmirt` is not yet on CRAN, but can be installed from GitHub:

``` r

# install.packages("devtools")
devtools::install_github("masurp/ggmirt")
```

## Fitting a model

`ggmirt` does not fit models itself — it plots models fitted with
`mirt`. The typical workflow is therefore: load the packages, specify
the model, fit it with
[`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html),
then visualize the results.

``` r

library(mirt)
library(ggmirt)

# Simulate a data set (or load your own data)
data <- sim_irt(500, 8, seed = 123)
```

### Specifying the model

The first argument of
[`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html) is
the data set (one row per respondent, one column per item). The second
argument is the model string. A single unidimensional factor is
specified as `"F1 = 1-8"` (factor `F1`, items 1–8). More complex models
— e.g., multidimensional ones — are specified by adding factors,
e.g. `"F1 = 1-8 F2 = 9-16"`. For exploratory models, a single number
(e.g. `3`) can also be passed, and all items load on all factors.

### Fitting

``` r

mod <- mirt(data, "F1 = 1-8", itemtype = "2PL", verbose = FALSE)
```

The output tells you whether the model converged, the log-likelihood,
and the number of estimated parameters. `itemtype` controls the item
model: `"2PL"` (discrimination + difficulty), `"3PL"` (also a guessing
probability), `"Rasch"` (one shared discrimination parameter), or
polytomous models such as `"graded"` or `"nominal"`.

### Inspecting the parameters

[`coef()`](https://rdrr.io/r/stats/coef.html) with `IRTpars = TRUE`
extracts the IRT parameters — item discrimination (`a`) and difficulty
(`b`), plus the guessing parameter (`g`) for 3PL models:

``` r

coef(mod, IRTpars = TRUE, simplify = TRUE)$items
#>            a           b g u
#> V1 0.8221608 -0.79033523 0 1
#> V2 0.7320101 -0.35722474 0 1
#> V3 0.8729659  1.76077511 0 1
#> V4 1.0156084  0.08506773 0 1
#> V5 0.6170742  0.16883056 0 1
#> V6 1.0173123  1.76217241 0 1
#> V7 1.3647524  0.51682825 0 1
#> V8 0.9234600 -1.35371594 0 1
```

- **Discrimination (`a`)**: how strongly an item differentiates between
  people with different ability levels. Larger values mean steeper
  curves and stronger discrimination.
- **Difficulty (`b`)**: the ability level at which the item is answered
  correctly with probability .5. Items with larger `b` require more
  ability to solve.

[`summary()`](https://rdrr.io/r/base/summary.html) additionally shows
the factor solution (factor loadings), which is useful for comparing the
IRT model with a factor analysis.

## Visualizing the results

`ggmirt` provides functions for the most common IRT visualizations. All
of them return `ggplot` objects, so they can be modified with the usual
`ggplot2` functions, and all of them use the package style via
[`theme_ggmirt()`](https://masurp.github.io/ggmirt/reference/theme_ggmirt.md).

### Item and person distributions

The **item-person map** (a Wright map) shows the distribution of person
ability estimates above and the item difficulties below, on the same
theta axis — a quick way to see how well the items cover the range of
ability in the sample:

``` r

itempersonMap(mod)
```

![](getting-started_files/figure-html/unnamed-chunk-5-1.png)

[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md)
shows the same item difficulties (and, for polytomous items, every
threshold) alone:

``` r

itemDist(mod)
```

![](getting-started_files/figure-html/unnamed-chunk-6-1.png)

[`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md)
shows the distribution of person ability estimates. For multidimensional
models it shows the estimates of each factor:

``` r

personDist(mod)
```

![](getting-started_files/figure-html/unnamed-chunk-7-1.png)

### Curves

**Item characteristic curves** show how the probability of a correct
response changes with ability:

``` r

tracePlot(mod)
```

![](getting-started_files/figure-html/unnamed-chunk-8-1.png)

**Item information curves** show how informative each item is at
different ability levels:

``` r

itemInfoPlot(mod)
```

![](getting-started_files/figure-html/unnamed-chunk-9-1.png)

**Scale characteristic curves** show the relationship between ability
and the number-correct score:

``` r

scaleCharPlot(mod)
```

![](getting-started_files/figure-html/unnamed-chunk-10-1.png)

**Test information curves** show the precision of the whole test at
different ability levels:

``` r

testInfoPlot(mod)
```

![](getting-started_files/figure-html/unnamed-chunk-11-1.png)

**Conditional reliability** curves show the reliability of the test at
different ability levels:

``` r

conRelPlot(mod)
```

![](getting-started_files/figure-html/unnamed-chunk-12-1.png)

### Fit statistics

**Item fit**: the infit and outfit statistics for each item, color-coded
by whether they are within the acceptable range:

``` r

itemfitPlot(mod)
```

![](getting-started_files/figure-html/unnamed-chunk-13-1.png)

**Person fit**: the same statistics for each respondent:

``` r

personfitPlot(mod)
```

![](getting-started_files/figure-html/unnamed-chunk-14-1.png)

### Summary

[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
combines the item-person map, scale characteristic curve, test
information curve and conditional reliability curve into one figure:

``` r

summaryPlot(mod)
```

![](getting-started_files/figure-html/unnamed-chunk-15-1.png)

### Comparing models

[`testInfoCompare()`](https://masurp.github.io/ggmirt/reference/testInfoCompare.md)
plots the test information curves of two models (e.g., two parallel
tests) on top of each other. It needs two fitted models:

``` r

mod2 <- mirt(data, "F1 = 1-8", itemtype = "Rasch", verbose = FALSE)
testInfoCompare(mod, mod2)
```

![](getting-started_files/figure-html/unnamed-chunk-16-1.png)

### Utilities

- [`sim_irt()`](https://masurp.github.io/ggmirt/reference/sim_irt.md)
  simulates data for IRT analyses — handy for trying out the package or
  creating examples.
- [`theme_ggmirt()`](https://masurp.github.io/ggmirt/reference/theme_ggmirt.md)
  is the package’s plot style. It is applied by default to all plots,
  and can also be added to your own plots.

## Where to go next

- [Dichotomous
  models](https://masurp.github.io/ggmirt/articles/dichotomous-models.md):
  3PL, 2PL and 1PL/Rasch models on real data
- [Polytomous
  models](https://masurp.github.io/ggmirt/articles/polytomous-models.md):
  graded response, nominal and mixed models
- [Multidimensional
  models](https://masurp.github.io/ggmirt/articles/multidimensional-models.md):
  multidimensional models and what ggmirt supports
- [Parallel
  tests](https://masurp.github.io/ggmirt/articles/parallel-tests.md):
  building and comparing parallel tests
- The [reference](https://masurp.github.io/ggmirt/reference/index.html)
  lists all functions with their arguments.
