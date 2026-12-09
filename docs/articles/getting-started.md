# Getting started

`ggmirt` extends the [`mirt`](https://github.com/philchalmers/mirt)
package with publication-ready plots for item response theory (IRT)
analyses. It recreates the plots that `mirt` offers with `ggplot2`, so
the figures are easy to customize, consistent in style, and look good in
presentations and papers.

This vignette shows the basic workflow: simulate some data, fit a model
with `mirt`, and visualize the results.

## Installation

`ggmirt` is not yet on CRAN, but can be installed from GitHub:

``` r

# install.packages("devtools")
devtools::install_github("masurp/ggmirt")
```

## A quick example

We start by simulating a data set and fitting a 2PL model. The
[`sim_irt()`](https://masurp.github.io/ggmirt/reference/sim_irt.md)
function in `ggmirt` is a handy helper for this:

``` r

library(mirt)
library(ggmirt)

# Simulate some data
data <- sim_irt(500, 8, seed = 123)

# Run a 2PL model with mirt
mod <- mirt(data, 1, itemtype = "2PL", verbose = FALSE)
```

The package provides functions for the most common IRT visualizations.
The **item-person map** (a Wright map) shows the distribution of person
ability estimates above and the item difficulties below, on the same
theta scale:

``` r

itempersonMap(mod)
```

![](getting-started_files/figure-html/unnamed-chunk-3-1.png)

**Item characteristic curves** show how the probability of a correct
response changes with ability. Each item gets its own panel by default:

``` r

tracePlot(mod)
```

![](getting-started_files/figure-html/unnamed-chunk-4-1.png)

**Item information curves** show how informative each item is at
different ability levels:

``` r

itemInfoPlot(mod)
```

![](getting-started_files/figure-html/unnamed-chunk-5-1.png)

For a more comprehensive overview,
[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
combines the item-person map, scale characteristic curve, test
information curve and conditional reliability curve into one figure:

``` r

summaryPlot(mod)
```

![](getting-started_files/figure-html/unnamed-chunk-6-1.png)

All plots are `ggplot` objects, so they can be modified with the usual
`ggplot2` functions. The package style is available as
[`theme_ggmirt()`](https://masurp.github.io/ggmirt/reference/theme_ggmirt.md)
and can be applied to your own plots.

## Where to go next

- The [reference](https://masurp.github.io/ggmirt/reference/index.html)
  lists all functions with their arguments.
- The [polytomous
  models](https://masurp.github.io/ggmirt/articles/polytomous-models.md)
  article shows how the plots work for graded response and partial
  credit models.
- Every function has a vignette example in the documentation;
  [`help(tracePlot)`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
  and friends show them in the console.
