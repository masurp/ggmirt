# A quick summary of IRT analyses

A wrapper around several functions in this package that summarizes the
most important aspects of a unidimensional IRT model in one figure: an
item-person map, the test information curve, the scale characteristic
curve, and the conditional reliability curve.

## Usage

``` r
summaryPlot(
  model,
  theta_range = c(-4, 4),
  adj_factor = NULL,
  ci = FALSE,
  ci_level = 0.95
)
```

## Arguments

- model:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html).

- theta_range:

  numeric vector of length 2 giving the x-axis range of all panels.
  Widened automatically if any item location falls outside it (see
  [`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md)).

- adj_factor:

  deprecated and ignored, see
  [`testInfoPlot()`](https://masurp.github.io/ggmirt/reference/testInfoPlot.md).

- ci:

  logical; if `TRUE`, show the uncertainty of the item locations and of
  all curves as confidence intervals. Needs a model fitted with
  `SE = TRUE`.

- ci_level:

  confidence level, `.95` by default.

## Value

a plot grid as returned by
[`ggpubr::ggarrange()`](https://rpkgs.datanovia.com/ggpubr/reference/ggarrange.html).

## How to read this plot

The left column is an item-person map: it shows whether the items are
located where the persons are (see
[`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)).
The right column shows, from top to bottom, where the test measures
precisely
([`testInfoPlot()`](https://masurp.github.io/ggmirt/reference/testInfoPlot.md)),
how theta translates into the expected sum score
([`scaleCharPlot()`](https://masurp.github.io/ggmirt/reference/scaleCharPlot.md))
and how reliable the test is at each level of theta
([`conRelPlot()`](https://masurp.github.io/ggmirt/reference/conRelPlot.md)).
All panels that have theta on the x-axis share the same range.

## See also

[Understanding the
uncertainty](https://masurp.github.io/ggmirt/articles/uncertainty.html)
explains what the confidence intervals include and what they leave out.

## Examples

``` r
library(mirt)
library(ggmirt)

# Simulate some data
data <- sim_irt(500, 10, seed = 123)

# Run IRT model with mirt
mod <- mirt(data, 1, itemtype = "2PL", verbose = FALSE)

summaryPlot(mod, theta_range = c(-4.5, 3.5))

```
