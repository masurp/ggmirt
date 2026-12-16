# Item person map

Takes a fitted mirt model and draws an item-person map (also known as a
Wright map): the distribution of person abilities on top, and the item
locations on the same theta scale below. Works for dichotomous models
and for polytomous models with ordered categories, where each threshold
is shown (see
[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md)).

## Usage

``` r
itempersonMap(
  model,
  theta_range = c(-4, 4),
  title = "Item Person Map",
  margin = c(1, 0, -1.5, 0),
  density = FALSE,
  color = "#A3302F",
  shape = 17,
  size = 2.5,
  theme = theme_ggmirt(),
  ...,
  ci = FALSE,
  ci_level = 0.95
)
```

## Arguments

- model:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html).

- theta_range:

  numeric vector of length 2 giving the x-axis range of both panels.
  Widened automatically if any item location falls outside it (see
  [`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md)).

- title:

  title for the plot.

- margin:

  margins (in cm) around the top figure. Sometimes one might want to
  adjust this.

- density:

  logical; if `TRUE`, a smoothed density curve is plotted instead of a
  histogram.

- color:

  color of the item points for dichotomous items. For polytomous items,
  thresholds are colored automatically.

- shape:

  shape of the item points, defaults to triangles (17).

- size:

  size of the item points, defaults to 2.5.

- theme:

  any ggplot theme, applied to both panels. Defaults to
  [`theme_ggmirt()`](https://masurp.github.io/ggmirt/reference/theme_ggmirt.md).

- ...:

  further arguments passed to
  [`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md),
  e.g. `colors`.

- ci, ci_level:

  whether to draw confidence intervals around the item locations, and
  their level; see
  [`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md).

## Value

a plot grid as returned by
[`cowplot::plot_grid()`](https://wilkelab.org/cowplot/reference/plot_grid.html).

## How to read this plot

The map shows whether the items are located where the people are.
Ideally, the item locations in the lower panel cover the range in which
most persons in the upper panel fall. If the items lie mostly below the
persons, the test is too easy for this sample; if they lie above, it is
too difficult. People in regions without items are measured with little
precision.

## See also

[Understanding the
uncertainty](https://masurp.github.io/ggmirt/articles/uncertainty.html)
explains what the confidence intervals include and what they leave out.

## Examples

``` r
library(mirt)
library(ggmirt)

data <- expand.table(LSAT7)
mod <- mirt(data, 1, verbose = FALSE)
itempersonMap(mod)


mod_grm <- mirt(Science, 1, itemtype = "graded", verbose = FALSE)
itempersonMap(mod_grm)

```
