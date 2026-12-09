# Plotting item information curves

Takes a fitted mirt model and plots item information curves. Works for
any unidimensional model, including polytomous and mixed item types.

## Usage

``` r
itemInfoPlot(
  model,
  items = NULL,
  facet = FALSE,
  title = "Item Information Curves",
  theta_range = c(-4, 4),
  legend = NULL
)
```

## Arguments

- model:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html).

- items:

  items to plot, as indices or names. Defaults to all items.

- facet:

  logical; if `TRUE` each item gets its own panel. If `FALSE` (default),
  all items are drawn in one panel, colored by item. With more than
  eight items, colors can no longer be told apart and all lines are
  drawn in grey; select items with `items` or use `facet = TRUE`
  instead.

- title:

  title for the plot.

- theta_range:

  numeric vector of length 2 giving the x-axis range.

- legend:

  logical; whether to show the item legend when `facet = FALSE`.
  Defaults to showing it for up to eight items, that is, as long as the
  items have distinct colors.

## Value

a ggplot object.

## How to read this plot

Each curve shows how precisely one item measures across the theta scale.
An item is most informative around its location (its difficulty, or the
range covered by its thresholds), and the more it discriminates, the
higher its curve. Items with low and flat curves contribute little to
the test. Ideally, the peaks of the items are spread over the range of
theta in which the test is supposed to measure.

## Examples

``` r
library(mirt)
library(ggmirt)

data <- expand.table(LSAT7)
mod <- mirt(data, 1, verbose = FALSE)
itemInfoPlot(mod)

itemInfoPlot(mod, items = c(1, 3), legend = FALSE)


mod_grm <- mirt(Science, 1, itemtype = "graded", verbose = FALSE)
itemInfoPlot(mod_grm, facet = TRUE)

```
