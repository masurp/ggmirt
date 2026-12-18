# Comparing test information curves of several models

Takes two or more fitted mirt models and draws their test information
curves on top of each other. This can be helpful for finding parallel
tests, or for comparing the forms of a test.

## Usage

``` r
testInfoCompare(
  model1,
  model2,
  ...,
  theta_range = c(-4, 4),
  title = "Parallel Tests",
  subtitle = "Test Information Curves",
  labels = NULL,
  fill = NULL
)
```

## Arguments

- model1:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html),
  or a list of such models, whose names are used as labels.

- model2:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html).

- ...:

  further models, up to eight in total. If models are named, e.g.
  `Short = mod3`, the names are used as labels (this works for all
  models: `testInfoCompare(Long = mod1, Short = mod2)`). All other
  arguments must be named.

- theta_range:

  numeric vector of length 2 giving the x-axis range.

- title:

  title for the plot.

- subtitle:

  subtitle for the plot.

- labels:

  character vector naming the models in the legend, one label per model.
  Defaults to the expressions that the models were passed as.

- fill:

  logical; if `TRUE`, the area under each curve is filled with a
  transparent version of the line color, so that the region in which the
  tests differ stands out. If `FALSE`, only the lines are drawn. By
  default, the areas are filled if two models are compared; with more,
  the overlapping colors become hard to read.

## Value

a ggplot object.

## How to read this plot

Two tests can be regarded as parallel if their information curves
coincide: they then measure with the same precision at every level of
theta. Where the fills overlap completely, the tests are equally
precise. A region in which only one color is visible shows where that
test measures more precisely than the other. A curve that is shifted
sideways indicates a test that is easier or more difficult, a curve that
is higher overall a test that is more precise (e.g. because it has more
items).

## See also

[`traceCompare()`](https://masurp.github.io/ggmirt/reference/traceCompare.md)
to compare the item characteristic curves of several models.

## Examples

``` r
library(mirt)
library(ggmirt)

data <- expand.table(LSAT7)
mod1 <- mirt(data, 1, verbose = FALSE)
mod2 <- mirt(data[, 1:4], 1, verbose = FALSE)
testInfoCompare(mod1, mod2)

testInfoCompare(mod1, mod2, labels = c("All items", "Items 1-4"))


# More than two models
mod3 <- mirt(data[, 1:3], 1, verbose = FALSE)
testInfoCompare(mod1, mod2, mod3)

```
