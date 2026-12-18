# Comparing item characteristic curves of several models

Takes two or more mirt models that were fitted to the same items and
draws their item characteristic curves on top of each other, one panel
per item. This shows what a more complex model changes, e.g. a 2PL or
3PL model compared with a Rasch model.

## Usage

``` r
traceCompare(
  model1,
  model2,
  ...,
  items = NULL,
  theta_range = c(-4, 4),
  title = "Item Characteristic Curves",
  labels = NULL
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
  `Rasch = mod3`, the names are used as labels (this works for all
  models: `traceCompare(Rasch = mod1, "2PL" = mod2)`). All other
  arguments must be named.

- items:

  items to plot, as indices or names in `model1`. Defaults to all of its
  items. They must be part of every model, under the same name and with
  the same response categories.

- theta_range:

  numeric vector of length 2 giving the x-axis range.

- title:

  title for the plot.

- labels:

  character vector naming the models in the legend, one label per model.
  Defaults to the expressions that the models were passed as.

## Value

a ggplot object.

## How to read this plot

Each color is a model. Where the curves of an item coincide, the models
describe it in the same way, and the simpler model is sufficient for
this item. Curves that differ in steepness point to an item whose
discrimination deviates from the others (Rasch against 2PL). Curves that
differ on the left only, with one of them levelling off above 0, point
to guessing (2PL against 3PL).

The plot shows how the models differ, not which one is right. To see
which curve the data follow, use `tracePlot(model, empirical = TRUE)`,
and compare the fit of the models with
[`anova()`](https://rdrr.io/r/stats/anova.html).

For dichotomous items, the probability of the higher (correct) response
is shown. Each response category of a polytomous item gets its own
panel.

## See also

[`testInfoCompare()`](https://masurp.github.io/ggmirt/reference/testInfoCompare.md)
to compare the test information of several models.

## Examples

``` r
library(mirt)
library(ggmirt)

data <- expand.table(LSAT7)
rasch <- mirt(data, 1, itemtype = "Rasch", verbose = FALSE)
two_pl <- mirt(data, 1, itemtype = "2PL", verbose = FALSE)
traceCompare(rasch, two_pl)

traceCompare(rasch, two_pl, items = 3, labels = c("Rasch", "2PL"))


# Polytomous items: one panel per response category
graded <- mirt(Science, 1, itemtype = "graded", verbose = FALSE)
gpcm <- mirt(Science, 1, itemtype = "gpcm", verbose = FALSE)
traceCompare(graded, gpcm, items = 1:2)

```
