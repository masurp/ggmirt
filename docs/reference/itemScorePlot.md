# Plotting expected item scores

Takes a fitted mirt model and plots the expected score on each item as a
function of theta. This summarizes each item in a single curve, also if
it has many response categories, and is the most direct way to compare
items between the groups of a multiple-group model.

## Usage

``` r
itemScorePlot(
  model,
  items = NULL,
  theta_range = c(-4, 4),
  facet = TRUE,
  title = "Expected Item Scores",
  legend = NULL,
  ci = FALSE,
  ci_level = 0.95
)
```

## Arguments

- model:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html),
  or of class `MultipleGroupClass` returned by
  [`multipleGroup()`](https://philchalmers.github.io/mirt/reference/multipleGroup.html).

- items:

  items to plot, as indices or names. Defaults to all items.

- theta_range:

  numeric vector of length 2 giving the x-axis range.

- facet:

  logical; if `TRUE` (default) each item gets its own panel. If `FALSE`,
  all items are drawn in one panel, colored by item. With more than
  eight items, colors can no longer be told apart and all lines are
  drawn in grey.

- title:

  title for the plot.

- legend:

  logical; whether to show the item legend when `facet = FALSE`.
  Defaults to showing it for up to eight items. The legend of the groups
  in a multiple-group model is always shown.

- ci:

  logical; if `TRUE`, draw pointwise confidence bands that show how
  uncertain the curves are, given the standard errors of the item
  parameters (delta method). Needs a model fitted with `SE = TRUE`.

- ci_level:

  confidence level, `.95` by default.

## Value

a ggplot object.

## Details

The expected score is the sum of the categories, scored as in the data
(e.g. 1 to 4), weighted by their probabilities. For dichotomous items
scored 0 and 1, it equals the probability of a correct response (see
[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)).
For nominal items, it is only meaningful if the categories happen to be
ordered.

## How to read this plot

Each curve shows which response is expected on average at each level of
theta. Steep curves belong to items that discriminate well; the further
to the right a curve rises, the more difficult the item.

For a multiple-group model, the curves of an item should coincide if it
works the same way in all groups. A constant gap means that the item is
easier for one group at the same level of theta (uniform differential
item functioning, DIF). Curves that cross mean that it discriminates
differently (non-uniform DIF).
[`difPlot()`](https://masurp.github.io/ggmirt/reference/difPlot.md)
summarizes these differences in one number per item.

## See also

[Understanding the
uncertainty](https://masurp.github.io/ggmirt/articles/uncertainty.html)
explains what the confidence intervals include and what they leave out.

[`itemScoreData()`](https://masurp.github.io/ggmirt/reference/model-data.md)
for the plotted values as a data frame.

## Examples

``` r
library(mirt)
library(ggmirt)

mod <- mirt(Science, 1, itemtype = "graded", SE = TRUE, verbose = FALSE)
itemScorePlot(mod)

itemScorePlot(mod, facet = FALSE)

itemScorePlot(mod, ci = TRUE)


# Multiple groups
group <- rep(c("A", "B"), length.out = nrow(Science))
mod_mg <- multipleGroup(Science, 1, group = group, verbose = FALSE)
itemScorePlot(mod_mg)

```
