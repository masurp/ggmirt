# Plotting item characteristic curves

Takes a fitted mirt model and plots item characteristic curves (trace
lines) for any unidimensional model. If all items are dichotomous, each
item is shown as the probability of a correct (highest-category)
response. If any item is polytomous (e.g. graded response, (generalized)
partial credit, nominal), the probability of every response category is
shown, with categories distinguished by color.

## Usage

``` r
tracePlot(
  model,
  items = NULL,
  theta_range = c(-4, 4),
  title = "Item Characteristic Curves",
  n.answers = NULL,
  facet = TRUE,
  legend = NULL
)
```

## Arguments

- model:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html).

- items:

  items to plot, as indices or names. Defaults to all items.

- theta_range:

  numeric vector of length 2 giving the x-axis range.

- title:

  title for the plot.

- n.answers:

  deprecated and ignored. The number of response categories is now taken
  from the model.

- facet:

  logical; if `TRUE` (default) each item gets its own panel. If `FALSE`,
  all items are drawn in one panel, colored by item. With more than
  eight items, colors can no longer be told apart and all lines are
  drawn in grey; select items with `items` or use `facet = TRUE`
  instead.

- legend:

  logical; whether to show the color legend. Defaults to showing it when
  the colors encode response categories and hiding it when they encode
  items.

## Value

a ggplot object.

## Details

Response categories are labelled as mirt scores them: consecutive values
starting at the lowest observed response. This matches the raw data when
every response option was used. If an option was never chosen (e.g. an
item scored 1, 2, 4 with no 3), mirt recodes the item to consecutive
values when fitting (it prints a message saying so) and does not keep
the original values, so the labels show the recoded values (1, 2, 3).

## Examples

``` r
library(mirt)
library(ggmirt)

# Dichotomous items
data <- expand.table(LSAT7)
mod <- mirt(data, 1, verbose = FALSE)
tracePlot(mod)

tracePlot(mod, items = c(1, 2, 3), theta_range = c(-5, 5),
          facet = FALSE, legend = TRUE)


# Polytomous items (graded response model)
mod_grm <- mirt(Science, 1, itemtype = "graded", verbose = FALSE)
tracePlot(mod_grm)

tracePlot(mod_grm, items = c("Comfort", "Work"))

```
