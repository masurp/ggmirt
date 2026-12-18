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
  legend = NULL,
  ci = FALSE,
  ci_level = 0.95,
  empirical = FALSE,
  points = 10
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
  the colors encode response categories, or when they encode up to eight
  items (`facet = FALSE`), that is, as long as the items have distinct
  colors. The legend of the groups in a multiple-group model is always
  shown.

- ci:

  logical; if `TRUE`, draw pointwise confidence bands that show how
  uncertain the curves are, given the standard errors of the item
  parameters (delta method). Needs a model fitted with `SE = TRUE`.

- ci_level:

  confidence level, `.95` by default.

- empirical:

  logical; if `TRUE`, add the observed response proportions, so that
  they can be compared with the curves, with confidence intervals at
  `ci_level`. As theta is not observed, every person counts toward each
  point with the posterior density of their theta at that point (Stone,
  2000). The points cover the latent mean plus/minus two standard
  deviations.

- points:

  number of points per curve for `empirical = TRUE`.

## Value

a ggplot object.

## Details

Response categories are labelled as mirt scores them: consecutive values
starting at the lowest observed response. This matches the raw data when
every response option was used. If an option was never chosen (e.g. an
item scored 1, 2, 4 with no 3), mirt recodes the item to consecutive
values when fitting (it prints a message saying so) and does not keep
the original values, so the labels show the recoded values (1, 2, 3).

## How to read this plot

For dichotomous items, the curve shows the probability of a correct
response as a function of theta. Its position reflects the difficulty of
the item (further right means more difficult) and its steepness the
discrimination. Flat curves indicate items that hardly distinguish
between people with low and high values of theta. For polytomous items,
there is one curve per response category. Ideally, each category is the
most likely response in some range of theta. A category whose curve is
never the highest is rarely the best description of a person and may be
merged with a neighboring category.

With `empirical = TRUE`, the points lie on the curves, apart from
sampling error, if the model is correct. Points that depart from a curve
systematically, e.g. because they rise less steeply or level off above
zero, show where and how the item misfits. Where a person is located on
theta is itself inferred with the model, which pulls the points toward
the curves. The shorter the test, the stronger this effect: with only a
handful of items, points close to the curves are no proof of a good fit.
Neighboring points are based on largely the same persons and are
therefore not independent. See
[`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md)
for fit statistics.

For multiple-group models, items whose curves differ between the groups
show differential item functioning. Groups are distinguished by color if
all items are dichotomous and have their own panel, and by line type
otherwise.

## References

Stone CA. (2000). Monte Carlo based null distribution for an alternative
goodness-of-fit test statistic in IRT models. Journal of Educational
Measurement, 37(1), 58-75.

## See also

[Understanding the
uncertainty](https://masurp.github.io/ggmirt/articles/uncertainty.html)
explains what the confidence intervals include and what they leave out.

[Checking a
model](https://masurp.github.io/ggmirt/articles/checking-models.html)
for a worked example of all checks.

[`traceData()`](https://masurp.github.io/ggmirt/reference/model-data.md)
for the plotted values as a data frame, and
[`traceCompare()`](https://masurp.github.io/ggmirt/reference/traceCompare.md)
to compare the curves of several models.

## Examples

``` r
library(mirt)
library(ggmirt)

# Dichotomous items
data <- expand.table(LSAT7)
mod <- mirt(data, 1, verbose = FALSE)
tracePlot(mod)

tracePlot(mod, items = c(1, 2, 3), theta_range = c(-5, 5),
          facet = FALSE)


# Polytomous items (graded response model)
mod_grm <- mirt(Science, 1, itemtype = "graded", verbose = FALSE)
tracePlot(mod_grm)

tracePlot(mod_grm, items = c("Comfort", "Work"))


# Observed proportions and confidence bands
mod_se <- mirt(data, 1, SE = TRUE, verbose = FALSE)
tracePlot(mod_se, empirical = TRUE)

tracePlot(mod_se, ci = TRUE)


# Multiple groups
group <- rep(c("A", "B"), length.out = nrow(data))
mod_mg <- multipleGroup(data, 1, group = group, verbose = FALSE)
tracePlot(mod_mg)

```
