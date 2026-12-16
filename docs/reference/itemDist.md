# Item difficulty distribution

Visualizes the distribution of item location parameters (difficulties)
from a fitted mirt model. For dichotomous items a single difficulty (b)
per item is plotted. For polytomous items with ordered categories (e.g.
graded response, (generalized) partial credit), every threshold
parameter is shown as a separately colored point, from light (lowest) to
dark (highest). Items are sorted by their (mean) location.

## Usage

``` r
itemDist(
  model,
  theta_range = c(-4, 4),
  title = "Item Difficulty Distribution",
  ...,
  colors = NULL,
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

- theta_range:

  numeric vector of length 2 specifying the x-axis range (default:
  `c(-4, 4)`). The range is widened automatically (to whole numbers) if
  any item location falls outside it, up to -6 and 6. Locations beyond
  that (typically badly estimated items) are drawn at the edge of the
  axis and labelled with their value, e.g. "13.2 \>". A range you set
  wider than +/-6 is kept. To zoom in deliberately, add
  `ggplot2::coord_cartesian(xlim = ...)` to the returned plot.

- title:

  character string for the plot title.

- ...:

  additional arguments passed to `geom_point()`, e.g. `size` or `shape`
  (defaults: triangles of size 2.5). `color` sets the point color when
  all items are dichotomous; it is ignored when thresholds are colored
  (use `colors` instead).

- colors:

  character vector of colors for the thresholds of polytomous items,
  passed to `scale_color_manual()`. Ignored when all items are
  dichotomous.

- ci:

  logical; if `TRUE`, draw a confidence interval around each location.
  Intervals that extend beyond the axis are cut off at its edge. The
  thresholds of an item are then drawn slightly below each other, so
  that their intervals do not overlap. Needs a model fitted with
  `SE = TRUE`.

- ci_level:

  confidence level, `.95` by default.

## Value

a ggplot object.

## Details

Nominal-response items have no difficulty parameters, and some item
types (e.g. `"grsm"`, `"sequential"`) cannot be converted to the IRT
parameterization by mirt; for those models the function stops with an
explanatory error.

## How to read this plot

Each point is the location of an item (or of one of its thresholds) on
the theta scale. Points further to the right belong to items that are
more difficult, or to categories that require more of the trait. A good
test has locations that are spread over the range in which it is
supposed to measure. Gaps indicate regions without informative items,
and several items at the same location are partly redundant. Wide
confidence intervals (`ci = TRUE`) are typical of items that
discriminate poorly or that are much too easy or too difficult for the
sample.

For multiple-group models, the locations in each group are shown in
different colors if all items are dichotomous, and in separate panels
otherwise.

## See also

[Understanding the
uncertainty](https://masurp.github.io/ggmirt/articles/uncertainty.html)
explains what the confidence intervals include and what they leave out.

## Examples

``` r
library(mirt)
library(ggmirt)

# Dichotomous model
data <- expand.table(LSAT7)
mod <- mirt(data, 1, verbose = FALSE)
itemDist(mod)

itemDist(mod, size = 3, shape = 17, color = "blue")


# Graded response model
mod_grm <- mirt(Science, 1, itemtype = "graded", verbose = FALSE)
itemDist(mod_grm, size = 3, shape = 17)

itemDist(mod_grm, colors = c("b" = "black", "b1" = "steelblue",
                             "b2" = "orange", "b3" = "forestgreen"))


# Confidence intervals (need standard errors)
mod_se <- mirt(data, 1, SE = TRUE, verbose = FALSE)
itemDist(mod_se, ci = TRUE)

```
