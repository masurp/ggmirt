# Scale Characteristic Curve

Once model-based theta score estimates are computed, it often is of
interest to transform those estimates into the original scale metric. A
scale characteristic function transforms estimated theta scores to
expected true scores (sum scores) in the original scale metric, which
provides a more familiar frame of reference for interpreting scores.
This function visualizes that transformation. Works for dichotomous,
polytomous and mixed item types.

## Usage

``` r
scaleCharPlot(
  model,
  theta_range = c(-4, 4),
  color = "#A3302F",
  title = "Scale Characteristic Curve",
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

  numeric vector of length 2 giving the x-axis range.

- color:

  color of the line. Ignored for multiple-group models, where color
  distinguishes the groups.

- title:

  title for the plot.

- ci:

  logical; if `TRUE`, draw pointwise confidence bands that show how
  uncertain the curves are, given the standard errors of the item
  parameters (delta method). Needs a model fitted with `SE = TRUE`.

- ci_level:

  confidence level, `.95` by default.

## Value

a ggplot object.

## How to read this plot

The curve translates theta into the expected sum score. It shows which
sum score a person with a given theta is expected to obtain. Where the
curve is steep, a small difference in theta leads to a large difference
in the sum score, so the sum score distinguishes well between people.
Where it is flat (typically at the extremes), people with different
values of theta obtain nearly the same sum score.

For a multiple-group model, the distance between the curves shows how
much differential item functioning adds up across the test: people with
the same theta, but from different groups, are expected to obtain
different sum scores wherever the curves diverge.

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
scaleCharPlot(mod)


# Confidence band (needs standard errors)
mod_se <- mirt(data, 1, SE = TRUE, verbose = FALSE)
scaleCharPlot(mod_se, ci = TRUE)

```
