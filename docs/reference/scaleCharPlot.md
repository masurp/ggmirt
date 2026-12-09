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
  title = "Scale Characteristic Curve"
)
```

## Arguments

- model:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html).

- theta_range:

  numeric vector of length 2 giving the x-axis range.

- color:

  color of the line.

- title:

  title for the plot.

## Value

a ggplot object.

## How to read this plot

The curve translates theta into the expected sum score. It shows which
sum score a person with a given theta is expected to obtain. Where the
curve is steep, a small difference in theta leads to a large difference
in the sum score, so the sum score distinguishes well between people.
Where it is flat (typically at the extremes), people with different
values of theta obtain nearly the same sum score.

## Examples

``` r
library(mirt)
library(ggmirt)

data <- expand.table(LSAT7)
mod <- mirt(data, 1, verbose = FALSE)
scaleCharPlot(mod)

```
