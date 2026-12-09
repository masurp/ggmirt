# Plotting test information curve

Takes a fitted mirt model and plots the test information curve and the
standard error of measurement, \\SE(\theta) = 1/\sqrt{I(\theta)}\\, as
two panels sharing the theta axis. Each panel has its own y-axis, so
both curves are read off their true scale.

## Usage

``` r
testInfoPlot(
  model,
  theta_range = c(-4, 4),
  adj_factor = NULL,
  title = "Test Information Curve"
)
```

## Arguments

- model:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html).

- theta_range:

  numeric vector of length 2 giving the x-axis range.

- adj_factor:

  deprecated and ignored. It scaled the standard error to overlay it on
  the information curve with a secondary axis; the two curves are now
  shown in separate panels.

- title:

  title for the plot.

## Value

a ggplot object.

## How to read this plot

The upper panel shows how much information the test provides at each
level of theta, the lower panel the resulting standard error of
measurement. The test measures most precisely where information peaks
and the standard error is lowest. A narrow peak means that the test is
precise only for a small range of theta. Compare the peak with the
person distribution (see
[`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md))
to judge whether the test is precise where the people are.

## Examples

``` r
library(mirt)
library(ggmirt)

data <- expand.table(LSAT7)
mod <- mirt(data, 1, verbose = FALSE)
testInfoPlot(mod)

```
