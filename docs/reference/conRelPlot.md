# Plotting conditional reliability

Takes a fitted mirt model and plots the conditional reliability curve,
\\r\_{xx}(\theta) = I(\theta) / (I(\theta) + 1/\sigma^2)\\, where
\\I(\theta)\\ is the test information and \\\sigma^2\\ the estimated
latent variance. Inspired by code from Phil Chalmers (author of `mirt`).

## Usage

``` r
conRelPlot(
  model,
  theta_range = c(-4, 4),
  color = "#A3302F",
  title = "Conditional Reliability",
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

The curve shows the reliability of the test as a function of theta, on
the familiar metric from 0 to 1. Unlike a single coefficient such as
Cronbach's alpha, it shows for which people the test is reliable. Common
benchmarks (e.g. .70 or .80) can be applied to find the range of theta
in which the test is sufficiently reliable. For multiple-group models,
there is one curve per group, based on the latent variance of that
group.

## See also

[Understanding the
uncertainty](https://masurp.github.io/ggmirt/articles/uncertainty.html)
explains what the confidence intervals include and what they leave out.

## Examples

``` r
library(mirt)
#> Warning: package ‘mirt’ was built under R version 4.4.1
#> Loading required package: stats4
#> Loading required package: lattice
library(ggmirt)

data <- expand.table(LSAT7)
mod <- mirt(data, 1, verbose = FALSE)
conRelPlot(mod)


# Confidence band (needs standard errors)
mod_se <- mirt(data, 1, SE = TRUE, verbose = FALSE)
conRelPlot(mod_se, ci = TRUE)

```
