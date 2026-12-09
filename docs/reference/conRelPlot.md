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
  title = "Conditional Reliability"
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

The curve shows the reliability of the test as a function of theta, on
the familiar metric from 0 to 1. Unlike a single coefficient such as
Cronbach's alpha, it shows for which people the test is reliable. Common
benchmarks (e.g. .70 or .80) can be applied to find the range of theta
in which the test is sufficiently reliable.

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
#> Warning: No fonts detected on your system. Using an empty font.

```
