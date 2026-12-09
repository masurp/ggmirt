# Person parameter distribution

Visualizes the distribution of estimated person ability (theta)
parameters from a fitted mirt model. Works with both unidimensional and
multidimensional models. For multidimensional models, each dimension
gets its own panel.

## Usage

``` r
personDist(
  model,
  theta_range = c(-4, 4),
  density = FALSE,
  bins = 35,
  title = "Person Parameter Distribution"
)
```

## Arguments

- model:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html).

- theta_range:

  numeric vector of length 2 specifying the x-axis range (default:
  `c(-4, 4)`).

- density:

  logical; if `TRUE`, a smoothed density curve is plotted instead of a
  histogram (default: `FALSE`).

- bins:

  integer; number of histogram bins (default: `35`). Ignored when
  `density = TRUE`.

- title:

  character string for the plot title.

## Value

a ggplot object.

## Examples

``` r
library(mirt)
library(ggmirt)

data <- expand.table(LSAT7)
mod <- mirt(data, 1)
#> 

personDist(mod)
#> Warning: Removed 2 rows containing missing values or values outside the scale range
#> (`geom_bar()`).

personDist(mod, density = TRUE)

personDist(mod, theta_range = c(-3, 3), bins = 10) +
  ggplot2::theme_classic()
#> Warning: Removed 2 rows containing missing values or values outside the scale range
#> (`geom_bar()`).

```
