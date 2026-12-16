# Person parameter distribution

Visualizes the distribution of estimated person ability (theta)
parameters from a fitted mirt model. Works with both unidimensional and
multidimensional models. Each dimension of a multidimensional model and
each group of a multiple-group model gets its own panel.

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
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html),
  or of class `MultipleGroupClass` returned by
  [`multipleGroup()`](https://philchalmers.github.io/mirt/reference/multipleGroup.html).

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

## How to read this plot

The plot shows how the estimated person parameters are distributed.
Theta is scaled like a z-score, so most people are expected between -3
and 3. A distribution that piles up at one end indicates a floor or
ceiling effect: the test is too difficult or too easy to distinguish
between these people.

## Examples

``` r
library(mirt)
library(ggmirt)

data <- expand.table(LSAT7)
mod <- mirt(data, 1)
#> 

personDist(mod)

personDist(mod, density = TRUE)

personDist(mod, theta_range = c(-3, 3), bins = 10) +
  ggplot2::theme_classic()

```
