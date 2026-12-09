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
  `c(-4, 4)`). Persons with estimates outside this range are not shown;
  ggplot2 then gives a warning that states how many were removed.

- density:

  logical; if `TRUE`, a smoothed density curve is plotted instead of a
  histogram (default: `FALSE`).

- bins:

  integer; number of histogram bins (default: `35`). The bins are of
  equal width and span `theta_range` exactly. Ignored when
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
