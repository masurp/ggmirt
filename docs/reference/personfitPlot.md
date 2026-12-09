# Plotting personfit estimates

Takes a fitted mirt model and plots the distribution of person infit and
outfit statistics, computed with
[`mirt::personfit()`](https://philchalmers.github.io/mirt/reference/personfit.html).
The idea is to show how many individuals have a response pattern that
does not align with the model. Ideally the share of misfitting response
patterns is low (e.g. \< 5%). Misfitting persons are highlighted in red.

## Usage

``` r
personfitPlot(model, std = TRUE, title = "Person Infit and Outfit Statistics")
```

## Arguments

- model:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html).

- std:

  logical; if `TRUE` (default), standardized (z) infit and outfit
  statistics are shown with cut-offs at +/-1.96. If `FALSE`, mean-square
  statistics are shown with cut-offs at 0.5 and 1.5.

- title:

  title for the plot.

## Value

a ggplot object.

## References

- Linacre JM. (2002). What do Infit and Outfit, Mean-square and
  Standardized mean? Rasch Measurement Transactions, 16(2), p.878.
  https://www.rasch.org/rmt/rmt162f.htm

## Examples

``` r
library(mirt)
library(ggmirt)

data <- expand.table(LSAT7)
mod <- mirt(data, 1, verbose = FALSE)
personfitPlot(mod, std = FALSE)

```
