# Plotting itemfit estimates

Takes a fitted mirt model and plots item infit and outfit mean-square
statistics, computed with
[`mirt::itemfit()`](https://philchalmers.github.io/mirt/reference/itemfit.html).
Items with values between 0.5 and 1.5 are considered productive for
measurement (Linacre, 2002).

## Usage

``` r
itemfitPlot(
  model,
  fit_stats = "infit",
  color = "#A3302F",
  shape = 17,
  title = "Item Infit and Outfit Statistics",
  ...
)
```

## Arguments

- model:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html).

- fit_stats:

  fit statistic passed to
  [`mirt::itemfit()`](https://philchalmers.github.io/mirt/reference/itemfit.html).
  Only `"infit"` is currently supported for plotting.

- color:

  color of the item points.

- shape:

  shape of the item points.

- title:

  title for the plot.

- ...:

  further arguments passed to
  [`mirt::itemfit()`](https://philchalmers.github.io/mirt/reference/itemfit.html).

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
itemfitPlot(mod)

```
