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

## How to read this plot

Infit and outfit mean-squares compare the observed responses with those
expected under the model. A value of 1 means that they match. Values
above 1 indicate responses that are more erratic than expected
(underfit), which is the more serious problem, as it degrades the
measurement. Values below 1 indicate responses that are more predictable
than expected (overfit), which makes an item somewhat redundant. Outfit
is sensitive to unexpected responses of persons far from the item's
location, infit to those of persons close to it.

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
