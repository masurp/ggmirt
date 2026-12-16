# Table of item parameters and item fit

Collects the parameters of all items, their confidence intervals and an
item fit statistic in one data frame with a row per item. With
`format = TRUE`, the values are rounded and turned into text for a
publication.

## Usage

``` r
itemParTable(
  model,
  items = NULL,
  ci = FALSE,
  ci_level = 0.95,
  fit_stats = "S_X2",
  p.adjust = "none",
  format = FALSE,
  digits = 2,
  ...
)
```

## Arguments

- model:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html),
  or of class `MultipleGroupClass` returned by
  [`multipleGroup()`](https://philchalmers.github.io/mirt/reference/multipleGroup.html).
  It must be unidimensional and have item locations: nominal items and
  the item types `"grsm"` and `"sequential"` are not supported.

- items:

  numeric or character vector of the items to include (positions or
  names). All items by default. The fit statistics always refer to the
  whole test, and p-values are adjusted for all of its items.

- ci:

  logical; if `TRUE`, add confidence intervals. Needs a model fitted
  with `SE = TRUE`. Intervals of `g` and `u` are computed on the logit
  scale, so that they stay between 0 and 1. If one covers nearly this
  whole range, the data say little about the parameter.

- ci_level:

  confidence level, `.95` by default.

- fit_stats:

  item fit statistic: `"S_X2"` (default), `"infit"` (infit and outfit),
  `"X2"`, `"G2"` or `"PV_Q1"`, or `NULL` for a table without fit. See
  [`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md)
  for which one to choose.

- p.adjust:

  method used to adjust the p-values for the number of items, see
  [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html). `"none"`
  by default.

- format:

  logical; if `TRUE`, return text that is ready to be printed, e.g.
  `"0.99 [0.64, 1.34]"`. By default, all values are numbers.

- digits:

  number of decimals if `format = TRUE`. The RMSEA and p-values always
  have three.

- ...:

  further arguments passed to
  [`mirt::itemfit()`](https://philchalmers.github.io/mirt/reference/itemfit.html),
  e.g. `na.rm = TRUE`, which `"S_X2"` needs if there are missing
  responses.

## Value

a data frame with one row per item (and group), in the order of the
model or of `items`. The columns are

- `item`, and `group` for multiple-group models;

- `a` (discrimination), `b` (difficulty) or `b1`, `b2`, ...
  (thresholds), and `g` and `u` (lower and upper asymptote) if any item
  has an asymptote other than 0 and 1;

- with `ci = TRUE`, the limits of each parameter, e.g. `a_lower` and
  `a_upper`, which are missing for fixed parameters;

- the fit statistic, `df`, `RMSEA` and `p`, or `infit` and `outfit`.

With `format = TRUE`, all columns are text, the intervals follow the
estimates in brackets, and empty cells mean that an item does not have
the parameter, or that its fit could not be computed (in short tests,
S-X2 may have no degrees of freedom left).

## See also

[`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md)
with `ridges = TRUE` for a plot that shows where and how well each item
measures, and
[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md)
for the locations with intervals.

## Examples

``` r
library(mirt)
library(ggmirt)

data <- expand.table(LSAT7)
mod <- mirt(data, 1, SE = TRUE, verbose = FALSE)
itemParTable(mod)
#>     item         a          b       S_X2 df      RMSEA            p
#> 1 Item.1 0.9879254 -1.8787456  4.7490940  2 0.03709344 0.0930566328
#> 2 Item.2 1.0808847 -0.7475160 14.4526794  2 0.07894664 0.0007271777
#> 3 Item.3 1.7058006 -1.0576962  1.2702173  2 0.00000000 0.5298779101
#> 4 Item.4 0.7651853 -0.6351358  5.2375173  2 0.04025393 0.0728932916
#> 5 Item.5 0.7357980 -2.5204102  0.9406699  2 0.00000000 0.6247929553

# Ready for a paper, e.g. with knitr::kable()
itemParTable(mod, ci = TRUE, p.adjust = "fdr", format = TRUE)
#>     Item                 a                    b  S-X2 df RMSEA    p
#> 1 Item.1 0.99 [0.64, 1.34] -1.88 [-2.40, -1.36]  4.75  2 0.037 .155
#> 2 Item.2 1.08 [0.75, 1.41] -0.75 [-0.96, -0.53] 14.45  2 0.079 .004
#> 3 Item.3 1.71 [1.08, 2.33] -1.06 [-1.28, -0.83]  1.27  2 0.000 .625
#> 4 Item.4 0.77 [0.50, 1.03] -0.64 [-0.89, -0.38]  5.24  2 0.040 .155
#> 5 Item.5 0.74 [0.44, 1.03] -2.52 [-3.39, -1.65]  0.94  2 0.000 .625

# The numbers can be plotted, e.g. as a map of dichotomous items
library(ggplot2)
ggplot(itemParTable(mod), aes(b, a, label = item)) +
  geom_point() +
  geom_text(vjust = -1) +
  theme_ggmirt()

```
