# Tidy data behind the plots

These functions return the values that the plots of ggmirt show, as data
frames in long format: one row per point of a curve, or per parameter.
Use them to build your own plots, to report values at certain levels of
theta, or to combine several models.

## Usage

``` r
traceData(
  model,
  items = NULL,
  theta_range = c(-4, 4),
  theta = NULL,
  ci = FALSE,
  ci_level = 0.95
)

itemInfoData(
  model,
  items = NULL,
  theta_range = c(-4, 4),
  theta = NULL,
  ci = FALSE,
  ci_level = 0.95
)

itemScoreData(
  model,
  items = NULL,
  theta_range = c(-4, 4),
  theta = NULL,
  ci = FALSE,
  ci_level = 0.95
)

testCurveData(
  model,
  what = c("info", "se", "reliability", "score"),
  theta_range = c(-4, 4),
  theta = NULL,
  ci = FALSE,
  ci_level = 0.95
)

itemParData(model, items = NULL, ci = FALSE, ci_level = 0.95)
```

## Arguments

- model:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html),
  or of class `MultipleGroupClass` returned by
  [`multipleGroup()`](https://philchalmers.github.io/mirt/reference/multipleGroup.html).
  It must be unidimensional. `itemParData()` also needs item locations:
  nominal items and the item types `"grsm"` and `"sequential"` are not
  supported.

- items:

  items to include, as indices or names. Defaults to all items.

- theta_range:

  numeric vector of length 2. The curves are computed from its lower to
  its upper end in steps of .01.

- theta:

  numeric vector of the values of theta at which to compute the curves,
  e.g. `c(-1, 0, 1)`. Replaces `theta_range` if given.

- ci:

  logical; if `TRUE`, add the confidence limits `lower` and `upper`.
  Needs a model fitted with `SE = TRUE`.

- ci_level:

  confidence level, `.95` by default.

- what:

  the test-level curves to return, one or several of `"info"` (test
  information), `"se"` (standard error of measurement), `"reliability"`
  (conditional reliability) and `"score"` (expected sum score). All by
  default.

## Value

a data frame. All functions add the column `group` for multiple-group
models, and `lower` and `upper` if `ci = TRUE`. The other columns are

- `traceData()`: `item`, `theta`, `category` (the response value) and
  `prob`;

- `itemInfoData()`: `item`, `theta` and `info`;

- `itemScoreData()`: `item`, `theta` and `score`;

- `testCurveData()`: `curve` (see `what`), `theta` and `value`;

- `itemParData()`: `item`, `parameter` (`"a"`; `"b"` or `"b1"`, `"b2"`,
  ... for thresholds; `"g"` and `"u"` for the asymptotes), `value` and
  `fixed` (whether the parameter was fixed instead of estimated; such
  parameters have no confidence limits).

`item`, `category` and `curve` are factors, in the order of the model or
of the arguments.

## Details

|  |  |
|----|----|
| **Function** | **Values of** |
| `traceData()` | [`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md): probability of each response category |
| `itemInfoData()` | [`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md): item information |
| `itemScoreData()` | [`itemScorePlot()`](https://masurp.github.io/ggmirt/reference/itemScorePlot.md): expected item score |
| `testCurveData()` | [`testInfoPlot()`](https://masurp.github.io/ggmirt/reference/testInfoPlot.md), [`conRelPlot()`](https://masurp.github.io/ggmirt/reference/conRelPlot.md), [`scaleCharPlot()`](https://masurp.github.io/ggmirt/reference/scaleCharPlot.md) |
| `itemParData()` | [`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md), [`itemParTable()`](https://masurp.github.io/ggmirt/reference/itemParTable.md): item parameters |

## See also

[`itemParTable()`](https://masurp.github.io/ggmirt/reference/itemParTable.md)
for a table of the item parameters with one row per item, and
[Understanding the
uncertainty](https://masurp.github.io/ggmirt/articles/uncertainty.html)
for what the confidence limits include.

## Examples

``` r
library(mirt)
library(ggmirt)

data <- expand.table(LSAT7)
mod <- mirt(data, 1, SE = TRUE, verbose = FALSE)

head(traceData(mod))
#>     item theta category      prob
#> 1 Item.1 -4.00        0 0.8904788
#> 2 Item.1 -3.99        0 0.8895116
#> 3 Item.1 -3.98        0 0.8885369
#> 4 Item.1 -3.97        0 0.8875547
#> 5 Item.1 -3.96        0 0.8865650
#> 6 Item.1 -3.95        0 0.8855676

# Values at certain levels of theta, with confidence limits
itemInfoData(mod, items = 1:2, theta = c(-1, 0, 1), ci = TRUE)
#>     item theta       info      lower      upper
#> 1 Item.1    -1 0.20323959 0.09348597 0.44184524
#> 2 Item.1     0 0.11408804 0.06324724 0.20579680
#> 3 Item.1     1 0.05072137 0.03798893 0.06772123
#> 4 Item.2    -1 0.28670641 0.16075508 0.51134041
#> 5 Item.2     0 0.24915336 0.13884159 0.44710953
#> 6 Item.2     1 0.13332185 0.09575316 0.18563060
testCurveData(mod, what = c("se", "reliability"), theta = 0)
#>         curve theta     value
#> 1          se     0 1.0438236
#> 2 reliability     0 0.4785679

itemParData(mod)
#>      item parameter      value fixed
#> 1  Item.1         a  0.9879254 FALSE
#> 2  Item.1         b -1.8787456 FALSE
#> 3  Item.1         g  0.0000000  TRUE
#> 4  Item.1         u  1.0000000  TRUE
#> 5  Item.2         a  1.0808847 FALSE
#> 6  Item.2         b -0.7475160 FALSE
#> 7  Item.2         g  0.0000000  TRUE
#> 8  Item.2         u  1.0000000  TRUE
#> 9  Item.3         a  1.7058006 FALSE
#> 10 Item.3         b -1.0576962 FALSE
#> 11 Item.3         g  0.0000000  TRUE
#> 12 Item.3         u  1.0000000  TRUE
#> 13 Item.4         a  0.7651853 FALSE
#> 14 Item.4         b -0.6351358 FALSE
#> 15 Item.4         g  0.0000000  TRUE
#> 16 Item.4         u  1.0000000  TRUE
#> 17 Item.5         a  0.7357980 FALSE
#> 18 Item.5         b -2.5204102 FALSE
#> 19 Item.5         g  0.0000000  TRUE
#> 20 Item.5         u  1.0000000  TRUE

# The data frames can be plotted directly
library(ggplot2)
ggplot(itemScoreData(mod), aes(theta, score, color = item)) +
  geom_line() +
  theme_ggmirt()

```
