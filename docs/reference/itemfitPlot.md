# Plotting itemfit estimates

Takes a fitted mirt model and plots item fit statistics computed with
[`mirt::itemfit()`](https://philchalmers.github.io/mirt/reference/itemfit.html):
either infit and outfit mean-squares, or the RMSEA of a chi-square type
statistic such as S-X2, with significantly misfitting items highlighted.
Infit and outfit stem from the Rasch tradition; S-X2 is the more common
choice for 2PL, 3PL, graded and similar models.

## Usage

``` r
itemfitPlot(
  model,
  fit_stats = "infit",
  color = "#A3302F",
  shape = 17,
  title = NULL,
  alpha = 0.05,
  p.adjust = "none",
  ...
)
```

## Arguments

- model:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html),
  or of class `MultipleGroupClass` returned by
  [`multipleGroup()`](https://philchalmers.github.io/mirt/reference/multipleGroup.html).

- fit_stats:

  fit statistic passed to
  [`mirt::itemfit()`](https://philchalmers.github.io/mirt/reference/itemfit.html):
  `"infit"` (default; infit and outfit), `"S_X2"` (Orlando & Thissen,
  2000), `"X2"`, `"G2"` or `"PV_Q1"`.

- color:

  color of the item points. For all statistics other than `"infit"`,
  color of the significantly misfitting items; the others are grey.

- shape:

  shape of the item points.

- title:

  title for the plot. Depends on `fit_stats` by default.

- alpha:

  significance level below which an item is highlighted as misfitting.
  Ignored for `"infit"`.

- p.adjust:

  method used to adjust the p-values for the number of items, e.g.
  `"fdr"` or `"holm"`, see
  [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html). `"none"`
  by default, as in
  [`mirt::itemfit()`](https://philchalmers.github.io/mirt/reference/itemfit.html).
  Ignored for `"infit"`.

- ...:

  further arguments passed to
  [`mirt::itemfit()`](https://philchalmers.github.io/mirt/reference/itemfit.html),
  e.g. `na.rm = TRUE`, which `"S_X2"` needs if there are missing
  responses.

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
location, infit to those of persons close to it. Values between 0.5 and
1.5 are considered productive for measurement (Linacre, 2002).

The other statistics compare the observed and expected frequencies of
the responses across groups of persons. The plot shows the RMSEA, which
puts the size of the misfit on a scale that is comparable across items
with different degrees of freedom; 0 means no misfit beyond sampling
error. Highlighted items deviate significantly from the model. In large
samples even trivial deviations become significant, so consider size and
significance together. To see where an item misfits, use
`tracePlot(model, empirical = TRUE)`.

## Which statistic to use

|  |  |
|----|----|
| **Model or situation** | **Typical choice** |
| Rasch, partial credit | `"infit"`; `"S_X2"` for a test |
| 2PL, 3PL | `"S_X2"` |
| Graded, generalized partial credit | `"S_X2"` |
| Nominal | `"PV_Q1"` |
| Multidimensional | `"S_X2"` or `"infit"`; others not available |
| Missing responses | `"PV_Q1"` or `"infit"`; `"S_X2"` only with `na.rm = TRUE` |

Avoid `"X2"` and `"G2"` in short tests: they treat the estimated theta
as known and flag nearly every item even if the model is correct.
`"PV_Q1"` is conservative and uses random draws, so call
[`set.seed()`](https://rdrr.io/r/base/Random.html) first. Infit and
outfit say little about models that estimate a discrimination for each
item. The article [Checking a
model](https://masurp.github.io/ggmirt/articles/checking-models.html#which-item-fit-statistic)
explains the reasons.

## Multiple groups

For multiple-group models, the fit in each group is shown in its own row
of panels.

## References

- Linacre JM. (2002). What do Infit and Outfit, Mean-square and
  Standardized mean? Rasch Measurement Transactions, 16(2), p.878.
  https://www.rasch.org/rmt/rmt162f.htm

- Orlando M, Thissen D. (2000). Likelihood-based item-fit indices for
  dichotomous item response theory models. Applied Psychological
  Measurement, 24(1), 50-64.

## See also

[Checking a
model](https://masurp.github.io/ggmirt/articles/checking-models.html)
for a worked example of all checks.

## Examples

``` r
library(mirt)
library(ggmirt)

data <- expand.table(LSAT7)
mod <- mirt(data, 1, verbose = FALSE)
itemfitPlot(mod)


# S-X2 with p-values adjusted for the number of items
itemfitPlot(mod, fit_stats = "S_X2", p.adjust = "fdr")

```
