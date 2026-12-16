# Plotting the size of differential item functioning

Takes a model fitted with
[`mirt::multipleGroup()`](https://philchalmers.github.io/mirt/reference/multipleGroup.html)
and shows for each item how much the expected score differs between the
groups for people with the same theta (differential item functioning,
DIF).

## Usage

``` r
difPlot(
  model,
  items = NULL,
  effect_size = c("SIDS", "UIDS"),
  reference = NULL,
  title = "Differential Item Functioning"
)
```

## Arguments

- model:

  an object of class `MultipleGroupClass` returned by
  [`multipleGroup()`](https://philchalmers.github.io/mirt/reference/multipleGroup.html).

- items:

  items to plot, as indices or names. Defaults to all items. The anchor
  items have an effect size of 0 by construction.

- effect_size:

  one or more of `"SIDS"`, `"UIDS"` and `"ESSD"`, each shown in its own
  panel.

- reference:

  name of the reference group. Defaults to the first group of the model.
  All other groups are compared with it.

- title:

  title for the plot.

## Value

a ggplot object.

## Details

The effect sizes follow Meade (2010). For every person in the focal
group, the expected item score is computed twice: with the item
parameters of the person's own group and with those of the reference
group, both at the person's estimated theta (EAP). The differences
(focal minus reference) are then summarized:

- `"SIDS"`:

  signed item difference in the sample: their mean, in score points.
  Differences in opposite directions cancel out.

- `"UIDS"`:

  unsigned item difference in the sample: the mean of their absolute
  values, in score points. Nothing cancels out.

- `"ESSD"`:

  expected score standardized difference: the mean difference divided by
  the pooled standard deviation of the expected scores, on the metric of
  Cohen's d.

## The groups need a common scale

Theta is only comparable between groups if the model links them: some
items (anchors) must have equal parameters in all groups, and the latent
means and variances of the other groups must be estimated, e.g.
`multipleGroup(data, 1, group, invariance = c("free_means", "free_var", "Item.1", "Item.2"))`.
Otherwise, any difference between the groups in the latent trait itself
shows up as DIF in every item. The function warns if the latent means
are the same fixed value in all groups. It cannot check whether the
anchors are well chosen.

## How to read this plot

Values to the right of 0 in the SIDS panel mean that members of the
focal group are expected to score higher on the item than equally able
members of the reference group; values to the left, that they are
expected to score lower. Compare SIDS with UIDS: if they have the same
size, the item favors the same group everywhere (uniform DIF). If UIDS
is clearly larger, the direction depends on theta (non-uniform DIF).
Judge the size against the range of the item score: .1 is a tenth of a
point. For ESSD, the lines mark the conventional benchmarks for small
(.2), medium (.5) and large (.8) effects.

The plot shows how large DIF is, not whether it is statistically
significant; see
[`mirt::DIF()`](https://philchalmers.github.io/mirt/reference/DIF.html)
for tests. Use
[`itemScorePlot()`](https://masurp.github.io/ggmirt/reference/itemScorePlot.md)
to see where on the theta scale an item differs and
[`scaleCharPlot()`](https://masurp.github.io/ggmirt/reference/scaleCharPlot.md)
for the consequences for the sum score.

## References

Meade AW. (2010). A taxonomy of effect size measures for the
differential functioning of items and scales. Journal of Applied
Psychology, 95(4), 728-743.

## See also

[Methods and
formulas](https://masurp.github.io/ggmirt/articles/methods.html) for how
the effect sizes are computed.

## Examples

``` r
library(mirt)
library(ggmirt)

# Simulate two groups. Item 5 is more difficult for group B.
set.seed(1)
a <- matrix(rep(1.2, 8))
d <- matrix(c(-1, -.5, 0, .5, 1, 0, .5, -.5))
d_b <- d
d_b[5] <- 0
data <- rbind(simdata(a, d, 500, "2PL"), simdata(a, d_b, 500, "2PL"))
group <- rep(c("A", "B"), each = 500)

# Items 1 to 4 link the groups
mod <- multipleGroup(data, 1, group = group, verbose = FALSE,
                     invariance = c("free_means", "free_var",
                                    colnames(data)[1:4]))
difPlot(mod)

difPlot(mod, items = 5:8, effect_size = "ESSD")

```
