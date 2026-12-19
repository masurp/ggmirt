# Multiple groups and DIF

Comparing groups with a test, such as countries, age groups or
experimental conditions, assumes that the items work the same way in
each group. An item for which this does not hold shows *differential
item functioning* (DIF): people with the same theta, but from different
groups, have different chances of giving a certain response. This
tutorial fits a multiple-group model and uses `ggmirt` to find such
items and to judge how much they matter.

## Data

We simulate 2000 respondents in two groups and eight dichotomous items,
so that we know what the plots should show:

- Group B has a higher latent mean (0.5 instead of 0). This is a true
  difference in the trait, not DIF.
- `Item_5` is more difficult for group B at every level of theta
  (*uniform* DIF).
- `Item_7` discriminates less in group B, so the direction of the
  difference depends on theta (*non-uniform* DIF).

``` r

library(mirt)
library(ggmirt)

set.seed(2024)
a <- matrix(rep(1.3, 8))
d <- matrix(c(-1, -.5, 0, .5, 1, 0, .5, -.5))

a_b <- a
d_b <- d
d_b[5] <- 0
a_b[7] <- .4

data <- rbind(simdata(a, d, 1000, itemtype = "2PL"),
              simdata(a_b, d_b, 1000, itemtype = "2PL", mu = .5))
group <- rep(c("A", "B"), each = 1000)
```

## Fitting a model that links the groups

Theta has no natural zero point. If every parameter was estimated
separately in each group, both groups would have a mean of 0 by
definition, and the true difference between the groups would show up as
a difference in all items. The groups need a common scale, which is
created by *anchor items*: items that are assumed to work the same way
in all groups and whose parameters are constrained to be equal. In
return, the mean and variance of the second group can be estimated.

Here we use the first four items as anchors:

``` r

fit <- multipleGroup(data, 1, group = group, SE = TRUE, verbose = FALSE,
                     invariance = c("free_means", "free_var",
                                    colnames(data)[1:4]))
coef(fit, simplify = TRUE)$B$means
#>        F1 
#> 0.5171293
```

The estimated mean of group B is close to the true value of 0.5.

### Choosing the anchors

In the simulation, we know which items are free of DIF. With real data,
we do not, and DIF in the anchors distorts the results for all other
items. If there are items that are known to work the same way, for
example from earlier studies, use these. Otherwise, the data can help to
find candidates:

1.  Fit a model in which *all* items are constrained to be equal.
2.  For each item, test whether the model improves if only this item is
    allowed to differ (`scheme = "drop"`).
3.  Use items without any sign of DIF as anchors. Prefer those with a
    high discrimination, as they link the groups more precisely (Woods,
    2009).

``` r

all_equal <- multipleGroup(data, 1, group = group, verbose = FALSE,
                           invariance = c("slopes", "intercepts",
                                          "free_means", "free_var"))
DIF(all_equal, which.par = c("a1", "d"), scheme = "drop",
    p.adjust = "fdr", verbose = FALSE)[, c("X2", "df", "p", "adj_p")]
#>            X2 df     p adj_p
#> Item_1  3.051  2 0.218 0.371
#> Item_2  0.265  2 0.876 0.876
#> Item_3  1.431  2 0.489 0.559
#> Item_4  3.395  2 0.183 0.371
#> Item_5 49.945  2     0 0.000
#> Item_6  1.842  2 0.398 0.531
#> Item_7 46.303  2     0 0.000
#> Item_8  2.923  2 0.232 0.371
```

Only `Item_5` and `Item_7` are flagged. All others qualify as anchors,
including the four that we used. This procedure works as long as most
items are free of DIF. If many items are affected, and all in the same
direction, the common scale itself is shifted, and items without DIF may
be flagged instead. No statistic can detect this, so the choice of
anchors also needs a substantive argument.

## How large is the DIF?

[`difPlot()`](https://masurp.github.io/ggmirt/reference/difPlot.md)
gives an overview. For each person in the *focal* group (here B), it
compares the expected score on an item with the one that a person with
the same theta would have in the *reference* group (by default the first
group, here A):

``` r

difPlot(fit)
```

![](multiple-groups_files/figure-html/unnamed-chunk-5-1.png)

The anchors have values of 0 by construction. Two items stand out, and
the comparison of the panels shows how they differ. For `Item_5`, the
signed and the unsigned difference have the same size: group B scores
lower across the whole range of theta. For `Item_7`, the unsigned
difference is clearly larger than the signed one, because differences in
opposite directions partly cancel out. The other two items were
simulated without DIF. Their values are not exactly 0 because the
parameters are estimated separately in each group, so small differences
are to be expected.

Both measures are in points of the item score, here in differences in
the probability of a correct response. `effect_size = "ESSD"` shows the
differences on the metric of Cohen’s d instead.

The plot describes the size of DIF. For significance tests, use
[`mirt::DIF()`](https://philchalmers.github.io/mirt/reference/DIF.html):

``` r

DIF(fit, which.par = c("a1", "d"), items2test = 5:8, scheme = "add",
    p.adjust = "fdr", verbose = FALSE)[, c("X2", "df", "p", "adj_p")]
#>            X2 df     p adj_p
#> Item_5 43.452  2     0  0.00
#> Item_6  0.497  2  0.78  0.78
#> Item_7 37.998  2     0  0.00
#> Item_8  0.654  2 0.721  0.78
```

## Where do the items differ?

[`itemScorePlot()`](https://masurp.github.io/ggmirt/reference/itemScorePlot.md)
shows the expected score on each item in both groups. With `ci = TRUE`,
bands indicate how uncertain the curves are (this requires `SE = TRUE`
when fitting the model):

``` r

itemScorePlot(fit, items = 5:8, ci = TRUE)
```

![](multiple-groups_files/figure-html/unnamed-chunk-7-1.png)

The parallel shift of `Item_5` and the crossing curves of `Item_7` are
the textbook patterns of uniform and non-uniform DIF. For polytomous
items,
[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
additionally shows which response categories are responsible.

[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md)
compares the difficulties directly:

``` r

itemDist(fit, ci = TRUE)
```

![](multiple-groups_files/figure-html/unnamed-chunk-8-1.png)

## Does it matter for the test?

DIF in single items can cancel out or add up.
[`scaleCharPlot()`](https://masurp.github.io/ggmirt/reference/scaleCharPlot.md)
shows the consequences for the sum score:

``` r

scaleCharPlot(fit)
```

![](multiple-groups_files/figure-html/unnamed-chunk-9-1.png)

Where the curves diverge, people with the same theta are expected to get
different sum scores, so that comparing raw scores would be unfair. If
the curves practically coincide, the DIF has few consequences for the
sum score, even if it is significant for some items.

[`testInfoPlot()`](https://masurp.github.io/ggmirt/reference/testInfoPlot.md)
and
[`conRelPlot()`](https://masurp.github.io/ggmirt/reference/conRelPlot.md)
show in the same way whether the test is equally precise in both groups:

``` r

conRelPlot(fit)
```

![](multiple-groups_files/figure-html/unnamed-chunk-10-1.png)

## Polytomous items

With polytomous items, DIF can affect a single response category. We
simulate five items with four categories (0 to 3), of which only the
last contains DIF: people in group B choose its highest category less
readily than people in group A with the same theta.

``` r

set.seed(5)
a_poly <- matrix(rep(1.6, 5))
d_poly <- matrix(rep(c(2.4, 0, -2.4), each = 5), 5) + c(-.4, -.2, 0, .2, .4)
d_poly_b <- d_poly
d_poly_b[5, 3] <- d_poly_b[5, 3] - 1.5

data_poly <- rbind(
  simdata(a_poly, d_poly, 1000, itemtype = "graded"),
  simdata(a_poly, d_poly_b, 1000, itemtype = "graded", mu = .3)
)
fit_poly <- multipleGroup(data_poly, 1, group = group, SE = TRUE, verbose = FALSE,
                          invariance = c("free_means", "free_var",
                                         colnames(data_poly)[1:3]))
difPlot(fit_poly)
```

![](multiple-groups_files/figure-html/unnamed-chunk-11-1.png)

`Item_5` stands out. The values are now in points on a scale from 0 to
3: at the same theta, group B scores about 0.13 points lower on average.
The category curves show the reason:

``` r

tracePlot(fit_poly, items = "Item_5")
```

![](multiple-groups_files/figure-html/unnamed-chunk-12-1.png)

The curves of the two lowest categories are nearly the same in both
groups. The curve of the highest category is shifted to the right in
group B, where people stay in the second-highest category for longer. A
possible reason is that the label of this category sounds more extreme
in one of the languages or cultures.

[`itemScorePlot()`](https://masurp.github.io/ggmirt/reference/itemScorePlot.md)
shows what this means for the item score:

``` r

itemScorePlot(fit_poly, items = "Item_5", ci = TRUE)
```

![](multiple-groups_files/figure-html/unnamed-chunk-13-1.png)

The groups differ only above the average. An analysis of the mean score
alone would miss that people with low values are not affected.

## Persons and fit

[`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md)
draws the person estimates of each group in its own panel:

``` r

personDist(fit)
```

![](multiple-groups_files/figure-html/unnamed-chunk-14-1.png)

The fit plots work per group as well. An item may fit well in one group
and poorly in the other:

``` r

itemfitPlot(fit, fit_stats = "S_X2", p.adjust = "fdr")
```

![](multiple-groups_files/figure-html/unnamed-chunk-15-1.png)

## What does not work

The composite plots
[`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
and
[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
and the comparison of two models,
[`testInfoCompare()`](https://masurp.github.io/ggmirt/reference/testInfoCompare.md),
need a model with a single group. For these, extract one group at a
time:

``` r

itempersonMap(extract.group(fit, "B"), title = "Group B")
```

![](multiple-groups_files/figure-html/unnamed-chunk-16-1.png)

Do not use extracted groups for fit statistics. `mirt` returns wrong
values for some of them, for example for the infit of items that are
scored from 1.
[`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md),
[`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md)
and
[`localDepPlot()`](https://masurp.github.io/ggmirt/reference/localDepPlot.md)
stop with an error in these cases. Pass them the full multiple-group
model, as above.

## Where to go next

- [Reading the
  plots](https://masurp.github.io/ggmirt/articles/interpreting-plots.html):
  what a good and a problematic pattern looks like in each plot
- [Methods and
  formulas](https://masurp.github.io/ggmirt/articles/methods.html#differential-item-functioning):
  how the effect sizes are computed
- [Polytomous
  models](https://masurp.github.io/ggmirt/articles/polytomous-models.md):
  models for items with more than two categories
- [FAQ](https://masurp.github.io/ggmirt/articles/faq.html): common
  questions

## References

- Meade, A. W. (2010). A taxonomy of effect size measures for the
  differential functioning of items and scales. *Journal of Applied
  Psychology, 95*(4), 728–743.
- Woods, C. M. (2009). Empirical selection of anchors for tests of
  differential item functioning. *Applied Psychological Measurement,
  33*(1), 42–57. <https://doi.org/10.1177/0146621607314044>
