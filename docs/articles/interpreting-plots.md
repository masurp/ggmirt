# Reading the plots

The tutorials show how to produce the plots. This guide is about what to
look for in them. For each plot, it contrasts a pattern that is
unproblematic with one that points to a problem. To this end, we
simulate data in which the problem is known, so that we can see how it
shows up.

## Simulated tests

We simulate the responses of 1000 people to two tests of 12 dichotomous
items each. The items of both tests discriminate equally well. In the
*well-targeted* test, the difficulties are spread around the average
person (from -2 to 2). In the *easy* test, all items are far below the
average person (from -3.5 to -1).

``` r

library(mirt)
library(ggmirt)
library(ggplot2)

set.seed(42)
theta <- matrix(rnorm(1000))
a <- rep(c(1.2, 1.5, 1.8), 4)

simulate_test <- function(a, b) {
  data <- simdata(a = a, d = -a * b, itemtype = "2PL", Theta = theta)
  colnames(data) <- paste0("Item", seq_along(a))
  data
}

data_good <- simulate_test(a, b = seq(-2, 2, length.out = 12))
data_easy <- simulate_test(a, b = seq(-3.5, -1, length.out = 12))

good <- mirt(data_good, 1, itemtype = "2PL", verbose = FALSE)
easy <- mirt(data_easy, 1, itemtype = "2PL", verbose = FALSE)
```

## Item-person map

**Question:** Are the items located where the people are?

In the well-targeted test, the item difficulties in the lower panel
cover the range in which the persons in the upper panel fall:

``` r

itempersonMap(good, title = "Well-targeted test")
```

![](interpreting-plots_files/figure-html/unnamed-chunk-3-1.png)

In the easy test, almost all items lie to the left of the bulk of the
persons. The person distribution also shows the consequence: many people
solved all items and therefore pile up at the upper end, as the test
cannot distinguish between them (a *ceiling effect*).

``` r

itempersonMap(easy, title = "Easy test")
```

![](interpreting-plots_files/figure-html/unnamed-chunk-4-1.png)

**What to look for:** gaps between the items in regions with many
persons, items that cluster at one location, and person distributions
that pile up at one end.

## Test information and standard error

**Question:** For which values of theta does the test measure precisely?

Drawing both tests in one plot shows that they are informative in
different regions. The well-targeted test peaks around the average
person. The easy test peaks at about -2, where there are hardly any
people in this sample, and provides little information above 0:

``` r

testInfoCompare(good, easy, labels = c("Well-targeted", "Easy"),
                title = "Test information")
```

![](interpreting-plots_files/figure-html/unnamed-chunk-5-1.png)

[`testInfoPlot()`](https://masurp.github.io/ggmirt/reference/testInfoPlot.md)
shows the same curve for one test together with its standard error. The
standard error is the mirror image of the information: it is lowest
where the test is most informative.

``` r

testInfoPlot(easy, title = "Easy test")
```

![](interpreting-plots_files/figure-html/unnamed-chunk-6-1.png)

**What to look for:** whether the peak of the information curve
coincides with the bulk of the person distribution, and how quickly the
standard error rises outside this region. Note that a higher peak is not
better if it is in the wrong place.

## Conditional reliability

**Question:** For whom is the test reliable?

``` r

conRelPlot(good, title = "Well-targeted test") +
  geom_hline(yintercept = .70, linetype = "dashed", color = "grey50")
```

![](interpreting-plots_files/figure-html/unnamed-chunk-7-1.png)

``` r

conRelPlot(easy, title = "Easy test") +
  geom_hline(yintercept = .70, linetype = "dashed", color = "grey50")
```

![](interpreting-plots_files/figure-html/unnamed-chunk-8-1.png)

With the common benchmark of .70 (dashed line), the well-targeted test
is sufficiently reliable for values of theta between about -2 and 2,
hence for nearly everyone in the sample. The easy test reaches this
level only below about -0.5, which excludes most of the sample.

**What to look for:** the range of theta in which the curve exceeds the
level of reliability that you need, compared with the range in which
your persons are. A single reliability coefficient would hide this
difference.

## Scale characteristic curve

**Question:** How does theta translate into the sum score?

``` r

scaleCharPlot(good, title = "Well-targeted test")
```

![](interpreting-plots_files/figure-html/unnamed-chunk-9-1.png)

``` r

scaleCharPlot(easy, title = "Easy test")
```

![](interpreting-plots_files/figure-html/unnamed-chunk-10-1.png)

In the well-targeted test, the curve is steep around the average:
differences in theta translate into clear differences in the expected
sum score. In the easy test, an average person is already expected to
solve more than 11 of the 12 items, and the curve is flat from there on.
People with average and with high values of theta thus obtain nearly the
same sum score.

**What to look for:** flat sections of the curve within the range in
which your persons are. In such sections, the sum score does not
distinguish between people.

## Item characteristic curves

**Question:** Do the items distinguish between people with low and high
values of theta?

To illustrate this, we simulate a test in which three items have the
same difficulty but differ in their discrimination (0.3, 1 and 2.5):

``` r

data_mixed <- simulate_test(a = c(0.3, 1, 2.5, a[4:12]),
                            b = c(0, 0, 0, seq(-2, 2, length.out = 9)))
colnames(data_mixed)[1:3] <- c("Weak", "Medium", "Strong")

mixed <- mirt(data_mixed, 1, itemtype = "2PL", verbose = FALSE)
tracePlot(mixed, items = c("Weak", "Medium", "Strong"), facet = FALSE)
```

![](interpreting-plots_files/figure-html/unnamed-chunk-11-1.png)

The curve of the strong item rises sharply around its difficulty: people
slightly below it mostly fail, people slightly above it mostly succeed.
The curve of the weak item is almost flat. People with very low and very
high values of theta have nearly the same probability of solving it,
which means that the item tells us little about the trait.

The item information curves express the same finding in terms of
precision. The weak item contributes next to nothing:

``` r

itemInfoPlot(mixed, items = c("Weak", "Medium", "Strong"))
```

![](interpreting-plots_files/figure-html/unnamed-chunk-12-1.png)

**What to look for:** flat curves (low discrimination), and curves that
are located far outside the range of the persons. Such items are
candidates for revision or removal.

### Polytomous items

For polytomous items, the question is additionally whether all response
categories are used as intended. We simulate two items with four
categories. In the first, the thresholds are evenly spaced. In the
second, the upper two thresholds are close together, so that the third
category covers only a narrow range:

``` r

a_poly <- c(1.8, 1.8, 1.5, 1.5)
b_poly <- rbind(c(-1.5, 0.0, 1.5),
                c(-1.5, 0.9, 1.1),
                c(-1.0, 0.0, 1.0),
                c(-2.0, -0.5, 1.0))
data_poly <- simdata(a = a_poly, d = -a_poly * b_poly,
                     itemtype = "graded", Theta = theta)
colnames(data_poly) <- c("Even", "Narrow", "Item3", "Item4")

poly <- mirt(data_poly, 1, itemtype = "graded", verbose = FALSE)
tracePlot(poly, items = c("Even", "Narrow"))
```

![](interpreting-plots_files/figure-html/unnamed-chunk-13-1.png)

In the item with evenly spaced thresholds, each category is the most
likely response in some range of theta. In the other item, the curve of
the third category (coded 2) stays low and is never the highest. This
category is hardly ever chosen and does not add information.

**What to look for:** categories whose curve never rises above the
others. This often indicates that respondents do not distinguish between
two adjacent response options, which may then be merged.

## Item fit

**Question:** Do the responses to each item behave as the model expects?

Item fit depends on the model. A 2PL model accounts for the different
discriminations in the test simulated above, and all items fit. A Rasch
model assumes equal discriminations, and the items that deviate from
this assumption show up as misfitting:

``` r

rasch <- mirt(data_mixed, 1, itemtype = "Rasch", verbose = FALSE)
itemfitPlot(rasch, title = "Rasch model fitted to items that differ in discrimination")
```

![](interpreting-plots_files/figure-html/unnamed-chunk-14-1.png)

The weak item has the highest values, above 1: its responses are more
erratic than the Rasch model expects (*underfit*). The strong item has
the lowest values, clearly below 1: its responses are more predictable
than expected (*overfit*). Note that both items remain within the bounds
of 0.5 and 1.5. These bounds are conventions for whether an item is
still useful, not a test of whether the model holds.

**What to look for:** items above 1.5 in particular, as underfit
degrades the measurement. Items below 0.5 are redundant but not harmful.
If many items deviate in a Rasch model, a 2PL model may be more
appropriate.

Infit and outfit suit Rasch models. For 2PL, graded and similar models,
S-X2 is the common choice (`fit_stats = "S_X2"`). See [Which item fit
statistic?](https://masurp.github.io/ggmirt/articles/checking-models.html#which-item-fit-statistic)
for an overview of the statistics and the models they are used for.

To see *how* an item deviates, add the observed proportions to the
curves:

``` r

tracePlot(rasch, empirical = TRUE)
```

![](interpreting-plots_files/figure-html/unnamed-chunk-15-1.png)

**What to look for:** several neighboring points that depart from the
curve in the same direction. Points that rise less steeply than the
curve belong to items that discriminate less than the model assumes, and
vice versa. Points that level off above zero indicate guessing.

## Local dependence

**Question:** Do items have something in common beyond the latent trait?

We add an item to the well-targeted test that mostly repeats the answers
to the first one, as two items with almost the same wording would:

``` r

data_dependent <- as.data.frame(data_good[, 1:9])
data_dependent$copy <- ifelse(seq_len(nrow(data_dependent)) %% 4 == 0,
                              data_dependent[[2]], data_dependent[[1]])
dependent <- mirt(data_dependent, 1, itemtype = "Rasch", verbose = FALSE)
localDepPlot(dependent)
```

![](interpreting-plots_files/figure-html/unnamed-chunk-16-1.png)

**What to look for:** outlined cells, and blocks of items with the same
color. Values slightly below zero are normal. Check strongly negative
values, too: in models that estimate discriminations, near-duplicates
can take over the latent trait, which turns their residual correlation
negative. The tutorial [Checking a
model](https://masurp.github.io/ggmirt/articles/checking-models.html)
shows what to do about such pairs.

## Uncertainty

**Question:** How precisely are the curves themselves estimated?

All plots of curves and locations can show confidence intervals,
provided that the model was fitted with `SE = TRUE`. Here, the model is
fitted to 150 persons only:

``` r

small <- mirt(data_good[1:150, ], 1, itemtype = "2PL", SE = TRUE, verbose = FALSE)
itemDist(small, ci = TRUE, title = "150 persons")
```

![](interpreting-plots_files/figure-html/unnamed-chunk-17-1.png)

**What to look for:** wide intervals. They caution against interpreting
the order of the items or the ends of a curve. The guide [Understanding
the
uncertainty](https://masurp.github.io/ggmirt/articles/uncertainty.html)
explains what the intervals include and why overlapping intervals do not
prove that two items are equal.

## Person fit

**Question:** Are there people whose response patterns the model does
not describe?

We replace the responses of 150 of the 1000 people in the well-targeted
test with random responses, as if they had answered carelessly:

``` r

data_careless <- data_good
data_careless[1:150, ] <- rbinom(150 * 12, size = 1, prob = .5)
careless <- mirt(data_careless, 1, itemtype = "2PL", verbose = FALSE)
```

``` r

personfitPlot(good, title = "Original sample")
```

![](interpreting-plots_files/figure-html/unnamed-chunk-19-1.png)

``` r

personfitPlot(careless, title = "Sample with 15% random responders")
```

![](interpreting-plots_files/figure-html/unnamed-chunk-20-1.png)

In the original sample, hardly any person lies outside the cut-offs. In
the sample with random responders, the right tail of both distributions
is clearly heavier, as random patterns contain unexpected successes on
difficult items and unexpected failures on easy ones. The infit panel
also shows persons beyond the lower cut-off. Their responses are more
consistent than the model expects, which is rarely a concern.

**What to look for:** the share of persons beyond the upper cut-off. A
few percent are expected by chance. A considerably larger share suggests
careless responding, guessing, or subgroups for whom the items work
differently.
[`mirt::personfit()`](https://philchalmers.github.io/mirt/reference/personfit.html)
returns the values per person, so that such response patterns can be
inspected.

## Summary

| Plot | Question | Warning sign |
|:---|:---|:---|
| [`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md) | Are the items where the people are? | Items and persons in different regions; persons piling up at one end |
| [`testInfoPlot()`](https://masurp.github.io/ggmirt/reference/testInfoPlot.md) | Where does the test measure precisely? | Peak away from the person distribution |
| [`conRelPlot()`](https://masurp.github.io/ggmirt/reference/conRelPlot.md) | For whom is the test reliable? | Curve below the required level where the persons are |
| [`scaleCharPlot()`](https://masurp.github.io/ggmirt/reference/scaleCharPlot.md) | How does theta relate to the sum score? | Flat sections where the persons are |
| [`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md) | Do the items discriminate? Are all categories used? | Flat curves; categories that are never the most likely |
| [`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md) | Which items contribute to the precision? | Low, flat curves |
| [`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md) | Do the items behave as expected? | Values above 1.5; significant S-X2 with a large RMSEA |
| `tracePlot(empirical = TRUE)` | Where does an item misfit? | Points that depart from the curve systematically |
| [`localDepPlot()`](https://masurp.github.io/ggmirt/reference/localDepPlot.md) | Are items related beyond the trait? | Outlined pairs |
| [`difPlot()`](https://masurp.github.io/ggmirt/reference/difPlot.md), [`itemScorePlot()`](https://masurp.github.io/ggmirt/reference/itemScorePlot.md) | Do the items work the same in all groups? | Values away from 0; diverging curves (see [Multiple groups](https://masurp.github.io/ggmirt/articles/multiple-groups.md)) |
| [`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md) | Do the persons behave as expected? | Many persons beyond the cut-offs |

## References

- Linacre, J. M. (2002). What do infit and outfit, mean-square and
  standardized mean? *Rasch Measurement Transactions, 16*(2), 878.
