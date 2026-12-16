# Polytomous models

Polytomous items have more than two response categories. The most common
case are rating scales such as Likert-type items, where the categories
are ordered (e.g., from “strongly disagree” to “strongly agree”). `mirt`
offers several models for such items:

- the **graded response model** (`"graded"`), the most widely used model
  for rating scales,
- the **partial credit models** (`"Rasch"` for the partial credit model,
  `"gpcm"` for its generalized version),
- the **nominal response model** (`"nominal"`), which does not assume
  that the categories are ordered.

This tutorial fits a graded response model, shows how the plots differ
from the dichotomous case, and then briefly covers the other models as
well as tests that mix item types.

## Data

`Science` contains the responses of 392 people to four items about their
attitudes toward science and technology, taken from the Eurobarometer
survey (Reif & Melich, 1992). Each item has four ordered response
categories, coded 1 to 4:

``` r

library(mirt)
library(ggmirt)

head(Science)
#>   Comfort Work Future Benefit
#> 1       4    4      3       2
#> 2       3    3      3       3
#> 3       3    2      2       3
#> 4       3    2      2       3
#> 5       3    4      4       1
#> 6       4    4      3       3
```

## Fitting a graded response model

``` r

fit <- mirt(Science, 1, itemtype = "graded", SE = TRUE, verbose = FALSE)
coef(fit, IRTpars = TRUE, simplify = TRUE)$items
#>                a        b1         b2        b3
#> Comfort 1.041755 -4.669193 -2.5341299 1.4072541
#> Work    1.225962 -2.385068 -0.7350678 1.8488053
#> Future  2.293372 -2.282226 -0.9652918 0.8562529
#> Benefit 1.094915 -3.057698 -0.9056673 1.5419094
```

The graded response model (Samejima, 1969) describes the probability of
responding in category k *or higher*, which has the same form as a 2PL
model:

P(X\_{ij} \geq k \mid \theta_j) = \frac{\exp(a_i(\theta_j -
b\_{ik}))}{1 + \exp(a_i(\theta_j - b\_{ik}))}

The probability of responding exactly in category k is the difference
between two adjacent cumulative probabilities, P(X\_{ij} = k) =
P(X\_{ij} \geq k) - P(X\_{ij} \geq k + 1). These category probabilities
are what
[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
shows, here for one item:

``` r

tracePlot(fit, items = "Work")
```

![](polytomous-models_files/figure-html/unnamed-chunk-4-1.png)

Each item has one discrimination (`a`), as in the 2PL model. In place of
a single difficulty, there is one **threshold** for each step between
two adjacent categories, hence three thresholds (`b1` to `b3`) for four
categories. In the graded response model, a threshold is the value of
theta at which a person has a probability of .5 to respond in the higher
categories. For example, a person whose theta equals `b2` of an item
chooses category 3 or 4 with a probability of .5. Thresholds are thus
read like difficulties: the further to the right, the more of the trait
is needed to choose the higher categories.

## Assessing fit

For polytomous items, the C2 variant of the M2 statistic is recommended,
because the standard version often does not have enough degrees of
freedom:

``` r

M2(fit, type = "C2")
#>             M2 df           p     RMSEA    RMSEA_5  RMSEA_95      SRMSR
#> stats 19.17929  2 6.84337e-05 0.1482174 0.09234204 0.2116368 0.07257313
#>             TLI       CFI
#> stats 0.7300952 0.9100317
```

The fit of this model is not convincing: the C2 statistic is significant
and the RMSEA is far above the common cut-off of .08, although CFI and
SRMSR look more favorable. With only four items, such indices rest on
little information. In a substantive analysis, this result would
nevertheless be a reason to inspect the items more closely. For the
purpose of this tutorial, we continue with the model.

Item and person fit work as for dichotomous models:

``` r

itemfitPlot(fit)
```

![](polytomous-models_files/figure-html/unnamed-chunk-6-1.png)

``` r

personfitPlot(fit)
```

![](polytomous-models_files/figure-html/unnamed-chunk-7-1.png)

All items lie within the range of 0.5 to 1.5. The item `Future` has the
lowest values, which means that its responses are more predictable than
the model expects. This goes along with its high discrimination.

Infit and outfit say little about models that estimate a discrimination
for each item. S-X2 is the more common choice (see [Which item fit
statistic?](https://masurp.github.io/ggmirt/articles/checking-models.html#which-item-fit-statistic)):

``` r

itemfitPlot(fit, fit_stats = "S_X2", p.adjust = "fdr")
```

![](polytomous-models_files/figure-html/unnamed-chunk-8-1.png)

No item deviates significantly, so the single items do not explain the
poor overall fit.
[`localDepPlot()`](https://masurp.github.io/ggmirt/reference/localDepPlot.md)
looks at pairs of items instead:

``` r

localDepPlot(fit)
```

![](polytomous-models_files/figure-html/unnamed-chunk-9-1.png)

`Comfort` and `Benefit` are more strongly related than the other pairs.
They may share more than the general attitude, and the next step would
be to compare their wording. With four items, the residual correlations
are strongly negative on average, and the comparison with the mean is
only a rough guide. It nevertheless shows where to look first.

## Visualizing the model

For polytomous items,
[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
draws one curve per response category. The lowest category is most
likely for low values of theta and the highest category for high values.
The categories in between each have a region in which they are the most
likely response, if the item works well:

``` r

tracePlot(fit)
```

![](polytomous-models_files/figure-html/unnamed-chunk-10-1.png)

Two things can be read from this plot. First, the item `Future`
separates its categories most sharply, in line with its high
discrimination. Second, the first category of `Comfort` is hardly ever
the most likely response within the plotted range, as very few people
chose it.

With `empirical = TRUE`, the plot adds the observed proportions of each
category. Points that depart from their curve show which category does
not behave as the model expects:

``` r

tracePlot(fit, empirical = TRUE)
```

![](polytomous-models_files/figure-html/unnamed-chunk-11-1.png)

The points mostly follow the curves, in line with the S-X2 statistics.

Category curves become hard to read when there are many categories or
items.
[`itemScorePlot()`](https://masurp.github.io/ggmirt/reference/itemScorePlot.md)
reduces each item to one curve, the expected score. With `ci = TRUE`,
which needs a model fitted with `SE = TRUE`, it also shows how uncertain
the curve is:

``` r

itemScorePlot(fit, ci = TRUE)
```

![](polytomous-models_files/figure-html/unnamed-chunk-12-1.png)

The steeper the curve, the better the item distinguishes between people
in this region. `Future` is the steepest, and `Comfort` the flattest:
even people with very low values are expected to score close to 2 on it.
The wide band on the left shows that there are few observations in this
range.

[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md)
shows all thresholds of an item, from light (lowest) to dark (highest):

``` r

itemDist(fit)
```

![](polytomous-models_files/figure-html/unnamed-chunk-13-1.png)

If a threshold lies outside the default range of -4 to 4, as the first
threshold of `Comfort` does, the axis is widened automatically (up to -6
and 6). Thresholds even further out are drawn at the edge of the plot
and labelled with their value.

The item-person map combines the thresholds with the distribution of the
person estimates:

``` r

itempersonMap(fit)
```

![](polytomous-models_files/figure-html/unnamed-chunk-14-1.png)

The thresholds cover the lower and middle part of the scale, and the
highest thresholds lie between 1 and 2. The items thus differentiate
best among people with below-average to average values. This is also
visible in the test information curve, which peaks below the average:

``` r

testInfoPlot(fit)
```

![](polytomous-models_files/figure-html/unnamed-chunk-15-1.png)

[`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md),
[`conRelPlot()`](https://masurp.github.io/ggmirt/reference/conRelPlot.md),
[`scaleCharPlot()`](https://masurp.github.io/ggmirt/reference/scaleCharPlot.md)
and
[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
work in the same way as for dichotomous models. Note that the scale
characteristic curve shows the expected sum score, which here ranges
from 4 to 16:

``` r

scaleCharPlot(fit)
```

![](polytomous-models_files/figure-html/unnamed-chunk-16-1.png)

## Partial credit models

The generalized partial credit model (Muraki, 1992) does not model
cumulative probabilities, but the probability of each category directly.
For an item with the categories 0, \dots, m_i:

P(X\_{ij} = k \mid \theta_j) = \frac{\exp\left(\sum\_{v=1}^{k}
a_i(\theta_j - b\_{iv})\right)}{\sum\_{c=0}^{m_i}
\exp\left(\sum\_{v=1}^{c} a_i(\theta_j - b\_{iv})\right)}

(The sum in the exponent is defined as 0 for the lowest category.) The
partial credit model is the special case in which all items have the
same discrimination. Both are fitted and plotted in the same way as the
graded response model:

``` r

fit_gpcm <- mirt(Science, 1, itemtype = "gpcm", verbose = FALSE)
tracePlot(fit_gpcm, items = "Work")
```

![](polytomous-models_files/figure-html/unnamed-chunk-17-1.png)

The curves look similar to those of the graded response model, but the
thresholds have a different meaning. In partial credit models, a
threshold b\_{iv} is the point at which two *adjacent* categories are
equally likely, that is, where their curves intersect. Unlike in the
graded response model, these thresholds are not necessarily ordered.
Disordered thresholds indicate a category that is never the most likely
response.

``` r

itemDist(fit_gpcm)
```

![](polytomous-models_files/figure-html/unnamed-chunk-18-1.png)

## Nominal models

The nominal response model (Bock, 1972) does not assume that the
categories are ordered. Each category k has its own slope a\_{ik} and
intercept d\_{ik}:

P(X\_{ij} = k \mid \theta_j) = \frac{\exp(a\_{ik}\theta_j +
d\_{ik})}{\sum\_{c} \exp(a\_{ic}\theta_j + d\_{ic})}

The order of the categories is thus estimated, not assumed: the category
with the largest slope is the one that people with high values of theta
choose most often. All curve-based plots work as usual:

``` r

fit_nom <- mirt(Science, 1, itemtype = "nominal", verbose = FALSE)
tracePlot(fit_nom, items = "Work")
```

![](polytomous-models_files/figure-html/unnamed-chunk-19-1.png)

For these data, the curves resemble those of the ordered models, which
supports treating the categories as ordered.

As there are no thresholds, the location-based plots
([`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md),
[`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
and
[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md))
cannot be drawn and stop with an error that says so:

``` r

itemDist(fit_nom)
#> Error:
#> ! This model has no item location (difficulty or threshold) parameters (item types: nominal). Nominal-response items, for example, have unordered categories and therefore no difficulties.
```

## Mixed item types

A test can combine dichotomous and polytomous items. To illustrate this,
we dichotomize two of the four items (disagree vs. agree). If no
`itemtype` is given,
[`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html)
chooses a 2PL model for dichotomous and a graded response model for
polytomous items:

``` r

science_mixed <- Science
science_mixed$Work    <- as.integer(Science$Work >= 3)
science_mixed$Benefit <- as.integer(Science$Benefit >= 3)

fit_mixed <- mirt(science_mixed, 1, verbose = FALSE)
```

[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
then shows all category curves for the polytomous items and both
categories (0 and 1) for the dichotomous ones:

``` r

tracePlot(fit_mixed)
```

![](polytomous-models_files/figure-html/unnamed-chunk-22-1.png)

[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md)
shows difficulties and thresholds on the same axis:

``` r

itemDist(fit_mixed)
```

![](polytomous-models_files/figure-html/unnamed-chunk-23-1.png)

## A note on category labels

`mirt` recodes the response categories of each item to consecutive
numbers. If a category was never chosen (e.g., an item has the observed
values 1, 2 and 4), the original values are lost and the categories in
the plots are numbered consecutively. It is therefore worth checking
with [`table()`](https://rdrr.io/r/base/table.html) whether all
categories of an item were used.

## Where to go next

- [Dichotomous
  models](https://masurp.github.io/ggmirt/articles/dichotomous-models.md)
  explains model comparison and the individual plots in more detail.
- [Multidimensional
  models](https://masurp.github.io/ggmirt/articles/multidimensional-models.md)
  covers models with several factors.
- [Checking a
  model](https://masurp.github.io/ggmirt/articles/checking-models.html)
  goes through all checks of model fit in order.

## References

- Reif, K., & Melich, A. (1992). *Euro-Barometer 38.1: Consumer
  protection and perceptions of science and technology*. INRA (Europe).
- Samejima, F. (1969). Estimation of latent ability using a response
  pattern of graded scores. *Psychometrika Monograph Supplement, 34*(4,
  Pt. 2).
- Muraki, E. (1992). A generalized partial credit model: Application of
  an EM algorithm. *Applied Psychological Measurement, 16*(2), 159–176.
- Bock, R. D. (1972). Estimating item parameters and latent ability when
  responses are scored in two or more nominal categories.
  *Psychometrika, 37*(1), 29–51.
