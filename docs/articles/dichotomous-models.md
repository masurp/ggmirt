# Dichotomous models

Dichotomous items have two outcomes, typically correct and incorrect.
The three standard models for such items differ in how many parameters
they estimate per item:

- **Rasch (1PL)**: only a difficulty (`b`). All items are assumed to
  discriminate equally well.
- **2PL**: a difficulty and a discrimination (`a`).
- **3PL**: additionally a guessing parameter (`g`), the probability that
  a person with very low ability still answers correctly.

This tutorial fits all three to the same data, chooses one of them,
checks its fit and then visualizes it. All plots in `ggmirt` work for
these models.

## Data

`LSAT7` contains the responses of 1000 people to 5 items of the Law
School Admission Test (Bock & Lieberman, 1970). It ships with `mirt` as
a table of response patterns and their frequencies, so we first expand
it to one row per person:

``` r

library(mirt)
library(ggmirt)

data <- expand.table(LSAT7)
head(data)
#>   Item.1 Item.2 Item.3 Item.4 Item.5
#> 1      0      0      0      0      0
#> 2      0      0      0      0      0
#> 3      0      0      0      0      0
#> 4      0      0      0      0      0
#> 5      0      0      0      0      0
#> 6      0      0      0      0      0
```

## Fitting the models

``` r

fit_rasch <- mirt(data, 1, itemtype = "Rasch", verbose = FALSE)
fit_2pl   <- mirt(data, 1, itemtype = "2PL", verbose = FALSE)
fit_3pl   <- mirt(data, 1, itemtype = "3PL", verbose = FALSE)
```

## What the models assume

All three models describe the probability that person j answers item i
correctly as a function of the person’s ability \theta_j. They differ in
the item parameters that shape this function. Plotting the fitted curves
of each model makes the differences visible.

### Rasch model

P(X\_{ij} = 1 \mid \theta_j) = \frac{\exp(\theta_j - b_i)}{1 +
\exp(\theta_j - b_i)}

The probability depends only on the distance between the person’s
ability and the item’s difficulty b_i. If both are equal, the
probability is .5. As this is the only item parameter, all curves have
the same shape and are merely shifted along the theta axis:

``` r

tracePlot(fit_rasch, facet = FALSE, title = "Rasch model")
```

![](dichotomous-models_files/figure-html/unnamed-chunk-4-1.png)

### 2PL model

P(X\_{ij} = 1 \mid \theta_j) = \frac{\exp(a_i(\theta_j - b_i))}{1 +
\exp(a_i(\theta_j - b_i))}

The discrimination a_i multiplies the distance between ability and
difficulty. The larger it is, the steeper the curve. As the slopes now
differ between items, the curves can cross:

``` r

tracePlot(fit_2pl, facet = FALSE, title = "2PL model")
```

![](dichotomous-models_files/figure-html/unnamed-chunk-5-1.png)

### 3PL model

P(X\_{ij} = 1 \mid \theta_j) = g_i + (1 -
g_i)\\\frac{\exp(a_i(\theta_j - b_i))}{1 + \exp(a_i(\theta_j - b_i))}

The guessing parameter g_i is a lower asymptote: even people with very
low ability solve the item with a probability of g_i. The curve of such
an item does not approach 0 on the left:

``` r

tracePlot(fit_3pl, facet = FALSE, title = "3PL model")
```

![](dichotomous-models_files/figure-html/unnamed-chunk-6-1.png)

Here, only the curve of the second item levels off above 0. The
estimated parameters confirm this:

``` r

coef(fit_3pl, IRTpars = TRUE, simplify = TRUE)$items
#>                a           b            g u
#> Item.1 1.0068549 -1.85291883 7.034153e-05 1
#> Item.2 1.9282424 -0.04877006 2.950546e-01 1
#> Item.3 1.6665269 -1.06840018 2.577204e-04 1
#> Item.4 0.7361309 -0.65462573 5.063395e-05 1
#> Item.5 0.7671688 -2.43551717 1.552195e-04 1
```

The guessing parameter is estimated at zero for four of the five items.
Only the second item has a sizeable lower asymptote. Guessing parameters
are difficult to estimate with few items, so this single value should
not be over-interpreted.

## Choosing a model

The three models are nested: the Rasch model is a 2PL model with equal
discriminations, and the 2PL model is a 3PL model without guessing.
Nested models can be compared with a likelihood-ratio test via
[`anova()`](https://rdrr.io/r/stats/anova.html):

``` r

anova(fit_2pl, fit_3pl)
#>             AIC    SABIC       HQ      BIC    logLik  X2 df     p
#> fit_2pl 5337.61 5354.927 5356.263 5386.688 -2658.805             
#> fit_3pl 5346.11 5372.085 5374.089 5419.726 -2658.055 1.5  5 0.913
```

The 3PL model does not fit better than the 2PL model, and both AIC and
BIC prefer the simpler model. The guessing parameters are therefore not
needed.

``` r

anova(fit_rasch, fit_2pl)
#>                AIC    SABIC       HQ      BIC    logLik     X2 df     p
#> fit_rasch 5341.802 5352.192 5352.994 5371.248 -2664.901                
#> fit_2pl   5337.610 5354.927 5356.263 5386.688 -2658.805 12.192  4 0.016
```

The comparison of the Rasch and the 2PL model is less clear-cut. The
likelihood-ratio test and the AIC favor the 2PL model, which suggests
that the items do differ in their discrimination. The BIC, which
penalizes additional parameters more strongly, favors the Rasch model.
We continue with the 2PL model here, but the Rasch model would be a
defensible choice as well, in particular if its measurement properties
are wanted (see the [parallel
tests](https://masurp.github.io/ggmirt/articles/parallel-tests.html)
tutorial).

[`traceCompare()`](https://masurp.github.io/ggmirt/reference/traceCompare.md)
shows what the models disagree about. Each panel contains the curves of
one item under all three models:

``` r

traceCompare(Rasch = fit_rasch, "2PL" = fit_2pl, "3PL" = fit_3pl)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-10-1.png)

For the first item, the three curves coincide. The Rasch model differs
from the other two mainly in the steepness of items 3 and 5, and the 3PL
model differs from the 2PL model only in the second item, whose curve
levels off above 0.

## Assessing fit

[`M2()`](https://philchalmers.github.io/mirt/reference/M2.html) tests
the overall fit of the model and reports the usual approximate fit
indices:

``` r

M2(fit_2pl)
#>           M2 df     p RMSEA RMSEA_5 RMSEA_95 SRMSR   TLI   CFI
#> stats 11.938  5 0.036 0.037   0.009    0.065 0.032 0.937 0.968
```

The M2 statistic is significant, which indicates that the model does not
fit exactly. With 1000 respondents, however, the test also detects small
deviations. RMSEA and SRMSR are both low and the CFI is high, so the
approximate fit can be regarded as good.

Item fit is shown by
[`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md).
Infit and outfit values around 1 are expected under the model, and
values between 0.5 and 1.5 (the dashed lines) are commonly regarded as
productive for measurement (Linacre, 2002):

``` r

itemfitPlot(fit_2pl)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-12-1.png)

The infit values of all items are within these bounds. The outfit of the
third item is just below 0.5. Values below 1 mean that the responses are
more predictable than the model expects (overfit), which makes an item
somewhat redundant but does not distort the measurement.

Infit and outfit stem from the Rasch tradition. For the 2PL model, the
S-X2 statistic is the more common choice. The plot shows the size of the
misfit and highlights items with a significant deviation:

``` r

itemfitPlot(fit_2pl, fit_stats = "S_X2", p.adjust = "fdr")
```

![](dichotomous-models_files/figure-html/unnamed-chunk-13-1.png)

The second item deviates significantly from the 2PL model. This is in
line with the 3PL model above, which suggested a lower asymptote for
this item only. `tracePlot(fit_2pl, empirical = TRUE)` can be used to
look at the deviation in detail.

[`localDepPlot()`](https://masurp.github.io/ggmirt/reference/localDepPlot.md)
checks whether pairs of items have more in common than the latent trait
explains. No pair is outlined, so there is no sign of local dependence.
Note that with only five items, such residuals carry little information:

``` r

localDepPlot(fit_2pl)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-14-1.png)

[`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md)
shows infit and outfit for persons, in standardized form, and highlights
those whose response patterns the model does not describe well:

``` r

personfitPlot(fit_2pl)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-15-1.png)

Fewer than 1% of the respondents lie outside the cut-offs, which is less
than the 5% we would expect by chance alone.

## Visualizing the model

The item-person map shows a typical problem of short and easy tests. All
five items are located below the average person, so that the test
contains no item that is difficult for respondents with above-average
ability:

``` r

itempersonMap(fit_2pl)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-16-1.png)

The item characteristic curves were already shown above in one panel. By
default,
[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
draws each item in its own panel, which is easier to read for tests with
many items:

``` r

tracePlot(fit_2pl)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-17-1.png)

The item information curves follow from these parameters. An item is
most informative around its difficulty, and the more it discriminates,
the higher the peak:

``` r

itemInfoPlot(fit_2pl, facet = FALSE)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-18-1.png)

The test information curve adds the items up. In line with the
item-person map, the test measures most precisely below the average, and
the standard error rises quickly for higher values of theta:

``` r

testInfoPlot(fit_2pl)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-19-1.png)

The conditional reliability curve shows the same pattern on a metric
from 0 to 1. With only five items, reliability remains modest across the
whole scale:

``` r

conRelPlot(fit_2pl)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-20-1.png)

Finally, the scale characteristic curve relates theta to the expected
number of correct responses. An average person (theta = 0) is expected
to solve almost four of the five items, again showing that the test is
easy:

``` r

scaleCharPlot(fit_2pl)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-21-1.png)

[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
collects the most important of these plots in one figure:

``` r

summaryPlot(fit_2pl)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-22-1.png)

## Where to go next

- [Polytomous
  models](https://masurp.github.io/ggmirt/articles/polytomous-models.md)
  covers items with more than two response categories.
- [Parallel
  tests](https://masurp.github.io/ggmirt/articles/parallel-tests.html)
  uses a Rasch model to build two comparable test forms.

## References

- Bock, R. D., & Lieberman, M. (1970). Fitting a response model for *n*
  dichotomously scored items. *Psychometrika, 35*(2), 179–197.
- Linacre, J. M. (2002). What do infit and outfit, mean-square and
  standardized mean? *Rasch Measurement Transactions, 16*(2), 878.
