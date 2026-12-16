# Understanding the uncertainty

The parameters of an IRT model are estimates, and so is everything that
is computed from them: a difficulty, an item curve, the reliability of a
test. This guide explains how to show this uncertainty with `ggmirt`,
what the intervals mean and what they leave out.

## Drawing confidence intervals

Two things are needed: a model that was fitted with `SE = TRUE`, and
`ci = TRUE` in the plot function.

``` r

library(mirt)
library(ggmirt)

set.seed(7)
a <- rep(c(1.2, 1.6), 5)
b <- seq(-2, 2, length.out = 10)
data <- simdata(matrix(a), matrix(-a * b), 2000, itemtype = "2PL")

fit <- mirt(data, 1, SE = TRUE, verbose = FALSE)
itemDist(fit, ci = TRUE)
```

![](uncertainty_files/figure-html/unnamed-chunk-2-1.png)

The argument works in
[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md),
[`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md),
[`itemScorePlot()`](https://masurp.github.io/ggmirt/reference/itemScorePlot.md),
[`testInfoPlot()`](https://masurp.github.io/ggmirt/reference/testInfoPlot.md),
[`scaleCharPlot()`](https://masurp.github.io/ggmirt/reference/scaleCharPlot.md),
[`conRelPlot()`](https://masurp.github.io/ggmirt/reference/conRelPlot.md),
[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md),
[`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
and
[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md).
`ci_level` changes the confidence level from .95 to another value.

## What the sample size does

We fit the same model to the first 200 respondents only:

``` r

fit_small <- mirt(data[1:200, ], 1, SE = TRUE, verbose = FALSE)
itemDist(fit_small, ci = TRUE)
```

![](uncertainty_files/figure-html/unnamed-chunk-3-1.png)

With a tenth of the sample, the intervals are about three times as wide
(the square root of 10), and the order of neighboring items is largely a
matter of chance. Easy and difficult items have the widest intervals, as
few people are located where these items are informative.

The curves show the same:

``` r

tracePlot(fit, items = c(1, 5, 10), ci = TRUE, title = "2000 respondents")
```

![](uncertainty_files/figure-html/unnamed-chunk-4-1.png)

``` r

tracePlot(fit_small, items = c(1, 5, 10), ci = TRUE, title = "200 respondents")
```

![](uncertainty_files/figure-html/unnamed-chunk-4-2.png)

The bands are narrow where many people are located and become wider
toward regions with few observations. A curve that looks precise in the
middle of the scale may be little more than an extrapolation at its
ends.

## Two kinds of uncertainty

The plot of the test information shows two kinds of uncertainty at once,
which are easily confused:

``` r

testInfoPlot(fit_small, ci = TRUE)
```

![](uncertainty_files/figure-html/unnamed-chunk-5-1.png)

- The **curve** in the lower panel is the *standard error of
  measurement*. It says how precisely the test locates a *person* with a
  given theta. It depends on the items and gets smaller with more or
  better items, but not with more respondents.
- The **band** says how precisely this *curve* is known. It depends on
  the number of respondents and gets smaller with more of them.

A large sample thus does not make a test more reliable. It only tells us
more exactly how reliable it is.

## Overlapping intervals are not a test

It is tempting to conclude that two items do not differ because their
intervals overlap. This is too strict. If two estimates are independent
and equally precise, their 95% intervals stop overlapping only at a
difference of 3.9 standard errors, whereas a difference of 2.8 standard
errors is already significant at the 5% level (Schenker & Gentleman,
2001). Intervals that do *not* overlap do indicate a difference.
Overlapping intervals leave the question open.

The small sample provides an example. The intervals of items 3 and 5
overlap:

``` r

coef(fit_small, IRTpars = TRUE)[c("Item_3", "Item_5")] |>
  lapply(function(x) round(x[, "b"], 2))
#> $Item_3
#>     par  CI_2.5 CI_97.5 
#>   -1.23   -1.78   -0.68 
#> 
#> $Item_5
#>     par  CI_2.5 CI_97.5 
#>    -0.5    -0.8    -0.2
```

To test the difference, we compare two models. In both, the two items
have the same slope, as they do in the simulation. In the second, they
also have the same intercept and thus the same difficulty:

``` r

different <- mirt(data[1:200, ], mirt.model("F = 1-10
                                             CONSTRAIN = (3, 5, a1)"),
                  verbose = FALSE)
equal <- mirt(data[1:200, ], mirt.model("F = 1-10
                                         CONSTRAIN = (3, 5, a1), (3, 5, d)"),
              verbose = FALSE)
anova(equal, different)
#>                AIC    SABIC       HQ      BIC   logLik    X2 df     p
#> equal     1941.652 1943.996 1965.678 2001.022 -952.826               
#> different 1934.958 1937.432 1960.318 1997.626 -948.479 8.695  1 0.003
```

The difference is significant despite the overlap. For differences
between *groups*, use
[`mirt::DIF()`](https://philchalmers.github.io/mirt/reference/DIF.html),
as described in [Multiple groups and
DIF](https://masurp.github.io/ggmirt/articles/multiple-groups.md).

## What the intervals leave out

The intervals answer one question: how much would the curve vary if we
drew another sample of the same size from the same population *and the
model was correct*? They do not cover:

- **Misfit.** A 2PL curve for an item with guessing can have a narrow
  band and still be wrong. [Check the
  model](https://masurp.github.io/ggmirt/articles/checking-models.md)
  first.
- **All values of theta at once.** The bands are *pointwise*: 95% refers
  to each single value of theta. The probability that the whole curve
  lies within the band is lower.
- **Several items at once.** Among 20 items, about one interval is
  expected to miss the true value.
- **Choices made along the way.** Dropping items or changing the model
  after looking at the data adds uncertainty that no interval shows.
- **Very small samples.** The intervals are approximations for large
  samples. With fewer than a few hundred respondents, or with parameters
  that are hard to estimate (such as guessing), take them as a rough
  guide.

## If no intervals can be drawn

| Message | Reason and remedy |
|:---|:---|
| *Confidence intervals need standard errors* | Refit the model with `SE = TRUE`. For a group from [`extract.group()`](https://philchalmers.github.io/mirt/reference/extract.group.html), use the full multiple-group model |
| *could not compute valid standard errors* | The model did not converge or is too complex for the data. Check `extract.mirt(fit, "converged")`, increase `NCYCLES`, or simplify the model |

If the data may violate the assumptions of the model to some degree,
`mirt(..., SE = TRUE, SE.type = "sandwich")` provides standard errors
that are more robust. `ggmirt` uses whichever standard errors the model
contains.

## Where to go next

- [Checking a
  model](https://masurp.github.io/ggmirt/articles/checking-models.md):
  does the model describe the data at all?
- [Methods and
  formulas](https://masurp.github.io/ggmirt/articles/methods.html#confidence-intervals):
  how the intervals are computed

## References

- Schenker, N., & Gentleman, J. F. (2001). On judging the significance
  of differences by examining the overlap between confidence intervals.
  *The American Statistician, 55*(3), 182–186.
  <https://doi.org/10.1198/000313001317097960>
