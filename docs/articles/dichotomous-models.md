# Dichotomous models

The 3PL, 2PL and 1PL/Rasch models are the workhorses for dichotomous
(correct/incorrect) items. They differ in how many parameters they
estimate per item:

- **3PL**: discrimination (`a`), difficulty (`b`) and guessing
  probability (`g`)
- **2PL**: discrimination and difficulty (guessing fixed to 0)
- **1PL / Rasch**: difficulty only, with discrimination shared across
  all items

All three are unidimensional models, so they are supported by every
function in `ggmirt`. This tutorial fits them to `LSAT7`, a real data
set with 5 binary items from the Law School Admissions Test (Bock &
Lieberman, 1970).

## Data

`LSAT7` is stored as tabulated response patterns with a frequency
column, so it needs to be expanded first:

``` r

library(mirt)
library(ggmirt)

data(LSAT7)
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

The expanded data set contains 1000 respondents with 5 items each.

## Fitting the 3PL model

Specify the model with a string (`"F1 = 1-5"` for one factor over the 5
items) and fit it with
[`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html):

``` r

fit3 <- mirt(data, "F1 = 1-5", itemtype = "3PL", verbose = FALSE)
```

The output shows that the model converged and reports the log-likelihood
and the number of estimated parameters. Extract the IRT parameters with
[`coef()`](https://rdrr.io/r/stats/coef.html):

``` r

coef(fit3, IRTpars = TRUE, simplify = TRUE)$items
#>                a           b            g u
#> Item.1 1.0068549 -1.85291884 7.034151e-05 1
#> Item.2 1.9282417 -0.04877025 2.950546e-01 1
#> Item.3 1.6665269 -1.06840017 2.577204e-04 1
#> Item.4 0.7361309 -0.65462572 5.063395e-05 1
#> Item.5 0.7671688 -2.43551721 1.552195e-04 1
```

- **Discrimination (`a`)**: how strongly an item differentiates between
  respondents with different ability levels. Larger values give steeper
  curves.
- **Difficulty (`b`)**: the ability level at which the item is answered
  correctly with probability .5.
- **Guessing (`g`)**: the probability of a correct response at very low
  ability.

## Comparing models

The 2PL and Rasch models are special cases of the 3PL model, so they can
be compared with [`anova()`](https://rdrr.io/r/stats/anova.html):

``` r

fit2 <- mirt(data, "F1 = 1-5", itemtype = "2PL", verbose = FALSE)
fitR <- mirt(data, "F1 = 1-5", itemtype = "Rasch", verbose = FALSE)

anova(fit2, fit3)
#>          AIC    SABIC       HQ      BIC    logLik  X2 df     p
#> fit2 5337.61 5354.927 5356.263 5386.688 -2658.805             
#> fit3 5346.11 5372.085 5374.089 5419.726 -2658.055 1.5  5 0.913
```

The 2PL fits the data about as well as the 3PL (the likelihood-ratio
test is not significant), so the extra guessing parameter is not
justified — and indeed the 3PL’s guessing parameters are near zero. The
Rasch model (shared discrimination) fits noticeably worse:

``` r

anova(fitR, fit2)
#>           AIC    SABIC       HQ      BIC    logLik     X2 df     p
#> fitR 5341.802 5352.192 5352.994 5371.248 -2664.901                
#> fit2 5337.610 5354.927 5356.263 5386.688 -2658.805 12.192  4 0.016
```

The Rasch parameters show the shared discrimination (`a = 1`) and the
difficulty per item.

## Assessing fit

[`M2()`](https://philchalmers.github.io/mirt/reference/M2.html) is the
standard model-fit statistic for IRT models. A non-significant M2
statistic indicates no concerning differences between the model and the
data. Note that M2 is not calculable for the 3PL model on this small
test (too few degrees of freedom), so it is shown for the 2PL model:

``` r

M2(fit2)
#>             M2 df          p     RMSEA     RMSEA_5   RMSEA_95      SRMSR
#> stats 11.93769  5 0.03565165 0.0372683 0.008950922 0.06496573 0.03195919
#>             TLI       CFI
#> stats 0.9369332 0.9684666
```

Item fit can be inspected with
[`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md)
(infit/outfit statistics; values outside the acceptable range are
highlighted) and person fit with
[`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md):

``` r

itemfitPlot(fit2)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-8-1.png)

``` r

personfitPlot(fit2)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-9-1.png)

## Visualizing

The item-person map shows how well the items cover the ability range in
the sample:

``` r

itempersonMap(fit2)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-10-1.png)

Item characteristic curves show the shape of every item — slope
(discrimination) and location (difficulty):

``` r

tracePlot(fit2)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-11-1.png)

Item information curves show how informative each item is at different
ability levels:

``` r

itemInfoPlot(fit2)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-12-1.png)

The test information curve shows the precision of the whole test, and
the conditional reliability curve shows the reliability at different
ability levels:

``` r

testInfoPlot(fit2)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-13-1.png)

``` r

conRelPlot(fit2)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-14-1.png)

Finally, the scale characteristic curve shows how well the
number-correct score approximates ability:

``` r

scaleCharPlot(fit2)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-15-1.png)

[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
combines the item-person map, scale characteristic curve, test
information curve and conditional reliability curve into a single
figure:

``` r

summaryPlot(fit2)
```

![](dichotomous-models_files/figure-html/unnamed-chunk-16-1.png)

## Where to go next

- The [parallel
  tests](https://masurp.github.io/ggmirt/articles/parallel-tests.md)
  tutorial shows how to build and compare parallel tests from a Rasch
  model.
- The [reference](https://masurp.github.io/ggmirt/reference/index.html)
  lists all functions with their arguments.

## References

- Bock, R. D., & Lieberman, M. (1970). Fitting a response model for *n*
  dichotomously scored items. *Psychometrika, 35*(2), 179–197.
- DeMars, C. (2010). *Item Response Theory*. Oxford University Press.
