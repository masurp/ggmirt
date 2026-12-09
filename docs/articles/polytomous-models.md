# Polytomous models

Tests often use ordered polytomous items — e.g., Likert-type scales —
and such items are modeled with polytomous item types. `mirt` supports
the graded response model (GRM), the (generalized) partial credit models
and the nominal model, and all of them work with `ggmirt`. This tutorial
fits a graded response model to `Science`, a data set of four 4-point
Likert items.

## Data

`Science` contains 392 respondents × 4 items, with response categories
1–4:

``` r

library(mirt)
library(ggmirt)

data(Science)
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

fit <- mirt(Science, "F1 = 1-4", itemtype = "graded", verbose = FALSE)
```

The output is similar to a dichotomous model: convergence,
log-likelihood and the number of estimated parameters. The key
difference is in the parameters. Each item has one discrimination
parameter (`a`) and one threshold (`b`) per category boundary — so 3
thresholds for 4 categories:

``` r

coef(fit, IRTpars = TRUE, simplify = TRUE)$items
#>                a        b1         b2        b3
#> Comfort 1.041755 -4.669193 -2.5341299 1.4072541
#> Work    1.225962 -2.385068 -0.7350678 1.8488053
#> Future  2.293372 -2.282226 -0.9652918 0.8562529
#> Benefit 1.094915 -3.057698 -0.9056673 1.5419094
```

A threshold is the ability level at which the probability of responding
at or above that category reaches .5. Because the categories are
ordered, the thresholds are always increasing within an item — a nice
property to check when interpreting the results.

## Assessing fit

The same fit tools apply:

``` r

M2(fit, type = "C2", calcNULL = FALSE)
#>             M2 df           p     RMSEA    RMSEA_5  RMSEA_95      SRMSR
#> stats 19.17929  2 6.84337e-05 0.1482174 0.09234204 0.2116368 0.07257313
#>             TLI       CFI
#> stats 0.7300952 0.9100317
```

``` r

itemfitPlot(fit)
```

![](polytomous-models_files/figure-html/unnamed-chunk-6-1.png)

``` r

personfitPlot(fit)
```

![](polytomous-models_files/figure-html/unnamed-chunk-7-1.png)

## Visualizing

For polytomous items,
[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
shows the probability of **every response category** as a separate curve
— not just the probability of a correct response:

``` r

tracePlot(fit)
```

![](polytomous-models_files/figure-html/unnamed-chunk-8-1.png)

The curves of adjacent categories overlap in the middle range of ability
— as ability increases, the probability of a low category decreases
while the probability of a high category increases.

[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md)
shows every threshold as a separately colored point, from light (lowest)
to dark (highest):

``` r

itemDist(fit)
```

![](polytomous-models_files/figure-html/unnamed-chunk-9-1.png)

The item-person map works the same way, showing every threshold instead
of a single difficulty:

``` r

itempersonMap(fit)
```

![](polytomous-models_files/figure-html/unnamed-chunk-10-1.png)

And
[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
combines the item-person map, scale characteristic curve, test
information curve and conditional reliability curve:

``` r

summaryPlot(fit)
```

![](polytomous-models_files/figure-html/unnamed-chunk-11-1.png)

## Nominal models

Nominal-response items have unordered categories and therefore no
thresholds. For such models, the location-based plots
([`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md),
[`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md),
[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md))
stop with an explanatory error, but all other plots work as usual:

``` r

fit_nom <- mirt(Science, "F1 = 1-4", itemtype = "nominal", verbose = FALSE)
tracePlot(fit_nom)
```

![](polytomous-models_files/figure-html/unnamed-chunk-12-1.png)

``` r

itemDist(fit_nom)
#> Error:
#> ! This model has no item location (difficulty or threshold) parameters (item types: nominal). Nominal-response items, for example, have unordered categories and therefore no difficulties.
```

## Mixed models

Tests that mix dichotomous and polytomous items are supported as well.
Here, the first four items are polytomous (`Science`) and the last three
are dichotomous (binary items sampled from the expanded `LSAT7` data
set):

``` r

data(LSAT7)
set.seed(1)
lsat <- expand.table(LSAT7)
data_mixed <- cbind(Science, lsat[sample(nrow(lsat), nrow(Science)), 1:3])
fit_mixed <- mirt(data_mixed, "F1 = 1-7", verbose = FALSE)

tracePlot(fit_mixed)
```

![](polytomous-models_files/figure-html/unnamed-chunk-14-1.png)

``` r

itemDist(fit_mixed)
```

![](polytomous-models_files/figure-html/unnamed-chunk-15-1.png)

[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
shows the category probabilities of the polytomous items and the
correct-response probability of the dichotomous ones;
[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md)
shows difficulties and thresholds together.

## Where to go next

- The [dichotomous
  models](https://masurp.github.io/ggmirt/articles/dichotomous-models.md)
  tutorial covers the dichotomous item types in more detail.
- The [reference](https://masurp.github.io/ggmirt/reference/index.html)
  lists all functions with their arguments.

## References

- Karlheinz, R., & Melich, A. (1992). Euro-Barometer 38.1: *Consumer
  Protection and Perceptions of Science and Technology*. INRA (Europe),
  Brussels.
- Bock, R. D. (1997). The nominal categories model. In W. J. van der
  Linden & R. K. Hambleton (Eds.), *Handbook of modern item response
  theory* (pp. 287–336). Springer.
