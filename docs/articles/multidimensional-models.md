# Multidimensional models

`mirt` fits multidimensional models — e.g., tests with several
underlying topics — and three `ggmirt` functions support such models:
[`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md),
[`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md)
and
[`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md).
The other functions
([`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md),
[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md),
[`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md),
[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md),
…) plot along a single theta axis and stop with an explanatory error.
This tutorial fits a 3-factor model to `SAT12`, a real data set from a
grade 12 science assessment.

## Data

`SAT12` contains 600 respondents × 32 items measuring three topics —
chemistry, biology and physics — with a 5-point scoring key:

``` r

library(mirt)
library(ggmirt)

data(SAT12)
head(SAT12)
#>   Item.1 Item.2 Item.3 Item.4 Item.5 Item.6 Item.7 Item.8 Item.9 Item.10
#> 1      1      4      5      2      3      1      2      1      3       1
#> 2      3      4      2      8      3      3      2      8      3       1
#> 3      1      4      5      4      3      2      2      3      3       2
#> 4      2      4      4      2      3      3      2      4      3       2
#> 5      2      4      5      2      3      2      2      1      1       2
#> 6      1      4      3      1      3      2      2      3      3       1
#>   Item.11 Item.12 Item.13 Item.14 Item.15 Item.16 Item.17 Item.18 Item.19
#> 1       2       4       2       1       5       3       4       4       1
#> 2       2       8       2       1       5       2       4       1       1
#> 3       2       1       3       1       5       5       4       1       3
#> 4       2       4       2       1       5       2       4       1       3
#> 5       2       4       2       1       5       4       4       5       1
#> 6       2       3       2       1       5       5       4       4       1
#>   Item.20 Item.21 Item.22 Item.23 Item.24 Item.25 Item.26 Item.27 Item.28
#> 1       4       3       3       4       1       3       5       1       3
#> 2       4       3       3       8       1       8       4       1       4
#> 3       4       3       3       1       1       3       4       1       3
#> 4       4       3       1       5       2       5       4       1       3
#> 5       4       3       3       3       1       1       5       1       3
#> 6       4       3       3       4       1       1       4       1       4
#>   Item.29 Item.30 Item.31 Item.32
#> 1       1       5       4       5
#> 2       5       8       4       8
#> 3       4       4       4       1
#> 4       4       2       4       2
#> 5       1       2       4       1
#> 6       2       3       4       3
```

## Fitting a 3-factor model

The model argument can be a single number indicating the number of
factors to extract. All items load on all factors, so this is an
exploratory model; the resulting factor correlations show whether the
factors are distinct:

``` r

fit <- mirt(SAT12, 3, itemtype = "graded", verbose = FALSE,
            max_EM = 500, technical = list(message = FALSE))
```

The output shows convergence and the log-likelihood. The factor
correlations (from [`summary()`](https://rdrr.io/r/base/summary.html))
are low — F1–F2 = 0.20, F1–F3 = 0.03, F2–F3 = 0.03 — consistent with
three largely distinct topics:

``` r

summary(fit)$fcor
#> 
#> Rotation:  oblimin 
#> 
#> Rotated factor loadings: 
#> 
#>              F1       F2       F3      h2
#> Item.1   0.4314 -0.15144  0.20267 0.22640
#> Item.2  -0.2108  0.11912 -0.29550 0.13682
#> Item.3  -0.3103 -0.04939  0.13027 0.11928
#> Item.4   0.0748 -0.02647  0.06756 0.01021
#> Item.5  -0.0962  0.25680  0.45177 0.27467
#> Item.6   0.3960  0.02366 -0.00364 0.16112
#> Item.7   0.2753  0.07537 -0.09773 0.09749
#> Item.8   0.2310 -0.16516  0.13358 0.08326
#> Item.9   0.1113 -0.07841  0.30306 0.10711
#> Item.10  0.3896  0.10957 -0.05929 0.18286
#> Item.11  0.0616  0.82555  0.02161 0.70758
#> Item.12 -0.0241 -0.02993 -0.00698 0.00184
#> Item.13  0.2396 -0.14645 -0.16252 0.09058
#> Item.14  0.4156  0.10211  0.24063 0.26524
#> Item.15 -0.4931 -0.19430  0.14055 0.33375
#> Item.16 -0.0158  0.09007  0.02512 0.00855
#> Item.17 -0.2431  0.07395  0.21620 0.10230
#> Item.18 -0.2395 -0.03909  0.04128 0.06373
#> Item.19  0.4290  0.22116 -0.04508 0.27159
#> Item.20 -0.4616  0.14322  0.09977 0.21528
#> Item.21 -0.1669 -0.29992  0.17069 0.16223
#> Item.22  0.1472 -0.33339 -0.24012 0.17405
#> Item.23 -0.1557  0.11373 -0.04758 0.03232
#> Item.24  0.5219  0.01505 -0.01019 0.27557
#> Item.25 -0.0411  0.18684  0.12613 0.05069
#> Item.26 -0.5536  0.01915 -0.01679 0.30333
#> Item.27  0.6622  0.08335 -0.00647 0.46749
#> Item.28  0.2242  0.07250  0.21456 0.11175
#> Item.29  0.4004 -0.20843  0.23969 0.22936
#> Item.30 -0.1688 -0.07292  0.16213 0.06280
#> Item.31 -0.2050  0.16585 -0.07594 0.06156
#> Item.32 -0.0871  0.00275  0.00568 0.00750
#> 
#> Rotated SS loadings:  3.165 1.332 0.883 
#> 
#> Factor correlations: 
#> 
#>       F1    F2 F3
#> F1 1.000         
#> F2 0.202 1.000   
#> F3 0.027 0.033  1
#>           F1         F2         F3
#> F1 1.0000000 0.20190426 0.02695810
#> F2 0.2019043 1.00000000 0.03312183
#> F3 0.0269581 0.03312183 1.00000000
```

## Person parameter distribution

[`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md)
shows the distribution of the estimated factor scores. For
multidimensional models, each dimension gets its own panel:

``` r

personDist(fit)
```

![](multidimensional-models_files/figure-html/unnamed-chunk-5-1.png)

## Item and person fit

[`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md)
shows the item infit and outfit statistics for each item:

``` r

itemfitPlot(fit)
```

![](multidimensional-models_files/figure-html/unnamed-chunk-6-1.png)

[`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md)
shows the same statistics for each respondent:

``` r

personfitPlot(fit)
```

![](multidimensional-models_files/figure-html/unnamed-chunk-7-1.png)

## What does not work

Because the other functions plot along a single theta axis, they are not
supported for multidimensional models.
[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md),
for example, stops with a message:

``` r

tracePlot(fit)
#> Error:
#> ! This function supports only unidimensional models, but `model` has 3 latent dimensions.
```

If you need a single-factor view of a multidimensional test, fit a
unidimensional model separately — or dichotomize the items with
[`key2binary()`](https://philchalmers.github.io/mirt/reference/key2binary.html)
and fit a dichotomous model.

## Where to go next

- The [dichotomous
  models](https://masurp.github.io/ggmirt/articles/dichotomous-models.md)
  tutorial covers unidimensional dichotomous models in more detail.
- The [reference](https://masurp.github.io/ggmirt/reference/index.html)
  lists all functions with their arguments.

## References

- Wood, R., Wilson, D. T., Gibbons, R. D., Schilling, S. G., Muraki, E.,
  & Bock, R. D. (2003). *TESTFACT 4 for Windows: Test Scoring, Item
  Statistics, and Full-information Item Factor Analysis* \[Computer
  software\]. Lincolnwood, IL: Scientific Software International.
