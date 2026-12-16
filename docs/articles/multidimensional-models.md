# Multidimensional models

A multidimensional model assumes that the responses depend on more than
one latent trait, for example because a test covers several topics.
`mirt` was built for such models. `ggmirt`, in contrast, supports them
only partly: most of its plots are drawn along a single theta axis,
which does not exist when there are several traits.

Five functions work with multidimensional models:
[`itemSurfacePlot()`](https://masurp.github.io/ggmirt/reference/itemSurfacePlot.md),
[`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md),
[`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md),
[`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md)
and
[`localDepPlot()`](https://masurp.github.io/ggmirt/reference/localDepPlot.md).
All others stop with an error. This tutorial shows what is possible and
how to work around the limitation.

## Is one dimension enough?

[`localDepPlot()`](https://masurp.github.io/ggmirt/reference/localDepPlot.md)
helps to answer this question before a multidimensional model is fitted.
To show the pattern, we simulate a test with six reading and six math
items that measure two correlated traits (r = .4), and fit a model with
only one:

``` r

library(mirt)
library(ggmirt)

set.seed(11)
slopes <- rep(c(1.2, 1.5, 1.8), 2)
a <- cbind(c(slopes, rep(0, 6)), c(rep(0, 6), slopes))
d <- rep(seq(-1.2, 1.2, length.out = 6), 2)
two_traits <- simdata(a, matrix(d), 1000, itemtype = "2PL",
                      sigma = matrix(c(1, .4, .4, 1), 2))
colnames(two_traits) <- c(paste0("Read_", 1:6), paste0("Math_", 1:6))

one_factor <- mirt(two_traits, 1, verbose = FALSE)
localDepPlot(one_factor)
```

![](multidimensional-models_files/figure-html/unnamed-chunk-2-1.png)

The items form two blocks. Within the reading items and within the math
items, the residuals are more strongly related than on average (red),
and between the two sets less strongly (blue). No single pair exceeds
the threshold and is outlined. It is the pattern that gives the second
dimension away. A model with one factor per set of items confirms it:

``` r

two_factors <- mirt(two_traits, mirt.model("Reading = 1-6
                                            Math = 7-12
                                            COV = Reading*Math"),
                    verbose = FALSE)
anova(one_factor, two_factors)
#>                  AIC    SABIC       HQ      BIC    logLik      X2 df p
#> one_factor  14795.16 14836.72 14839.93 14912.95 -7373.581             
#> two_factors 14437.47 14480.76 14484.10 14560.16 -7193.735 359.693  1 0
```

Use the plot to judge the model with too few factors rather than the
final one. If each factor is measured by only a few items, the residuals
within a factor are negatively correlated even if the model is correct.

Real data are rarely this clear, as the following example shows.

## Data

`SAT12` contains the responses of 600 students to 32 multiple-choice
items of a grade 12 science test that covers chemistry, biology and
physics. The data hold the chosen response option (1 to 5), not whether
the response was correct. We therefore first score the items with
[`key2binary()`](https://philchalmers.github.io/mirt/reference/key2binary.html),
using the answer key from the `mirt` documentation:

``` r

key <- c(1, 4, 5, 2, 3, 1, 2, 1, 3, 1, 2, 4, 2, 1, 5, 3,
         4, 4, 1, 4, 3, 3, 4, 1, 3, 5, 1, 3, 1, 5, 4, 5)
data <- key2binary(SAT12, key = key)
data[1:5, 1:8]
#>      Item.1 Item.2 Item.3 Item.4 Item.5 Item.6 Item.7 Item.8
#> [1,]      1      1      1      1      1      1      1      1
#> [2,]      0      1      0      0      1      0      1      0
#> [3,]      1      1      1      0      1      0      1      0
#> [4,]      0      1      0      1      1      0      1      0
#> [5,]      0      1      1      1      1      0      1      1
```

## Fitting the models

The multidimensional 2PL model extends the unidimensional one by giving
each item one slope per latent trait. With two traits:

P(X\_{ij} = 1 \mid \theta\_{j1}, \theta\_{j2}) =
\frac{\exp(a\_{i1}\theta\_{j1} + a\_{i2}\theta\_{j2} + d_i)}{1 +
\exp(a\_{i1}\theta\_{j1} + a\_{i2}\theta\_{j2} + d_i)}

The slopes a\_{i1} and a\_{i2} express how strongly the item depends on
each trait, and the intercept d_i its easiness. The model is called
*compensatory*: a low value on one trait can be offset by a high value
on the other.

We fit a model with one factor and a model with two factors. Passing a
number as the model fits an *exploratory* model, in which every item may
load on every factor:

``` r

fit_1f <- mirt(data, 1, itemtype = "2PL", verbose = FALSE)
fit_2f <- mirt(data, 2, itemtype = "2PL", verbose = FALSE)

anova(fit_1f, fit_2f)
#>             AIC    SABIC       HQ      BIC    logLik     X2 df p
#> fit_1f 19105.91 19184.13 19215.46 19387.31 -9488.955            
#> fit_2f 19073.96 19190.07 19236.56 19491.67 -9441.980 93.951 31 0
```

The likelihood-ratio test and the AIC favor the two-factor model,
whereas the BIC favors the one-factor model. The evidence for a second
dimension is thus mixed, and
[`localDepPlot()`](https://masurp.github.io/ggmirt/reference/localDepPlot.md)
shows no blocks of items either:

``` r

localDepPlot(fit_1f)
```

![](multidimensional-models_files/figure-html/unnamed-chunk-6-1.png)

We use the two-factor model here to illustrate the plots.

[`summary()`](https://rdrr.io/r/base/summary.html) returns the rotated
factor loadings and the correlation between the factors:

``` r

summary(fit_2f, suppress = .25)
#> 
#> Rotation:  oblimin 
#> 
#> Rotated factor loadings: 
#> 
#>            F1    F2      h2
#> Item.1        0.432 0.20158
#> Item.2  0.280 0.455 0.44200
#> Item.3  0.299 0.298 0.28729
#> Item.4        0.462 0.16278
#> Item.5        0.366 0.25733
#> Item.6        0.488 0.32162
#> Item.7  0.742       0.42488
#> Item.8        0.296 0.14123
#> Item.9  0.497       0.17244
#> Item.10 0.435       0.28746
#> Item.11 0.629       0.51484
#> Item.12       0.273 0.04686
#> Item.13 0.505       0.33094
#> Item.14       0.591 0.34945
#> Item.15 0.688       0.45408
#> Item.16       0.428 0.18253
#> Item.17 0.537       0.45653
#> Item.18 0.410 0.378 0.50095
#> Item.19       0.301 0.19611
#> Item.20 0.310 0.440 0.45630
#> Item.21 0.525       0.19662
#> Item.22 0.504       0.44552
#> Item.23       0.558 0.21977
#> Item.24 0.523       0.36275
#> Item.25       0.580 0.25822
#> Item.26       0.592 0.47821
#> Item.27 0.596       0.56758
#> Item.28       0.349 0.28428
#> Item.29       0.482 0.22915
#> Item.30             0.05584
#> Item.31 0.372 0.530 0.66059
#> Item.32             0.00617
#> 
#> Rotated SS loadings:  4.451 4.119 
#> 
#> Factor correlations: 
#> 
#>       F1 F2
#> F1 1.000   
#> F2 0.611  1
```

The two factors are substantially correlated. Whether they correspond to
the topics of the test cannot be judged from the data alone, because the
documentation does not say which item belongs to which topic.

If you know which items belong to which factor, you can fit a
*confirmatory* model with
[`mirt.model()`](https://philchalmers.github.io/mirt/reference/mirt.model.html)
syntax. Each factor needs its own line, and `COV` frees the correlation
between the factors. For a test in which items 1 to 8 measure one trait
and items 9 to 16 another, the specification looks as follows (not run,
as `SAT12` has no such documented structure):

``` r

spec <- "F1 = 1-8
         F2 = 9-16
         COV = F1*F2"
fit_conf <- mirt(my_data, spec, itemtype = "2PL")
```

## Person distributions

[`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md)
shows the distribution of the person estimates in a separate panel for
each factor:

``` r

personDist(fit_2f)
```

![](multidimensional-models_files/figure-html/unnamed-chunk-9-1.png)

## Item and person fit

[`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md)
and
[`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md)
work as for unidimensional models, because infit and outfit are computed
per item and per person, irrespective of the number of factors. For a
test of item fit, use `fit_stats = "S_X2"`. The other statistics are
available for unidimensional models only.

``` r

itemfitPlot(fit_2f)
```

![](multidimensional-models_files/figure-html/unnamed-chunk-10-1.png)

``` r

personfitPlot(fit_2f)
```

![](multidimensional-models_files/figure-html/unnamed-chunk-11-1.png)

## Item characteristic surfaces

With two factors, an item characteristic curve becomes a surface over
both traits.
[`itemSurfacePlot()`](https://masurp.github.io/ggmirt/reference/itemSurfacePlot.md)
draws it, with the probability of a correct response as the height and
the color of the surface:

``` r

itemSurfacePlot(fit_2f, items = 7)
```

![](multidimensional-models_files/figure-html/unnamed-chunk-12-1.png)

For this item, the probability rises with the second trait and falls
with the first. A low value on one trait can thus be offset by the
other, which is what makes the model compensatory. Note that the surface
is drawn from the unrotated parameters of the model (`coef(fit_2f)`),
not from the rotated loadings that
[`summary()`](https://rdrr.io/r/base/summary.html) reports, so the
directions of the two axes need not match the factors as interpreted
above.

Several items can be compared in one figure. Items whose surface rises
along one axis only depend on that trait alone:

``` r

itemSurfacePlot(fit_2f, items = c(7, 12, 20, 31))
```

![](multidimensional-models_files/figure-html/unnamed-chunk-13-1.png)

A surface that falls towards the viewer hides part of itself. `azimuth`
turns the surface and `elevation` changes the height of the viewpoint:

``` r

itemSurfacePlot(fit_2f, items = 20, azimuth = 215, elevation = 35)
```

![](multidimensional-models_files/figure-html/unnamed-chunk-14-1.png)

For polytomous items,
[`itemSurfacePlot()`](https://masurp.github.io/ggmirt/reference/itemSurfacePlot.md)
draws one surface per response category. For models with more than two
factors, `dims` selects the two factors to show, and the others are held
at the value given by `fixed`.

## What does not work

All other functions describe an item or the test as a function of a
single theta and stop with an error for such models:

``` r

tracePlot(fit_2f)
#> Error:
#> ! This function supports only unidimensional models, but `model` has 2 latent dimensions.
```

If you need these plots and the factors are distinct subscales, fit one
unidimensional model per subscale and plot each of them with the full
set of functions. This ignores the correlation between the factors but
is often sufficient for describing the items.

Here, the one-factor model is a reasonable description of the data as
well, so all plots can be drawn from it:

``` r

summaryPlot(fit_1f)
```

![](multidimensional-models_files/figure-html/unnamed-chunk-16-1.png)

## Where to go next

- [Dichotomous
  models](https://masurp.github.io/ggmirt/articles/dichotomous-models.md)
  explains the plots for unidimensional models in detail.
- [Parallel
  tests](https://masurp.github.io/ggmirt/articles/parallel-tests.md)
  uses the same data to build two comparable test forms.

## References

- Chalmers, R. P. (2012). mirt: A multidimensional item response theory
  package for the R environment. *Journal of Statistical Software,
  48*(6), 1–29. <https://doi.org/10.18637/jss.v048.i06>
- Wood, R., Wilson, D. T., Gibbons, R. D., Schilling, S. G., Muraki, E.,
  & Bock, R. D. (2003). *TESTFACT 4 for Windows: Test scoring, item
  statistics, and full-information item factor analysis* \[Computer
  software\]. Scientific Software International.
