# Getting started

`ggmirt` does not fit models itself. It takes a model that was fitted
with [`mirt`](https://github.com/philchalmers/mirt) and draws the plots
that are typically needed in an item response theory (IRT) analysis.
This article walks through that workflow once, from the data to every
plot the package offers. The
[tutorials](https://masurp.github.io/ggmirt/articles/index.html) then go
deeper into specific model families.

## Installation

`ggmirt` is not yet on CRAN, but can be installed from GitHub:

``` r

# install.packages("devtools")
devtools::install_github("masurp/ggmirt")
```

## Some terms first

IRT models describe how the probability of a response depends on a
person’s standing on a latent trait and on properties of the item. A few
terms recur throughout this documentation:

- **Theta** (θ) is the latent trait, often called *ability*. It is
  scaled like a z-score: 0 is the average person, and most people fall
  between -3 and 3.
- **Difficulty** (`b`) is the location of an item on the theta scale. In
  a 2PL model, a person whose theta equals `b` solves the item with a
  probability of .5.
- **Discrimination** (`a`) describes how sharply an item separates
  people below and above its difficulty. Larger values mean steeper
  curves.
- **Information** describes how precisely an item (or the whole test)
  measures at a given theta. More information means a smaller standard
  error.

In the 2PL model, these parameters are combined as follows. The
probability that person j answers item i correctly is

P(X\_{ij} = 1 \mid \theta_j) = \frac{\exp(a_i(\theta_j - b_i))}{1 +
\exp(a_i(\theta_j - b_i))}

The [tutorials](https://masurp.github.io/ggmirt/articles/index.html)
give the formula of each model along with its curves.

## Fitting a model

The data need to have one row per respondent and one column per item.
Here we simulate responses of 500 people to 8 dichotomous
(correct/incorrect) items with
[`sim_irt()`](https://masurp.github.io/ggmirt/reference/sim_irt.md):

``` r

library(mirt)
library(ggmirt)

data <- sim_irt(500, 8, seed = 123)
head(data)
#> # A tibble: 6 x 8
#>      V1    V2    V3    V4    V5    V6    V7    V8
#>   <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
#> 1     1     1     0     0     1     0     1     1
#> 2     0     1     0     0     1     0     0     1
#> 3     1     1     1     1     1     0     1     1
#> 4     0     1     0     1     0     0     0     1
#> 5     0     1     0     0     1     0     1     1
#> 6     1     1     1     1     1     1     1     1
```

[`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html)
takes the data, a model specification and an item type. The simplest
specification is a number: `1` means one latent trait on which all items
load.

``` r

mod <- mirt(data, 1, itemtype = "2PL", verbose = FALSE)
mod
#> 
#> Call:
#> mirt(data = data, model = 1, itemtype = "2PL", verbose = FALSE)
#> 
#> Full-information item factor analysis with 1 factor(s).
#> Converged within 1e-04 tolerance after 15 EM iterations.
#> mirt version: 1.49 
#> M-step optimizer: BFGS 
#> EM acceleration: Ramsay 
#> Number of rectangular quadrature: 61
#> Latent density type: Gaussian 
#> 
#> Log-likelihood = -2384.656
#> Estimated parameters: 16 
#> AIC = 4801.312
#> BIC = 4868.746; SABIC = 4817.961
#> G2 (239) = 209.28, p = 0.9176
#> RMSEA = 0, CFI = NaN, TLI = NaN
```

Printing the model shows whether the estimation converged, the
log-likelihood and the number of estimated parameters. If the model did
not converge, do not interpret the plots.

Two arguments are worth knowing from the start:

- `itemtype` sets the item model. For dichotomous items, the common
  choices are `"Rasch"` (difficulty only), `"2PL"` (difficulty and
  discrimination) and `"3PL"` (additionally a guessing parameter). For
  items with more than two ordered categories, `"graded"` and `"gpcm"`
  are typical. See
  [`?mirt`](https://philchalmers.github.io/mirt/reference/mirt.html) for
  the full list.
- The model can also be written out with
  [`mirt.model()`](https://philchalmers.github.io/mirt/reference/mirt.model.html)
  syntax, for example `"F1 = 1-8"` for a factor `F1` measured by items 1
  to 8. This is mainly needed for models with several factors, where
  each factor goes on its own line (see the [multidimensional
  tutorial](https://masurp.github.io/ggmirt/articles/multidimensional-models.html)).

### Inspecting the parameters

[`coef()`](https://rdrr.io/r/stats/coef.html) with `IRTpars = TRUE`
returns the parameters in the familiar IRT metric:

``` r

coef(mod, IRTpars = TRUE, simplify = TRUE)$items
#>            a           b g u
#> V1 0.8221608 -0.79033523 0 1
#> V2 0.7320101 -0.35722474 0 1
#> V3 0.8729659  1.76077511 0 1
#> V4 1.0156084  0.08506773 0 1
#> V5 0.6170742  0.16883056 0 1
#> V6 1.0173123  1.76217241 0 1
#> V7 1.3647524  0.51682825 0 1
#> V8 0.9234600 -1.35371594 0 1
```

The columns `a` and `b` are the discrimination and difficulty described
above. `g` is the lower asymptote (guessing) and `u` the upper
asymptote. In a 2PL model they are fixed to 0 and 1.

## Visualizing the model

All functions take the fitted model as their first argument.

### Item and person distributions

The **item-person map** (also known as a Wright map) shows the
distribution of the person estimates on top and the item difficulties
below, on the same theta axis. It answers whether the items are located
where the people are. Items far away from most people tell us little
about them.

``` r

itempersonMap(mod)
```

![](ggmirt_files/figure-html/unnamed-chunk-5-1.png)

The two panels are also available on their own, as
[`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md)
and
[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md):

``` r

itemDist(mod)
```

![](ggmirt_files/figure-html/unnamed-chunk-6-1.png)

### Item curves

**Item characteristic curves** show how the probability of a correct
response rises with theta. The position of a curve reflects the item’s
difficulty, its steepness the discrimination.

``` r

tracePlot(mod)
```

![](ggmirt_files/figure-html/unnamed-chunk-7-1.png)

**Item information curves** show where on the theta scale each item
measures precisely. An item is most informative around its difficulty,
and items with a higher discrimination are more informative overall.

``` r

itemInfoPlot(mod)
```

![](ggmirt_files/figure-html/unnamed-chunk-8-1.png)

Both functions accept `items` to select items and `facet = FALSE` to
draw them in one panel, which makes comparisons easier:

``` r

tracePlot(mod, items = c(1, 4, 7), facet = FALSE)
```

![](ggmirt_files/figure-html/unnamed-chunk-9-1.png)

### Test curves

The **test information curve** is the sum of all item information
curves. The second panel shows the standard error of measurement, which
is small where information is high. Together they show for which range
of theta the test is suited.

``` r

testInfoPlot(mod)
```

![](ggmirt_files/figure-html/unnamed-chunk-10-1.png)

**Conditional reliability** expresses the same idea on the familiar
reliability metric from 0 to 1. Unlike a single coefficient such as
Cronbach’s alpha, it shows that reliability differs across the theta
scale.

``` r

conRelPlot(mod)
```

![](ggmirt_files/figure-html/unnamed-chunk-11-1.png)

The **scale characteristic curve** translates theta into the expected
sum score, here the expected number of correct responses out of 8.

``` r

scaleCharPlot(mod)
```

![](ggmirt_files/figure-html/unnamed-chunk-12-1.png)

### Fit

[`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md)
shows the infit and outfit mean-square statistics of each item. Values
around 1 are expected under the model, and values between 0.5 and 1.5
(the dashed lines) are commonly regarded as productive for measurement
(Linacre, 2002).

``` r

itemfitPlot(mod)
```

![](ggmirt_files/figure-html/unnamed-chunk-13-1.png)

For 2PL and polytomous models, the S-X2 statistic is the more common
choice. It comes with a significance test:

``` r

itemfitPlot(mod, fit_stats = "S_X2")
```

![](ggmirt_files/figure-html/unnamed-chunk-14-1.png)

To see where an item deviates from the model, add the observed
proportions to the curves with `tracePlot(mod, empirical = TRUE)`.

[`localDepPlot()`](https://masurp.github.io/ggmirt/reference/localDepPlot.md)
checks the assumption that the items have nothing in common beyond the
latent trait. Outlined pairs of items would be suspicious:

``` r

localDepPlot(mod)
```

![](ggmirt_files/figure-html/unnamed-chunk-15-1.png)

[`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md)
shows the distribution of the corresponding statistics across persons
and highlights response patterns that do not align with the model. A
small share of misfitting persons (around 5%) is to be expected.

``` r

personfitPlot(mod)
```

![](ggmirt_files/figure-html/unnamed-chunk-16-1.png)

### Everything at once

[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
combines the item-person map, the scale characteristic curve, the test
information curve and the conditional reliability curve in one figure:

``` r

summaryPlot(mod)
```

![](ggmirt_files/figure-html/unnamed-chunk-17-1.png)

### Confidence intervals

If the model was fitted with `SE = TRUE`, all curves and item locations
can be drawn with confidence intervals:

``` r

mod_se <- mirt(data, 1, itemtype = "2PL", SE = TRUE, verbose = FALSE)
tracePlot(mod_se, ci = TRUE)
```

![](ggmirt_files/figure-html/unnamed-chunk-18-1.png)

### Comparing models

[`testInfoCompare()`](https://masurp.github.io/ggmirt/reference/testInfoCompare.md)
draws the test information curves of two or more models on top of each
other. Here, we compare the full test with a short form that contains
only the first four items:

``` r

mod_short <- mirt(data[, 1:4], 1, itemtype = "2PL", verbose = FALSE)
testInfoCompare(mod, mod_short, labels = c("8 items", "4 items"))
```

![](ggmirt_files/figure-html/unnamed-chunk-19-1.png)

[`traceCompare()`](https://masurp.github.io/ggmirt/reference/traceCompare.md)
does the same for the item characteristic curves of models that were
fitted to the same items. Here, a Rasch model is compared with the 2PL
model. The curves differ most for the items whose discrimination is far
from the average:

``` r

mod_rasch <- mirt(data, 1, itemtype = "Rasch", verbose = FALSE)
traceCompare(Rasch = mod_rasch, "2PL" = mod)
```

![](ggmirt_files/figure-html/unnamed-chunk-20-1.png)

## Customizing plots

Every function returns a `ggplot` object
([`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
and
[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
return a grid of several plots). You can therefore change them with the
usual `ggplot2` functions:

``` r

library(ggplot2)

itemInfoPlot(mod, facet = FALSE) +
  labs(title = "Where do the items measure best?", color = "Item") +
  theme(legend.position = "right")
```

![](ggmirt_files/figure-html/unnamed-chunk-21-1.png)

The package style is available as
[`theme_ggmirt()`](https://masurp.github.io/ggmirt/reference/theme_ggmirt.md),
so that your own plots can match:

``` r

ggplot(data.frame(theta = fscores(mod)[, 1]), aes(theta)) +
  geom_density() +
  theme_ggmirt()
```

![](ggmirt_files/figure-html/unnamed-chunk-22-1.png)

## Which function works for which model?

| Function | Dichotomous | Ordered polytomous | Nominal | Multidimensional | Multiple groups |
|:---|:--:|:--:|:--:|:--:|:--:|
| [`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md), [`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md), [`itemScorePlot()`](https://masurp.github.io/ggmirt/reference/itemScorePlot.md) | yes | yes | yes | no | yes |
| [`testInfoPlot()`](https://masurp.github.io/ggmirt/reference/testInfoPlot.md), [`conRelPlot()`](https://masurp.github.io/ggmirt/reference/conRelPlot.md), [`scaleCharPlot()`](https://masurp.github.io/ggmirt/reference/scaleCharPlot.md) | yes | yes | yes | no | yes |
| [`testInfoCompare()`](https://masurp.github.io/ggmirt/reference/testInfoCompare.md), [`traceCompare()`](https://masurp.github.io/ggmirt/reference/traceCompare.md) | yes | yes | yes | no | no |
| [`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md) | yes | yes | no | no | yes |
| [`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md), [`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md) | yes | yes | no | no | no |
| [`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md), [`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md), [`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md), [`localDepPlot()`](https://masurp.github.io/ggmirt/reference/localDepPlot.md) | yes | yes | yes | yes | yes |
| [`itemSurfacePlot()`](https://masurp.github.io/ggmirt/reference/itemSurfacePlot.md) | no | no | no | yes | no |
| [`difPlot()`](https://masurp.github.io/ggmirt/reference/difPlot.md) | yes | yes | yes | no | only |
| [`traceData()`](https://masurp.github.io/ggmirt/reference/model-data.md), [`itemInfoData()`](https://masurp.github.io/ggmirt/reference/model-data.md), [`itemScoreData()`](https://masurp.github.io/ggmirt/reference/model-data.md), [`testCurveData()`](https://masurp.github.io/ggmirt/reference/model-data.md) | yes | yes | yes | no | yes |
| [`itemParData()`](https://masurp.github.io/ggmirt/reference/model-data.md), [`itemParTable()`](https://masurp.github.io/ggmirt/reference/itemParTable.md) | yes | yes | no | no | yes |

Tests that mix dichotomous and polytomous items are supported wherever
both item types are. The location-based functions
([`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md),
[`itemParData()`](https://masurp.github.io/ggmirt/reference/model-data.md),
[`itemParTable()`](https://masurp.github.io/ggmirt/reference/itemParTable.md),
[`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md),
[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md))
need items with ordered categories. They also do not work for the item
types `"grsm"` and `"sequential"`, because `mirt` cannot convert their
parameters to the IRT metric.
[`itemSurfacePlot()`](https://masurp.github.io/ggmirt/reference/itemSurfacePlot.md)
is the counterpart of
[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
for multidimensional models and works for all of their item types. In
all unsupported cases, the function stops with an error that explains
why.

## Where to go next

- [Dichotomous
  models](https://masurp.github.io/ggmirt/articles/dichotomous-models.md):
  choosing between the Rasch, 2PL and 3PL model on real data
- [Polytomous
  models](https://masurp.github.io/ggmirt/articles/polytomous-models.md):
  graded response, partial credit, nominal and mixed models
- [Multidimensional
  models](https://masurp.github.io/ggmirt/articles/multidimensional-models.html):
  what `ggmirt` supports for models with several factors
- [Multiple groups and
  DIF](https://masurp.github.io/ggmirt/articles/multiple-groups.md):
  finding items that work differently between groups
- [Parallel
  tests](https://masurp.github.io/ggmirt/articles/parallel-tests.html):
  splitting an item pool into two comparable test forms
- [Checking a
  model](https://masurp.github.io/ggmirt/articles/checking-models.html):
  finding out whether and where a model misfits, and which item fit
  statistic to use
- [Reading the
  plots](https://masurp.github.io/ggmirt/articles/interpreting-plots.html):
  what a good and a problematic pattern looks like in each plot
- [Customizing
  plots](https://masurp.github.io/ggmirt/articles/customizing-plots.html):
  labels, colors, themes, combining and exporting plots
- [Understanding the
  uncertainty](https://masurp.github.io/ggmirt/articles/uncertainty.html):
  what the confidence intervals mean
- [Methods and
  formulas](https://masurp.github.io/ggmirt/articles/methods.html): how
  everything is computed
- [FAQ](https://masurp.github.io/ggmirt/articles/faq.html):
  non-converged models, missing data, unsupported item types and other
  common questions
- The [reference](https://masurp.github.io/ggmirt/reference/index.html)
  lists all functions with their arguments.

## References

- Chalmers, R. P. (2012). mirt: A multidimensional item response theory
  package for the R environment. *Journal of Statistical Software,
  48*(6), 1–29. <https://doi.org/10.18637/jss.v048.i06>
- Linacre, J. M. (2002). What do infit and outfit, mean-square and
  standardized mean? *Rasch Measurement Transactions, 16*(2), 878.
