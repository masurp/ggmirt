# Parallel tests

The Rasch model has a property that makes it ideal for building small
and parallel tests: because all items share the same discrimination
parameter, item and person parameters are invariant across samples
(specific objectivity). In practice, that means a test built from a
subset of the items behaves similarly to the full test — as long as the
subset covers the same range of difficulties. This tutorial shows how to
build two parallel tests from a Rasch model fitted to `SAT12` and
compare them with
[`testInfoCompare()`](https://masurp.github.io/ggmirt/reference/testInfoCompare.md).

## Data

`SAT12` contains 32 polytomous items measuring three topics (chemistry,
biology and physics). For a parallel-test comparison, a unidimensional
Rasch model is a natural choice, so the items are dichotomized with
[`key2binary()`](https://philchalmers.github.io/mirt/reference/key2binary.html)
using the scoring key from the `SAT12` documentation:

``` r

library(mirt)
library(ggmirt)

data(SAT12)
key <- c(1,4,5,2,3,1,2,1,3,1,2,4,2,1,5,3,4,4,1,4,3,3,4,1,3,5,1,3,1,5,4,5)
data <- key2binary(SAT12, key = key)
head(data)
#>      Item.1 Item.2 Item.3 Item.4 Item.5 Item.6 Item.7 Item.8 Item.9 Item.10
#> [1,]      1      1      1      1      1      1      1      1      1       1
#> [2,]      0      1      0      0      1      0      1      0      1       1
#> [3,]      1      1      1      0      1      0      1      0      1       0
#> [4,]      0      1      0      1      1      0      1      0      1       0
#> [5,]      0      1      1      1      1      0      1      1      0       0
#> [6,]      1      1      0      0      1      0      1      0      1       1
#>      Item.11 Item.12 Item.13 Item.14 Item.15 Item.16 Item.17 Item.18 Item.19
#> [1,]       1       1       1       1       1       1       1       1       1
#> [2,]       1       0       1       1       1       0       1       0       1
#> [3,]       1       0       0       1       1       0       1       0       0
#> [4,]       1       1       1       1       1       0       1       0       0
#> [5,]       1       1       1       1       1       0       1       0       1
#> [6,]       1       0       1       1       1       0       1       1       1
#>      Item.20 Item.21 Item.22 Item.23 Item.24 Item.25 Item.26 Item.27 Item.28
#> [1,]       1       1       1       1       1       1       1       1       1
#> [2,]       1       1       1       0       1       0       0       1       0
#> [3,]       1       1       1       0       1       1       0       1       1
#> [4,]       1       1       0       0       0       0       0       1       1
#> [5,]       1       1       1       0       1       0       1       1       1
#> [6,]       1       1       1       1       1       0       0       1       0
#>      Item.29 Item.30 Item.31 Item.32
#> [1,]       1       1       1       1
#> [2,]       0       0       1       0
#> [3,]       0       0       1       0
#> [4,]       0       0       1       0
#> [5,]       1       0       1       0
#> [6,]       0       0       1       0
```

## Fit the full test

``` r

fit <- mirt(data, "F1 = 1-32", itemtype = "Rasch", verbose = FALSE)
```

The Rasch model estimates one difficulty per item (the shared
discrimination parameter is fixed to 1). Inspect the difficulties:

``` r

coef(fit, IRTpars = TRUE, simplify = TRUE)$items
#>         a          b g u
#> Item.1  1  1.0771395 0 1
#> Item.2  1 -0.3315262 0 1
#> Item.3  1  1.0962524 0 1
#> Item.4  1  0.5736787 0 1
#> Item.5  1 -0.5813790 0 1
#> Item.6  1  1.9123801 0 1
#> Item.7  1 -1.3417614 0 1
#> Item.8  1  1.5926114 0 1
#> Item.9  1 -2.3237357 0 1
#> Item.10 1  0.3616316 0 1
#> Item.11 1 -4.4490644 0 1
#> Item.12 1  0.3938052 0 1
#> Item.13 1 -0.7911398 0 1
#> Item.14 1 -1.1242284 0 1
#> Item.15 1 -1.7242245 0 1
#> Item.16 1  0.4018707 0 1
#> Item.17 1 -3.6200655 0 1
#> Item.18 1  0.7084832 0 1
#> Item.19 1 -0.2366929 0 1
#> Item.20 1 -2.2045001 0 1
#> Item.21 1 -2.6842044 0 1
#> Item.22 1 -2.9914909 0 1
#> Item.23 1  0.9103599 0 1
#> Item.24 1 -1.1528614 0 1
#> Item.25 1  0.5903210 0 1
#> Item.26 1  0.1788654 0 1
#> Item.27 1 -2.0937589 0 1
#> Item.28 1 -0.1502886 0 1
#> Item.29 1  0.7687963 0 1
#> Item.30 1  0.2738049 0 1
#> Item.31 1 -1.8522330 0 1
#> Item.32 1  1.8984835 0 1
```

The items span a wide range of difficulties — a good basis for parallel
tests.

## Build two parallel halves

Sort the items by difficulty and assign every other item to each test.
The two halves contain equally many items and — crucially — cover the
same range of difficulties, which is what makes them parallel:

``` r

loc <- coef(fit, IRTpars = TRUE, simplify = TRUE)$items[, 2]
h <- order(loc)

test1 <- mirt(data[, h[seq(1, 32, 2)]], "F1 = 1-16", itemtype = "Rasch", verbose = FALSE)
test2 <- mirt(data[, h[seq(2, 32, 2)]], "F1 = 1-16", itemtype = "Rasch", verbose = FALSE)
```

## Compare the tests

[`testInfoCompare()`](https://masurp.github.io/ggmirt/reference/testInfoCompare.md)
plots the test information curves of both tests on top of each other:

``` r

testInfoCompare(test1, test2, labels = c("Test 1", "Test 2"))
```

![](parallel-tests_files/figure-html/unnamed-chunk-6-1.png)

The two curves overlap almost completely — the tests are nearly
parallel. A quick numerical check is to correlate the person ability
estimates of each test with the full test:

``` r

cor.test(fscores(test1), fscores(fit))
#> 
#>  Pearson's product-moment correlation
#> 
#> data:  fscores(test1) and fscores(fit)
#> t = 51.33, df = 598, p-value < 2.2e-16
#> alternative hypothesis: true correlation is not equal to 0
#> 95 percent confidence interval:
#>  0.8868236 0.9165925
#> sample estimates:
#>       cor 
#> 0.9027837
```

``` r

cor.test(fscores(test2), fscores(fit))
#> 
#>  Pearson's product-moment correlation
#> 
#> data:  fscores(test2) and fscores(fit)
#> t = 57.334, df = 598, p-value < 2.2e-16
#> alternative hypothesis: true correlation is not equal to 0
#> 95 percent confidence interval:
#>  0.9065283 0.9313030
#> sample estimates:
#>       cor 
#> 0.9198277
```

Both correlations are above .90 — as expected, the parallel tests track
the full test closely.

## Where to go next

- The [dichotomous
  models](https://masurp.github.io/ggmirt/articles/dichotomous-models.md)
  tutorial covers the 3PL, 2PL and Rasch models in more detail.
- The [reference](https://masurp.github.io/ggmirt/reference/index.html)
  lists all functions with their arguments.

## References

- Rasch, G. (1960). *Probabilistic Models for Some Intelligence and
  Attainment Tests*. Copenhagen: Danmarks Paedogogiske Institut.
- Bock, R. D., & Lieberman, M. (1970). Fitting a response model for *n*
  dichotomously scored items. *Psychometrika, 35*(2), 179–197.
