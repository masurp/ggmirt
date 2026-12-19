# Parallel tests

Parallel tests are two test forms that measure the same trait with the
same precision, but with different items. They are useful whenever
people are tested twice, for example before and after an intervention,
and should not see the same items again.

In IRT, two forms can be regarded as parallel if their test information
curves coincide: they then measure equally precisely at every level of
theta. This tutorial fits a Rasch model to an item pool, splits the pool
into two forms and compares them with
[`testInfoCompare()`](https://masurp.github.io/ggmirt/reference/testInfoCompare.md).

## Data

We use `SAT12`, the responses of 600 students to 32 multiple-choice
items of a science test. The data contain the chosen response options,
so the items are first scored as correct or incorrect with
[`key2binary()`](https://philchalmers.github.io/mirt/reference/key2binary.html):

``` r

library(mirt)
library(ggmirt)

key <- c(1, 4, 5, 2, 3, 1, 2, 1, 3, 1, 2, 4, 2, 1, 5, 3,
         4, 4, 1, 4, 3, 3, 4, 1, 3, 5, 1, 3, 1, 5, 4, 5)
data <- key2binary(SAT12, key = key)
```

## Fitting the item pool

``` r

fit <- mirt(data, 1, itemtype = "Rasch", verbose = FALSE)
```

In the Rasch model, all items have the same discrimination, so that an
item is fully described by its difficulty. This makes it straightforward
to build parallel forms: two forms with the same number of items and
similar difficulties have similar information curves. With a 2PL model,
the discriminations would have to be balanced as well.

Formally, the information that a Rasch item provides at a given theta is
P_i(\theta)(1 - P_i(\theta)), where P_i(\theta) is the probability of a
correct response. It is largest where this probability is .5, that is,
at the item’s difficulty. The test information is the sum over all
items:

I(\theta) = \sum\_{i} P_i(\theta)\\(1 - P_i(\theta))

Two forms whose items have the same difficulties therefore have the same
information curve.

[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md)
shows that the difficulties are spread widely, from very easy items to
rather difficult ones:

``` r

itemDist(fit)
```

![](parallel-tests_files/figure-html/unnamed-chunk-4-1.png)

## Building two forms

We sort the items by difficulty and assign them alternately to the two
forms. Both forms then contain 16 items that cover the same range of
difficulties:

``` r

b <- coef(fit, IRTpars = TRUE, simplify = TRUE)$items[, "b"]
by_difficulty <- order(b)

items_a <- by_difficulty[seq(1, 32, by = 2)]
items_b <- by_difficulty[seq(2, 32, by = 2)]

form_a <- mirt(data[, items_a], 1, itemtype = "Rasch", verbose = FALSE)
form_b <- mirt(data[, items_b], 1, itemtype = "Rasch", verbose = FALSE)
```

## Comparing the forms

[`testInfoCompare()`](https://masurp.github.io/ggmirt/reference/testInfoCompare.md)
draws both test information curves in one plot. The area under each
curve is filled, so that regions in which the forms differ stand out:

``` r

testInfoCompare(form_a, form_b, labels = c("Form A", "Form B"))
```

![](parallel-tests_files/figure-html/unnamed-chunk-6-1.png)

The two curves, and hence the two fills, are almost identical. Both
forms thus measure with nearly the same precision across the whole range
of theta. For comparison, a split that ignores difficulty, with the 16
easiest items in one form and the 16 most difficult in the other,
results in two forms that measure well in different regions:

``` r

form_easy <- mirt(data[, by_difficulty[1:16]], 1, itemtype = "Rasch", verbose = FALSE)
form_hard <- mirt(data[, by_difficulty[17:32]], 1, itemtype = "Rasch", verbose = FALSE)

testInfoCompare(form_easy, form_hard, labels = c("Easy items", "Difficult items"),
                title = "Non-parallel tests")
```

![](parallel-tests_files/figure-html/unnamed-chunk-7-1.png)

More than two forms can be compared in one plot. Naming the models sets
their labels:

``` r

testInfoCompare("Form A" = form_a, "Form B" = form_b,
                "Easy items" = form_easy, "Difficult items" = form_hard,
                title = "Four forms of the test")
```

![](parallel-tests_files/figure-html/unnamed-chunk-8-1.png)

## How similar are the scores?

Equal information curves show that the forms are equally precise.
Whether they rank people similarly can be checked by correlating the
person estimates of the two forms:

``` r

cor(fscores(form_a), fscores(form_b))
#>           F1
#> F1 0.6626867
```

The correlation is clearly below 1. This is not a sign that the forms
measure different things. Each form has only 16 items, so that both sets
of estimates contain measurement error, which attenuates their
correlation. The conditional reliability of a single form shows how
precise it is:

``` r

conRelPlot(form_a)
```

![](parallel-tests_files/figure-html/unnamed-chunk-10-1.png)

If a higher correlation between the forms is needed, each form needs
more items.

## Limitations

The procedure rests on the assumption that the Rasch model holds. For
these data, a 2PL model fits better (compare the models with
[`anova()`](https://rdrr.io/r/stats/anova.html), as shown in the
[dichotomous
models](https://masurp.github.io/ggmirt/articles/dichotomous-models.md)
tutorial), which means that the items do differ in their discrimination.
The comparison above nevertheless remains informative, because both
forms were fitted separately and their information curves still
coincide. In an application, we recommend to verify the result with the
better-fitting model.

## Where to go next

- [Dichotomous
  models](https://masurp.github.io/ggmirt/articles/dichotomous-models.md)
  covers the Rasch, 2PL and 3PL model in more detail.
- The [reference](https://masurp.github.io/ggmirt/reference/index.html)
  lists all functions with their arguments.

## References

- Rasch, G. (1960). *Probabilistic models for some intelligence and
  attainment tests*. Danmarks Paedagogiske Institut.
- Wood, R., Wilson, D. T., Gibbons, R. D., Schilling, S. G., Muraki, E.,
  & Bock, R. D. (2003). *TESTFACT 4 for Windows: Test scoring, item
  statistics, and full-information item factor analysis* \[Computer
  software\]. Scientific Software International.
