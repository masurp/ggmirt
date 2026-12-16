# Checking a model

Before the parameters of an IRT model are interpreted, it needs to be
clear that the model describes the data. This tutorial goes through the
checks in a sensible order: the model as a whole, pairs of items,
persons, and single items. For each check, it shows which function to
use, what to look for and what to do about a problem. A separate section
explains [which item fit statistic to use](#which-item-fit-statistic)
for which model.

## Data with known problems

We simulate 1500 respondents and 15 multiple-choice items, and build in
three problems:

- `Q3` can be solved by guessing (with a probability of .3).
- `Q10` is so similar to `Q7` that half of the respondents simply repeat
  their answer.
- 75 respondents (5%) answer at random.

``` r

library(mirt)
library(ggmirt)

set.seed(2025)
n <- 1500
a <- rep(c(1.2, 1.5, 1.8), 5)
b <- seq(-2, 2, length.out = 15)[c(8, 2, 13, 5, 11, 1, 9, 15, 4, 7, 12, 3, 10, 6, 14)]
guessing <- replace(rep(0, 15), 3, .3)

data <- simdata(matrix(a), matrix(-a * b), n, itemtype = "3PL", guess = guessing)
colnames(data) <- paste0("Q", 1:15)

repeats <- runif(n) < .5
data[repeats, "Q10"] <- data[repeats, "Q7"]
data[1:75, ] <- rbinom(75 * 15, size = 1, prob = .5)
```

We start with a 2PL model:

``` r

fit <- mirt(data, 1, itemtype = "2PL", verbose = FALSE)
```

## Step 1: The model as a whole

[`M2()`](https://philchalmers.github.io/mirt/reference/M2.html) tests
whether the model reproduces the associations between the items
(Maydeu-Olivares & Joe, 2006). For polytomous items, use
`M2(fit, type = "C2")`.

``` r

M2(fit)
#>            M2 df p RMSEA RMSEA_5 RMSEA_95 SRMSR   TLI   CFI
#> stats 622.893 90 0 0.063   0.058    0.068 0.052 0.887 0.903
```

The test is significant and the RMSEA is above .06. Something is wrong,
but these indices do not say what. The opposite conclusion would be
premature as well: good overall fit can hide problems in single items.

## Step 2: Pairs of items

Start the search with local dependence. A pair of items that share more
than the latent trait distorts the parameters, and with them all the
checks that follow.

``` r

localDepPlot(fit, labels = TRUE)
```

![](checking-models_files/figure-html/unnamed-chunk-5-1.png)

One pair stands out: `Q7` and `Q10`. Their residuals are strongly
correlated although the model already accounts for the latent trait.

**What to do:** look at the wording of the items. If two items ask
nearly the same, drop one. If several items belong to the same text or
picture, add their scores up to one polytomous item, or add a dimension
to the model. Here, we drop `Q10`:

``` r

data_2 <- data[, colnames(data) != "Q10"]
fit_2 <- mirt(data_2, 1, itemtype = "2PL", verbose = FALSE)
M2(fit_2)
#>            M2 df p RMSEA RMSEA_5 RMSEA_95 SRMSR   TLI   CFI
#> stats 263.858 77 0  0.04   0.035    0.046 0.039 0.948 0.956
```

The fit is better, but not yet good.

## Step 3: Persons

``` r

personfitPlot(fit_2)
```

![](checking-models_files/figure-html/unnamed-chunk-7-1.png)

Both distributions have a long right tail: some people give responses
that are far more erratic than the model expects.
[`mirt::personfit()`](https://philchalmers.github.io/mirt/reference/personfit.html)
returns the values per person. `Zh` (Drasgow et al., 1985) summarizes in
one number how likely a person’s responses are under the model. Strongly
negative values indicate an unlikely pattern:

``` r

person_fit <- personfit(fit_2)
suspicious <- person_fit$Zh < -1.96
sum(suspicious)
#> [1] 70

# How many of the 75 random responders are among them?
sum(suspicious[1:75])
#> [1] 57
```

Most of the random responders are found, and few others.

**What to do:** treat this as a reason to look closer, not as a rule for
exclusion. Removing the people who fit worst improves the fit of *any*
model, right or wrong. Exclude respondents only if other evidence
supports it, such as very short response times or failed attention
checks, and report the results with and without them. In this example,
we know that these people answered at random, so we exclude them:

``` r

data_3 <- data_2[!suspicious, ]
fit_3 <- mirt(data_3, 1, itemtype = "2PL", verbose = FALSE)
```

## Step 4: Single items

For a 2PL model, S-X2 is the usual choice (see
[below](#which-item-fit-statistic)). As we test 14 items, we adjust the
p-values:

``` r

itemfitPlot(fit_3, fit_stats = "S_X2", p.adjust = "fdr")
```

![](checking-models_files/figure-html/unnamed-chunk-10-1.png)

No item is flagged, although we know that one of them does not follow
the model. The search should therefore not end here.
`tracePlot(empirical = TRUE)` shows the observed proportions next to the
curves:

``` r

tracePlot(fit_3, empirical = TRUE)
```

![](checking-models_files/figure-html/unnamed-chunk-11-1.png)

For most items, the points lie on the curve. For `Q3`, they form a
different shape: on the left, they level off at about .3 instead of
approaching 0. People with low values of theta solve the item more often
than a 2PL model allows. This is the typical pattern of guessing. The
2PL model can only respond with a flatter curve, which then misses the
points on the right as well.

**What to do:** the pattern suggests the remedy.

| Points compared to the curve | Likely reason | Possible remedy |
|:---|:---|:---|
| Level off above 0 on the left | Guessing | 3PL model for this item |
| Level off below 1 on the right | Even able people fail, e.g. an ambiguous item | Revise the item; upper asymptote (`"3PLu"`) |
| Rise less or more steeply (Rasch model) | Items differ in discrimination | 2PL model |
| Rise and fall again | The item measures something else, or the answer key is wrong | Check the key; drop the item |
| Differ for one response category | Category is rarely used or misunderstood | Merge categories; check the labels |

We add a guessing parameter for `Q3` only:

``` r

types <- ifelse(colnames(data_3) == "Q3", "3PL", "2PL")
fit_4 <- mirt(data_3, 1, itemtype = types, SE = TRUE, verbose = FALSE)
coef(fit_4)$Q3
#>               a1         d         g  u
#> par     1.611145 -2.357733 0.2820373  1
#> CI_2.5  0.748779 -3.576800 0.2249160 NA
#> CI_97.5 2.473510 -1.138666 0.3471678 NA
anova(fit_3, fit_4)
#>            AIC    SABIC       HQ      BIC    logLik     X2 df     p
#> fit_3 18897.26 18955.74 18952.31 19044.69 -9420.629                
#> fit_4 18888.31 18948.89 18945.34 19041.01 -9415.157 10.945  1 0.001
```

The lower asymptote `g` is estimated close to the true value of .3, and
the model comparison clearly favors the new model.

## Step 5: Check the final model

``` r

M2(fit_4)
#>           M2 df     p RMSEA RMSEA_5 RMSEA_95 SRMSR   TLI   CFI
#> stats 85.977 76 0.203  0.01       0    0.018  0.02 0.998 0.998
```

``` r

tracePlot(fit_4, items = "Q3", empirical = TRUE, ci = TRUE)
```

![](checking-models_files/figure-html/unnamed-chunk-14-1.png)

The overall test is no longer significant, and the points of `Q3` follow
the curve.

Once the model is settled, `itemInfoPlot(ridges = TRUE)` shows where on
the scale each item measures, and how well. Triangles mark the
difficulties:

``` r

itemInfoPlot(fit_4, ridges = TRUE)
```

![](checking-models_files/figure-html/unnamed-chunk-15-1.png)

[`itemParTable()`](https://masurp.github.io/ggmirt/reference/itemParTable.md)
collects the parameters and the item fit for a report. With
`format = TRUE`, the values are rounded and combined with their
intervals:

``` r

knitr::kable(itemParTable(fit_4, ci = TRUE, p.adjust = "fdr", format = TRUE))
```

| Item | a | b | g | S-X2 | df | RMSEA | p |
|:---|:---|:---|:---|:---|:---|:---|:---|
| Q1 | 1.12 \[0.94, 1.30\] | 0.03 \[-0.09, 0.14\] | 0.00 | 11.44 | 10 | 0.010 | .798 |
| Q2 | 1.66 \[1.35, 1.97\] | -1.67 \[-1.88, -1.47\] | 0.00 | 3.18 | 8 | 0.000 | .922 |
| Q3 | 1.61 \[0.75, 2.47\] | 1.46 \[1.19, 1.74\] | 0.28 \[0.22, 0.35\] | 7.43 | 10 | 0.000 | .798 |
| Q4 | 1.39 \[1.17, 1.61\] | -0.83 \[-0.97, -0.70\] | 0.00 | 8.98 | 10 | 0.000 | .798 |
| Q5 | 1.24 \[1.03, 1.45\] | 0.96 \[0.81, 1.12\] | 0.00 | 11.83 | 9 | 0.015 | .798 |
| Q6 | 1.71 \[1.34, 2.09\] | -2.12 \[-2.40, -1.83\] | 0.00 | 8.67 | 7 | 0.013 | .798 |
| Q7 | 1.09 \[0.92, 1.27\] | 0.33 \[0.21, 0.45\] | 0.00 | 6.64 | 10 | 0.000 | .817 |
| Q8 | 1.47 \[1.17, 1.78\] | 1.94 \[1.67, 2.21\] | 0.00 | 5.83 | 8 | 0.000 | .798 |
| Q9 | 1.93 \[1.61, 2.26\] | -1.11 \[-1.24, -0.97\] | 0.00 | 13.21 | 8 | 0.021 | .733 |
| Q11 | 1.47 \[1.22, 1.72\] | 1.17 \[1.01, 1.33\] | 0.00 | 7.58 | 9 | 0.000 | .798 |
| Q12 | 2.00 \[1.64, 2.35\] | -1.35 \[-1.50, -1.20\] | 0.00 | 14.66 | 8 | 0.024 | .733 |
| Q13 | 1.22 \[1.03, 1.41\] | 0.55 \[0.42, 0.67\] | 0.00 | 8.91 | 10 | 0.000 | .798 |
| Q14 | 1.46 \[1.23, 1.68\] | -0.57 \[-0.69, -0.46\] | 0.00 | 8.46 | 9 | 0.000 | .798 |
| Q15 | 2.07 \[1.64, 2.49\] | 1.55 \[1.37, 1.73\] | 0.00 | 7.63 | 7 | 0.008 | .798 |

Keep in mind that the final model was shaped by the same data that it is
now tested on. Its fit is therefore somewhat flattering. Report the
changes that were made and, if possible, confirm the model in a new
sample.

## Which item fit statistic?

[`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md)
offers several statistics through the argument `fit_stats`. They answer
different questions:

- **Infit and outfit** (`"infit"`) describe *how erratic* the responses
  to an item are, compared with what the model expects. They are effect
  sizes without a formal test. They stem from the Rasch tradition, where
  all items share the same discrimination and a deviating item shows up
  as more erratic (above 1) or more predictable (below 1) than expected.
  If the model estimates a discrimination for each item, it adapts to
  these differences, and infit and outfit have little left to detect.
- **S-X2** (`"S_X2"`; Orlando & Thissen, 2000, 2003; Kang & Chen, 2008,
  for polytomous items) tests whether the observed and expected
  responses agree among people with the same *sum score*. As the sum
  score is observed, the test does not depend on estimates of theta, and
  it keeps its error rate even in short tests.
- **PV-Q1** (`"PV_Q1"`; Chalmers & Ng, 2017) compares observed and
  expected responses along theta, and takes into account that theta is
  uncertain by using plausible values. It does not need sum scores, so
  that it works with missing responses and nominal items. It is cautious
  and often misses real deviations (see the simulation below). The
  plausible values are drawn at random: call
  [`set.seed()`](https://rdrr.io/r/base/Random.html) first to get the
  same result again.
- **X2 and G2** (`"X2"`, `"G2"`; Yen, 1981; McKinley & Mills, 1985)
  group people by their *estimated* theta and ignore that these
  estimates are uncertain. In short tests, they flag nearly every item,
  even if the model is correct. Use them only to reproduce earlier
  results.

#### Which statistic for which model?

| Model or situation | Typical choice | Also useful | Note |
|:---|:---|:---|:---|
| Rasch, partial credit | Infit and outfit | S-X2 | Infit/outfit for the size of misfit, S-X2 for a test |
| 2PL, 3PL | S-X2 | PV-Q1 | Infit and outfit are hardly informative |
| Graded, generalized partial credit | S-X2 | PV-Q1 | Rare categories are merged, which costs degrees of freedom |
| Nominal | PV-Q1 | `tracePlot(empirical = TRUE)` | No established standard. S-X2 runs, but groups people by a sum score that has no clear meaning here |
| Multidimensional | S-X2 | Infit and outfit | X2, G2 and PV-Q1 are not available |
| Multiple groups | As for the model in each group | [`difPlot()`](https://masurp.github.io/ggmirt/reference/difPlot.md) | Pass the full multiple-group model |
| Missing responses | PV-Q1 | Infit and outfit | S-X2 needs complete data; `na.rm = TRUE` drops everyone with a missing response |
| Very short tests (about 3 to 5 items) | `tracePlot(empirical = TRUE)` | S-X2, if available | Few or no degrees of freedom left |

In all cases: look at the size of the misfit and the p-value together,
adjust p-values for the number of items (`p.adjust = "fdr"`), and use
`tracePlot(empirical = TRUE)` to see what is going on.

### How much misfit is too much?

| Statistic | Common guideline | Caution |
|:---|:---|:---|
| Infit, outfit | 0.5 to 1.5 productive for measurement (Linacre, 2002); stricter ranges such as 0.8 to 1.2 for high-stakes tests (Wright & Linacre, 1994) | Conventions, not tests. With theta estimates from `mirt`, values lie slightly below 1 even if the model is correct |
| S-X2, PV-Q1 | Adjusted p \< .05 | With large samples, trivial misfit becomes significant; with small ones, serious misfit may not |
| RMSEA of these statistics | None that is generally accepted; compare the items with each other | Very variable with few degrees of freedom |

### Do the statistics keep their promises?

A small simulation shows why the choice matters. We repeatedly simulate
ten items for 1000 people. Nine items follow the 2PL model that we fit.
The last one contains guessing and should be flagged:

``` r

set.seed(1)
stats <- c("S_X2", "PV_Q1", "X2", "G2")
b_sim <- c(seq(-1.5, 1.5, length.out = 9), .5)

flagged <- replicate(50, {
  x <- simdata(matrix(rep(1.5, 10)), matrix(-1.5 * b_sim), 1000,
               itemtype = "3PL", guess = c(rep(0, 9), .3))
  m <- mirt(x, 1, itemtype = "2PL", verbose = FALSE)
  sapply(stats, function(s) {
    p <- as.data.frame(itemfit(m, fit_stats = s))[[paste0("p.", s)]]
    c(false_alarms = mean(p[1:9] < .05), guessing_found = p[10] < .05)
  })
})
round(t(apply(flagged, 1:2, mean, na.rm = TRUE)), 2)
#>       false_alarms guessing_found
#> S_X2          0.05           0.16
#> PV_Q1         0.00           0.00
#> X2            1.00           1.00
#> G2            1.00           1.00
```

`false_alarms` is the share of well-fitting items that were flagged and
should be about .05. S-X2 is close to this value. X2 and G2 flag almost
everything, so that finding the item with guessing means nothing. PV-Q1
raises no false alarms, but did not find the problem in any of the 50
samples.

S-X2 found it only rarely. Guessing is hard to detect in a short test,
because a 2PL model can imitate much of it with a flatter curve. A
statistic that is not significant is thus no proof of fit, which is one
more reason to look at the observed proportions.

## Checklist

1.  Overall fit:
    [`M2()`](https://philchalmers.github.io/mirt/reference/M2.html)
2.  Local dependence:
    [`localDepPlot()`](https://masurp.github.io/ggmirt/reference/localDepPlot.md)
3.  Persons:
    [`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md)
4.  Items:
    [`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md)
    with the statistic that suits the model, then
    `tracePlot(empirical = TRUE)`
5.  Groups, if there are any:
    [`difPlot()`](https://masurp.github.io/ggmirt/reference/difPlot.md)
    (see [Multiple groups and
    DIF](https://masurp.github.io/ggmirt/articles/multiple-groups.md))
6.  After each change, refit the model and check again

## Where to go next

- [Reading the
  plots](https://masurp.github.io/ggmirt/articles/interpreting-plots.md):
  what a good and a problematic pattern looks like in each plot
- [Understanding the
  uncertainty](https://masurp.github.io/ggmirt/articles/uncertainty.md):
  what confidence intervals add
- [Methods and
  formulas](https://masurp.github.io/ggmirt/articles/methods.md): how
  the statistics are computed

## References

- Chalmers, R. P., & Ng, V. (2017). Plausible-value imputation
  statistics for detecting item misfit. *Applied Psychological
  Measurement, 41*(5), 372–387.
  <https://doi.org/10.1177/0146621617692079>
- Drasgow, F., Levine, M. V., & Williams, E. A. (1985). Appropriateness
  measurement with polychotomous item response models and standardized
  indices. *British Journal of Mathematical and Statistical Psychology,
  38*(1), 67–86.
- Kang, T., & Chen, T. T. (2008). Performance of the generalized S-X2
  item fit index for polytomous IRT models. *Journal of Educational
  Measurement, 45*(4), 391–406.
  <https://doi.org/10.1111/j.1745-3984.2008.00071.x>
- Linacre, J. M. (2002). What do infit and outfit, mean-square and
  standardized mean? *Rasch Measurement Transactions, 16*(2), 878.
- Maydeu-Olivares, A., & Joe, H. (2006). Limited information
  goodness-of-fit testing in multidimensional contingency tables.
  *Psychometrika, 71*(4), 713–732.
  <https://doi.org/10.1007/s11336-005-1295-9>
- McKinley, R. L., & Mills, C. N. (1985). A comparison of several
  goodness-of-fit statistics. *Applied Psychological Measurement, 9*(1),
  49–57.
- Orlando, M., & Thissen, D. (2000). Likelihood-based item-fit indices
  for dichotomous item response theory models. *Applied Psychological
  Measurement, 24*(1), 50–64.
  <https://doi.org/10.1177/01466216000241003>
- Orlando, M., & Thissen, D. (2003). Further investigation of the
  performance of S-X2: An item fit index for use with dichotomous item
  response theory models. *Applied Psychological Measurement, 27*(4),
  289–298.
- Wright, B. D., & Linacre, J. M. (1994). Reasonable mean-square fit
  values. *Rasch Measurement Transactions, 8*(3), 370.
- Yen, W. M. (1981). Using simulation results to choose a latent trait
  model. *Applied Psychological Measurement, 5*(2), 245–262.
