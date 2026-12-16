# Methods and formulas

This page documents how the quantities in the plots are computed. It is
meant for readers who want to check or cite a method. The estimation of
the models, and all quantities marked with *(mirt)*, are the work of the
[`mirt`](https://github.com/philchalmers/mirt) package (Chalmers, 2012).

**Notation.** P\_{ik}(\theta) is the probability of response category k
of item i, x\_{pi} the response of person p, a_i and d_i the slope and
intercept of an item, and \phi(\theta; \mu, \sigma^2) the normal density
of the latent trait.

## Curves

**Category probabilities** P\_{ik}(\theta) *(mirt)*, shown by
[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
and
[`itemSurfacePlot()`](https://masurp.github.io/ggmirt/reference/itemSurfacePlot.md),
follow from the item model. The formulas are given in the tutorials on
[dichotomous](https://masurp.github.io/ggmirt/articles/dichotomous-models.md)
and
[polytomous](https://masurp.github.io/ggmirt/articles/polytomous-models.md)
models.

**Expected item score**
([`itemScorePlot()`](https://masurp.github.io/ggmirt/reference/itemScorePlot.md))
and **expected sum score**
([`scaleCharPlot()`](https://masurp.github.io/ggmirt/reference/scaleCharPlot.md)),
with categories scored as in the data:

E_i(\theta) = \sum_k k \\ P\_{ik}(\theta), \qquad T(\theta) = \sum_i
E_i(\theta)

**Item information** *(mirt)* and **test information**
([`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md),
[`testInfoPlot()`](https://masurp.github.io/ggmirt/reference/testInfoPlot.md)),
with the standard error of measurement:

I_i(\theta) = \sum_k \frac{P'\_{ik}(\theta)^2}{P\_{ik}(\theta)}, \qquad
I(\theta) = \sum_i I_i(\theta), \qquad SE(\theta) =
\frac{1}{\sqrt{I(\theta)}}

**Conditional reliability**
([`conRelPlot()`](https://masurp.github.io/ggmirt/reference/conRelPlot.md)),
with \sigma^2 the variance of the latent trait (of the respective
group):

r\_{xx}(\theta) = \frac{I(\theta)}{I(\theta) + 1/\sigma^2}

## Person estimates

[`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md)
shows expected a posteriori (EAP) estimates *(mirt)*: the mean of the
posterior distribution of theta given all responses of a person. They
are pulled toward the mean of the latent distribution, the more so the
less informative the responses are. For models with more than two
dimensions, quasi-Monte Carlo integration is used.

## Confidence intervals

The intervals (`ci = TRUE`) are computed with the delta method. Let
\hat\xi be the estimated parameters with covariance matrix \mathbf{V}
*(mirt)*, and f(\theta; \xi) a curve. Then

SE\big(f(\theta)\big) = \sqrt{\mathbf{g}^\top \mathbf{V} \\ \mathbf{g}},
\qquad \mathbf{g} = \frac{\partial f(\theta; \xi)}{\partial
\xi}\bigg\|\_{\xi = \hat\xi}

The derivatives are obtained numerically. This takes the dependencies
between all parameters into account, including parameters that are
constrained to be equal and, for the reliability, an estimated latent
variance.

To keep the limits within the possible range, the intervals are formed
on a transformed scale h and transformed back:

h^{-1}\Big(h(f) \pm z\_{1-\alpha/2} \\ \|h'(f)\| \\ SE(f)\Big)

| Quantity                    | Transformation h                       |
|:----------------------------|:---------------------------------------|
| Probabilities               | \log\frac{f}{1 - f}                    |
| Expected scores             | \log\frac{f - \min}{\max - f}          |
| Information, standard error | \log f                                 |
| Reliability                 | \log\frac{f}{1 - f} = \log(I \sigma^2) |
| Item locations *(mirt)*     | none                                   |

The intervals are pointwise. See [Understanding the
uncertainty](https://masurp.github.io/ggmirt/articles/uncertainty.md)
for what this means.

## Observed proportions

`tracePlot(empirical = TRUE)` compares the curves with observed
proportions. As theta is unknown, each person contributes to every point
t with the posterior density of their theta at t (Stone, 2000):

\hat{P}\_{ik}(t) = \frac{\sum_p w_p(t) \\ \mathbb{1}\[x\_{pi} =
k\]}{\sum_p w_p(t)}, \qquad w_p(t) = \frac{L_p(t) \\ \phi(t; \mu,
\sigma^2)}{\int L_p(\theta) \\ \phi(\theta; \mu, \sigma^2) \\ d\theta}

L_p(\theta) is the likelihood of all observed responses of person p.
People who did not answer the item are left out of the sums. The points
are placed at equal distances between \mu - 2\sigma and \mu + 2\sigma.

If the model is correct, numerator and denominator have the ratio
P\_{ik}(t) in expectation, so the points lie on the curve apart from
sampling error. This does not hold for the more common approach of
dividing people into groups by their estimated theta: the estimates are
pulled toward the mean and depend on the response to the item itself,
which makes the points steeper than the curve even for a correct model.

The standard error is that of a ratio of two sums over independent
persons, and the interval is formed on the log-odds scale:

SE\big(\hat{P}\_{ik}(t)\big) = \frac{\sqrt{\sum_p w_p(t)^2 \\
\big(\mathbb{1}\[x\_{pi} = k\] - \hat{P}\_{ik}(t)\big)^2}}{\sum_p
w_p(t)}

It treats the item parameters as known. As these were estimated from the
same data, the points lie even closer to the curves than the intervals
suggest.

## Item and person fit

All fit statistics are computed by
[`mirt::itemfit()`](https://philchalmers.github.io/mirt/reference/itemfit.html)
and
[`mirt::personfit()`](https://philchalmers.github.io/mirt/reference/personfit.html).
See [Which item fit
statistic?](https://masurp.github.io/ggmirt/articles/checking-models.html#which-item-fit-statistic)
for advice on when to use them.

**Infit and outfit** are based on the residuals r\_{pi} = x\_{pi} -
E_i(\hat\theta_p) and the model-implied variances W\_{pi} of the
responses. For an item, with sums over the N persons:

\text{outfit}\_i = \frac{1}{N} \sum_p \frac{r\_{pi}^2}{W\_{pi}}, \qquad
\text{infit}\_i = \frac{\sum_p r\_{pi}^2}{\sum_p W\_{pi}}

Person fit uses the same formulas with sums over items. The standardized
versions shown by
[`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md)
are approximately standard normal if the model is correct.

**S-X2** (Orlando & Thissen, 2000) compares observed and expected
proportions among the N_s people with sum score s. For a dichotomous
item in a test of J items:

S\text{-}X^2_i = \sum\_{s=1}^{J-1} N_s \frac{(O\_{is} -
E\_{is})^2}{E\_{is}(1 - E\_{is})}

Sparse cells are merged before the statistic is computed.

**RMSEA**, plotted by
[`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md)
for all chi-square type statistics X^2 with df degrees of freedom:

RMSEA = \sqrt{\frac{\max(X^2 - df, \\ 0)}{df \\ (N - 1)}}

## Local dependence

**Q3** (Yen, 1984) *(mirt)* is the correlation between the residuals
r\_{pi} and r\_{pj} of two items across persons. As its expected value
is slightly negative even under local independence,
[`localDepPlot()`](https://masurp.github.io/ggmirt/reference/localDepPlot.md)
evaluates the difference to the mean of all pairs (Christensen et al.,
2017) and outlines the pairs with \|Q\_{3,ij} - \overline{Q}\_3\| above
the threshold.

**LD** (Chen & Thissen, 1997) *(mirt)* compares the observed two-way
table of two items with the one that the model implies, by a chi-square
statistic X^2\_{ij}. The plot shows its standardized form, with a sign
that indicates whether the items are more (+) or less (–) strongly
related than expected:

V\_{ij} = \pm\sqrt{\frac{X^2\_{ij}}{N \\ (\min(K_i, K_j) - 1)}}

with K_i the number of categories of item i.

## Differential item functioning

[`difPlot()`](https://masurp.github.io/ggmirt/reference/difPlot.md)
follows Meade (2010). For each of the N_F people in the focal group, the
expected item score is computed with the parameters of the focal group,
E_i^F, and with those of the reference group, E_i^R, both at the
person’s EAP estimate \hat\theta_p:

SIDS_i = \frac{1}{N_F} \sum_p \big(E_i^F(\hat\theta_p) -
E_i^R(\hat\theta_p)\big), \qquad UIDS_i = \frac{1}{N_F} \sum_p
\big\|E_i^F(\hat\theta_p) - E_i^R(\hat\theta_p)\big\|

ESSD_i = \frac{SIDS_i}{\sqrt{\big(s^2\_{F,i} + s^2\_{R,i}\big) / 2}}

where s^2\_{F,i} and s^2\_{R,i} are the variances of the two sets of
expected scores across the same people. The results agree with those of
[`mirt::empirical_ES()`](https://philchalmers.github.io/mirt/reference/empirical_ES.html),
which supports two groups.

## How the computations are tested

The test suite of the package compares the plotted values with results
that were obtained in a different way: hand calculations for models with
known parameters, the textbook formulas above, and other
implementations. Among others, the confidence bands are compared with
closed-form solutions for 2PL and graded items. The tests are part of
the [source
code](https://github.com/masurp/ggmirt/tree/main/tests/testthat).

## References

- Chalmers, R. P. (2012). mirt: A multidimensional item response theory
  package for the R environment. *Journal of Statistical Software,
  48*(6), 1–29. <https://doi.org/10.18637/jss.v048.i06>
- Chen, W.-H., & Thissen, D. (1997). Local dependence indexes for item
  pairs using item response theory. *Journal of Educational and
  Behavioral Statistics, 22*(3), 265–289.
- Christensen, K. B., Makransky, G., & Horton, M. (2017). Critical
  values for Yen’s Q3: Identification of local dependence in the Rasch
  model using residual correlations. *Applied Psychological Measurement,
  41*(3), 178–194. <https://doi.org/10.1177/0146621616677520>
- Meade, A. W. (2010). A taxonomy of effect size measures for the
  differential functioning of items and scales. *Journal of Applied
  Psychology, 95*(4), 728–743. <https://doi.org/10.1037/a0018966>
- Orlando, M., & Thissen, D. (2000). Likelihood-based item-fit indices
  for dichotomous item response theory models. *Applied Psychological
  Measurement, 24*(1), 50–64.
  <https://doi.org/10.1177/01466216000241003>
- Stone, C. A. (2000). Monte Carlo based null distribution for an
  alternative goodness-of-fit test statistic in IRT models. *Journal of
  Educational Measurement, 37*(1), 58–75.
- Yen, W. M. (1984). Effects of local item dependence on the fit and
  equating performance of the three-parameter logistic model. *Applied
  Psychological Measurement, 8*(2), 125–145.
