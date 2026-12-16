# Plotting local dependence between items

Takes a fitted mirt model and draws a heatmap of the residual
associations between all pairs of items, that is, of what the items
still have in common once the latent trait is accounted for. IRT models
assume that there is no such association (local independence).

## Usage

``` r
localDepPlot(
  model,
  type = "Q3",
  threshold = 0.2,
  labels = NULL,
  title = "Local Dependence"
)
```

## Arguments

- model:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html),
  or of class `MultipleGroupClass` returned by
  [`multipleGroup()`](https://philchalmers.github.io/mirt/reference/multipleGroup.html).
  May have several latent dimensions.

- type:

  the residual statistic, computed with `mirt::residuals()`: `"Q3"`
  (default), the correlation between the residuals of two items (Yen,
  1984), or `"LD"`, the signed, standardized (Cramer's V) version of the
  chi-square statistic by Chen and Thissen (1997).

- threshold:

  item pairs that deviate by more than this from the value expected
  under local independence are outlined. `.2` by default.

- labels:

  logical; whether to print the values in the cells. Defaults to doing
  so for up to 12 items.

- title:

  title for the plot.

## Value

a ggplot object.

## How to read this plot

Each cell is a pair of items. Red cells mark pairs that are more
strongly related than the model implies, blue cells pairs that are less
strongly related. Outlined cells exceed the threshold. Typical reasons
for a red cell are items with nearly the same wording, items that refer
to the same text or picture, or a second latent trait. Such pairs make
the test look more precise than it is. Consider dropping one of the
items, combining them, or fitting a model with an additional dimension.

Strongly negative values deserve a look as well. In models that estimate
discriminations (e.g. 2PL, graded), two items that are nearly duplicates
can take over the latent trait: both get extremely high discriminations,
and their residual correlation turns *negative* (or disappears, for LD).
Check the discriminations with
[`coef()`](https://rdrr.io/r/stats/coef.html), or look at the residuals
of a Rasch model.

Q3 values are slightly negative even if the items are locally
independent, by about -1 / (number of items - 1). They are therefore
judged relative to their mean (Christensen et al., 2017), which is given
in the caption and is the neutral color of the scale. LD values are
judged relative to 0. The threshold of .2 is a rule of thumb: suitable
values depend on the sample size, the number of items and the response
categories. With very few items, Q3 is hard to interpret.

For multiple-group models, each group has its own panel.

## References

- Chen WH, Thissen D. (1997). Local dependence indexes for item pairs
  using item response theory. Journal of Educational and Behavioral
  Statistics, 22(3), 265-289.

- Christensen KB, Makransky G, Horton M. (2017). Critical values for
  Yen's Q3: Identification of local dependence in the Rasch model using
  residual correlations. Applied Psychological Measurement, 41(3),
  178-194.

- Yen WM. (1984). Effects of local item dependence on the fit and
  equating performance of the three-parameter logistic model. Applied
  Psychological Measurement, 8(2), 125-145.

## See also

[Checking a
model](https://masurp.github.io/ggmirt/articles/checking-models.html)
for a worked example of all checks.

## Examples

``` r
library(mirt)
library(ggmirt)

data <- sim_irt(500, 8, seed = 123)
# Add an item that mostly repeats the answers to the first one
data$V9 <- ifelse(seq_len(500) %% 4 == 0, data$V2, data$V1)

mod <- mirt(data, 1, itemtype = "Rasch", verbose = FALSE)
localDepPlot(mod)

localDepPlot(mod, type = "LD")

```
