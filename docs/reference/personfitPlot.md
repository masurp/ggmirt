# Plotting personfit estimates

Takes a fitted mirt model and plots the distribution of person infit and
outfit statistics, computed with
[`mirt::personfit()`](https://philchalmers.github.io/mirt/reference/personfit.html).
The idea is to show how many individuals have a response pattern that
does not align with the model. Ideally the share of misfitting response
patterns is low (e.g. \< 5%). Misfitting persons are highlighted in red.

## Usage

``` r
personfitPlot(model, std = TRUE, title = "Person Infit and Outfit Statistics")
```

## Arguments

- model:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html),
  or of class `MultipleGroupClass` returned by
  [`multipleGroup()`](https://philchalmers.github.io/mirt/reference/multipleGroup.html).

- std:

  logical; if `TRUE` (default), standardized (z) infit and outfit
  statistics are shown with cut-offs at +/-1.96. If `FALSE`, mean-square
  statistics are shown with cut-offs at 0.5 and 1.5.

- title:

  title for the plot.

## Value

a ggplot object.

## How to read this plot

The histograms show the distribution of infit and outfit across persons.
Persons outside the cut-offs (dashed lines) have response patterns that
the model does not describe well, for example because they guessed,
responded carelessly, or understood the items differently. A small share
of such persons (around 5% with the standardized statistics) is to be
expected by chance. A considerably larger share suggests that the model
does not hold for a part of the sample.

## References

- Linacre JM. (2002). What do Infit and Outfit, Mean-square and
  Standardized mean? Rasch Measurement Transactions, 16(2), p.878.
  https://www.rasch.org/rmt/rmt162f.htm

## See also

[Checking a
model](https://masurp.github.io/ggmirt/articles/checking-models.html)
for a worked example of all checks.

## Examples

``` r
library(mirt)
library(ggmirt)

data <- expand.table(LSAT7)
mod <- mirt(data, 1, verbose = FALSE)
personfitPlot(mod, std = FALSE)

```
