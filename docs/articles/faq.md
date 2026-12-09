# Frequently asked questions

``` r

library(mirt)
library(ggmirt)

data <- expand.table(LSAT7)
```

## Models

### Which models can I plot?

Any model fitted with
[`mirt::mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html)
that has one latent trait, with any item type. Three groups of plots
have additional requirements:

- [`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md),
  [`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
  and
  [`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
  need item locations. They do not work for nominal items and for the
  item types `"grsm"` and `"sequential"` (see below).
- For models with several latent traits, only
  [`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md),
  [`itemfitPlot()`](https://masurp.github.io/ggmirt/reference/itemfitPlot.md)
  and
  [`personfitPlot()`](https://masurp.github.io/ggmirt/reference/personfitPlot.md)
  are available.

The table in [Getting
started](https://masurp.github.io/ggmirt/articles/ggmirt.html#which-function-works-for-which-model)
gives the full overview.

### My model did not converge. Can I still plot it?

The functions will draw the plots, but the estimates behind them are not
trustworthy.
[`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html)
warns if the estimation stopped before converging, and the result can be
checked afterwards:

``` r

mod <- mirt(data, 1, itemtype = "3PL", verbose = FALSE,
            technical = list(NCYCLES = 5))
#> Warning: EM cycles terminated after 5 iterations.
extract.mirt(mod, "converged")
#> [1] FALSE
```

(Here, the number of iterations was limited to 5 to provoke the
problem.) The usual remedies are to allow more iterations with
`technical = list(NCYCLES = 2000)`, or to fit a simpler model. Models
with many parameters per item, such as the 3PL model, often need larger
samples.

### Why does `itemDist()` stop with an error for my polytomous model?

There are two possible reasons, and the error message says which one
applies.

Nominal items have no ordered categories and hence no locations on the
theta scale. For the item types `"grsm"` and `"sequential"`, `mirt`
cannot convert the parameters to the IRT metric
(`coef(model, IRTpars = TRUE)` fails as well):

``` r

mod_grsm <- mirt(Science, 1, itemtype = "grsm", verbose = FALSE)
itemDist(mod_grsm)
#> Error:
#> ! mirt cannot convert this model to the IRT parameterization (item types: grsmIRT), so item locations are not available.
```

All curve-based plots, such as
[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
and
[`testInfoPlot()`](https://masurp.github.io/ggmirt/reference/testInfoPlot.md),
work for these models. If you need the item locations, `"graded"` or
`"gpcm"` are closely related alternatives.

### Can I plot multiple-group models?

Not directly. The functions expect a single-group model and stop with an
error for models fitted with
[`multipleGroup()`](https://philchalmers.github.io/mirt/reference/multipleGroup.html).
You can, however, extract each group with
[`extract.group()`](https://philchalmers.github.io/mirt/reference/extract.group.html)
and plot it on its own:

``` r

set.seed(2)
group <- sample(rep(c("A", "B"), each = 500))
mod_groups <- multipleGroup(data, 1, group = group, verbose = FALSE)

group_a <- extract.group(mod_groups, "A")
tracePlot(group_a, title = "Group A")
```

![](faq_files/figure-html/unnamed-chunk-5-1.png)

### Can I use models from other packages, such as `TAM`, `ltm` or `eRm`?

No. `ggmirt` relies on functions of `mirt` to compute curves and fit
statistics. Most models from these packages can be fitted with
[`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html) as
well.

## Data

### Does it work with missing data?

Yes. [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html)
uses all available responses of each person, and all plots can be drawn
from the resulting model:

``` r

data_missing <- as.matrix(data)
set.seed(1)
data_missing[sample(length(data_missing), 250)] <- NA

mod_missing <- mirt(data_missing, 1, verbose = FALSE)
itemfitPlot(mod_missing)
```

![](faq_files/figure-html/unnamed-chunk-6-1.png)

Keep in mind that this approach assumes that the responses are missing
at random. Persons with few responses also have imprecise estimates,
which shows in
[`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md)
as estimates that are pulled toward the mean.

### Why are the response categories in my plot numbered differently than in my data?

`mirt` requires consecutive category values. If a category of an item
was never chosen,
[`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html)
recodes the item and prints a message. The original values are not
stored in the model, so the plots show the recoded ones. In the
following example, nobody chose category 2, and the categories 1, 3 and
4 become 1, 2 and 3:

``` r

science <- Science
science$Comfort[science$Comfort == 2] <- 1
table(science$Comfort)
#> 
#>   1   3   4 
#>  37 266  89

mod_recoded <- mirt(science, 1, verbose = FALSE)
#> "Comfort" re-mapped to ensure all categories have a distance of 1
tracePlot(mod_recoded, items = "Comfort")
```

![](faq_files/figure-html/unnamed-chunk-7-1.png)

It is worth checking with [`table()`](https://rdrr.io/r/base/table.html)
whether all categories of each item were used before fitting the model.

## Plots

### Why is the x-axis wider than the `theta_range` I set?

[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md),
[`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
and
[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
widen the axis if an item location lies outside `theta_range`, so that
no item is silently dropped. The axis is extended to the next whole
number, but at most to -6 and 6. To restrict the plot to a narrower
region on purpose, add `ggplot2::coord_cartesian(xlim = c(-3, 3))` to
the plot returned by
[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md).

### What do labels such as “13.2 \>” at the edge of the plot mean?

They mark item locations beyond -6 or 6. Such a location is drawn at the
edge of the axis and labelled with its actual value, so that one extreme
item does not compress all others. Estimates this far out usually
indicate a problem with the item: almost everyone (or no one) chose a
category, or the item has a very low discrimination. Check the item with
[`table()`](https://rdrr.io/r/base/table.html) and its parameters with
`coef(model, IRTpars = TRUE, simplify = TRUE)`.

### Why are all lines grey?

[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
and
[`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md)
distinguish items by color when they are drawn in one panel. Beyond
eight items, colors can no longer be told apart reliably, so all lines
are drawn in grey and the legend is dropped. Select the items you want
to compare with `items`, or use `facet = TRUE` to give each item its own
panel.

### Why does R warn about “removed rows” when I plot the person distribution?

The warning
`Removed ... rows containing non-finite outside the scale range (stat_bin())`
means that some persons have estimates outside `theta_range` and are
therefore not shown in
[`personDist()`](https://masurp.github.io/ggmirt/reference/personDist.md),
[`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
or
[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md).
The number in the warning is the number of persons concerned. Set a
wider `theta_range` to include them.

### Why do I get an error or a warning about `adj_factor` or `n.answers`?

Both arguments belong to earlier versions and are now ignored.
[`testInfoPlot()`](https://masurp.github.io/ggmirt/reference/testInfoPlot.md)
shows information and standard error in separate panels, so the standard
error no longer needs to be rescaled with `adj_factor`.
[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
takes the number of response categories from the model, which makes
`n.answers` unnecessary. Remove the arguments from your code.

### How do I change colors, labels or the theme?

See [Customizing
plots](https://masurp.github.io/ggmirt/articles/customizing-plots.md).

### How do I interpret a plot?

See [Reading the
plots](https://masurp.github.io/ggmirt/articles/interpreting-plots.md).
The help page of each function also has a section on how to read its
plot.

## Something else?

Please report bugs and suggest features on
[GitHub](https://github.com/masurp/ggmirt/issues). A small example that
reproduces the problem, ideally with one of the data sets that ship with
`mirt`, helps a lot.
