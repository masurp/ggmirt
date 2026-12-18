# Customizing plots

The functions in `ggmirt` return `ggplot` objects. Everything that works
with a `ggplot` therefore works here as well. This guide shows the most
common adjustments: what to change through the arguments of the
functions, what to change by adding `ggplot2` layers, and how to combine
and export plots.

``` r

library(mirt)
library(ggmirt)
library(ggplot2)

data <- expand.table(LSAT7)
mod <- mirt(data, 1, itemtype = "2PL", verbose = FALSE)
mod_grm <- mirt(Science, 1, itemtype = "graded", verbose = FALSE)
```

## Arguments of the functions

The most frequent adjustments are available as arguments.

**Selecting items and the range of theta.**
[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
and
[`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md)
take `items`, as positions or as names. All functions that have theta on
the x-axis take `theta_range`:

``` r

tracePlot(mod_grm, items = c("Comfort", "Future"), theta_range = c(-6, 6))
```

![](customizing-plots_files/figure-html/unnamed-chunk-3-1.png)

**One panel or several.** `facet` switches between one panel per item
and a single panel in which the items are distinguished by color. The
legend can be turned off with `legend = FALSE`:

``` r

itemInfoPlot(mod, facet = TRUE)
```

![](customizing-plots_files/figure-html/unnamed-chunk-4-1.png)

**Titles.** Each function has a `title` argument. Use `title = NULL` to
remove the title, for example if the figure gets a caption in your
manuscript:

``` r

conRelPlot(mod, title = NULL)
```

![](customizing-plots_files/figure-html/unnamed-chunk-5-1.png)

**Colors and shapes.** Functions that draw a single line or one set of
points take `color` (and partly `shape` and `size`). For polytomous
items,
[`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md)
takes one color per threshold via `colors`:

``` r

itemDist(mod_grm, colors = c("#9ecae1", "#4292c6", "#084594"), size = 3)
```

![](customizing-plots_files/figure-html/unnamed-chunk-6-1.png)

## Adding ggplot2 layers

Anything else can be changed by adding to the returned plot with `+`.

**Labels:**

``` r

scaleCharPlot(mod) +
  labs(title = "From ability to test score",
       subtitle = "LSAT, 5 items",
       y = "Expected number of correct responses")
```

![](customizing-plots_files/figure-html/unnamed-chunk-7-1.png)

**Reference lines and annotations:**

``` r

conRelPlot(mod) +
  geom_hline(yintercept = .70, linetype = "dashed") +
  annotate("text", x = 4, y = .72, label = "Benchmark: .70", hjust = 1, size = 3.5)
```

![](customizing-plots_files/figure-html/unnamed-chunk-8-1.png)

**Color scales.** Plots that distinguish items or categories by color
come with a color scale. Adding another scale replaces it (`ggplot2`
prints a message that says so):

``` r

tracePlot(mod_grm) +
  scale_color_viridis_d(end = .9)
```

![](customizing-plots_files/figure-html/unnamed-chunk-9-1.png)

**Axes and zoom.** Use
[`coord_cartesian()`](https://ggplot2.tidyverse.org/reference/coord_cartesian.html)
to zoom into a region without dropping data:

``` r

tracePlot(mod, facet = FALSE) +
  coord_cartesian(xlim = c(-3, 1))
```

![](customizing-plots_files/figure-html/unnamed-chunk-10-1.png)

**Facets.** The layout of the panels can be changed by replacing the
facets. In
[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
and
[`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md),
the faceting variable is called `item`:

``` r

tracePlot(mod) +
  facet_wrap(~item, nrow = 1)
```

![](customizing-plots_files/figure-html/unnamed-chunk-11-1.png)

## Themes

All plots use
[`theme_ggmirt()`](https://masurp.github.io/ggmirt/reference/theme_ggmirt.md).
Its base font size and font family can be changed, and it can be
combined with further
[`theme()`](https://ggplot2.tidyverse.org/reference/theme.html)
settings:

``` r

testInfoPlot(mod) +
  theme_ggmirt(base_size = 14) +
  theme(strip.text = element_text(face = "italic"))
```

![](customizing-plots_files/figure-html/unnamed-chunk-12-1.png)

Any other complete theme replaces it:

``` r

itemInfoPlot(mod) +
  theme_bw() +
  theme(legend.position = "bottom")
```

![](customizing-plots_files/figure-html/unnamed-chunk-13-1.png)

[`theme_ggmirt()`](https://masurp.github.io/ggmirt/reference/theme_ggmirt.md)
can also be added to your own plots, so that they match the others:

``` r

ggplot(data.frame(score = rowSums(data)), aes(score)) +
  geom_bar() +
  labs(title = "Distribution of sum scores", x = "Sum score", y = "Persons") +
  theme_ggmirt()
```

![](customizing-plots_files/figure-html/unnamed-chunk-14-1.png)

## Composite plots

[`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
and
[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md)
consist of several plots and return a plot grid, not a single `ggplot`.
Layers cannot be added to them with `+`.
[`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
has arguments for the most common adjustments, including a `theme` that
is applied to both panels:

``` r

itempersonMap(mod, theme = theme_bw(), color = "steelblue", density = TRUE)
```

![](customizing-plots_files/figure-html/unnamed-chunk-15-1.png)

For anything beyond that, build the figure from its parts, which gives
you full control over each panel:

``` r

top <- personDist(mod, title = "Persons") +
  theme(axis.title.x = element_blank())
bottom <- itemDist(mod, title = "Items")

cowplot::plot_grid(top, bottom, ncol = 1, align = "v", rel_heights = c(1, 1.3))
```

![](customizing-plots_files/figure-html/unnamed-chunk-16-1.png)

The same approach works for any combination of plots, for example a
figure with labelled panels for a manuscript. The panel labels are
placed in the top left corner, where the plot titles are. Adding some
space above each plot keeps the two apart:

``` r

space_for_label <- theme(plot.margin = margin(t = 25, r = 10, b = 5, l = 10))

panel_a <- tracePlot(mod, facet = FALSE, legend = FALSE,
                     title = "Item characteristic curves") + space_for_label
panel_b <- itemInfoPlot(mod, legend = FALSE,
                        title = "Item information curves") + space_for_label

cowplot::plot_grid(panel_a, panel_b, labels = c("A", "B"))
```

![](customizing-plots_files/figure-html/unnamed-chunk-17-1.png)

`cowplot` is installed along with `ggmirt`. The `patchwork` package is
an alternative.

## Using the data behind a plot

The values that the plots show are available as tidy data frames, so you
can build a different plot from the same numbers.
[`itemInfoData()`](https://masurp.github.io/ggmirt/reference/model-data.md)
returns what
[`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md)
draws:

``` r

info <- itemInfoData(mod)
head(info)
#>     item theta       info
#> 1 Item.1 -4.00 0.09518534
#> 2 Item.1 -3.99 0.09592165
#> 3 Item.1 -3.98 0.09666180
#> 4 Item.1 -3.97 0.09740577
#> 5 Item.1 -3.96 0.09815356
#> 6 Item.1 -3.95 0.09890515
```

``` r

ggplot(info, aes(theta, info, fill = item)) +
  geom_area() +
  labs(title = "How the items add up to the test information",
       x = expression(theta), y = "Information", fill = "Item") +
  theme_ggmirt()
```

![](customizing-plots_files/figure-html/unnamed-chunk-19-1.png)

There is one such function for each kind of plot:

| Function | Returns | Plotted by |
|:---|:---|:---|
| [`traceData()`](https://masurp.github.io/ggmirt/reference/model-data.md) | Probability of each response category | [`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md) |
| [`itemInfoData()`](https://masurp.github.io/ggmirt/reference/model-data.md) | Item information | [`itemInfoPlot()`](https://masurp.github.io/ggmirt/reference/itemInfoPlot.md) |
| [`itemScoreData()`](https://masurp.github.io/ggmirt/reference/model-data.md) | Expected item score | [`itemScorePlot()`](https://masurp.github.io/ggmirt/reference/itemScorePlot.md) |
| [`testCurveData()`](https://masurp.github.io/ggmirt/reference/model-data.md) | Test information, standard error, reliability and expected sum score | [`testInfoPlot()`](https://masurp.github.io/ggmirt/reference/testInfoPlot.md), [`conRelPlot()`](https://masurp.github.io/ggmirt/reference/conRelPlot.md), [`scaleCharPlot()`](https://masurp.github.io/ggmirt/reference/scaleCharPlot.md) |
| [`itemParData()`](https://masurp.github.io/ggmirt/reference/model-data.md) | Item parameters, one row per parameter | [`itemDist()`](https://masurp.github.io/ggmirt/reference/itemDist.md) |

By default, the curves are computed on a fine grid over `theta_range`.
With `theta`, you get the values at the points you are interested in,
for example for a table in a report:

``` r

precision <- testCurveData(mod, what = c("se", "reliability"), theta = c(-2, -1, 0, 1, 2))
knitr::kable(precision, digits = 2)
```

| curve       | theta | value |
|:------------|------:|------:|
| se          |    -2 |  0.96 |
| se          |    -1 |  0.83 |
| se          |     0 |  1.04 |
| se          |     1 |  1.58 |
| se          |     2 |  2.43 |
| reliability |    -2 |  0.52 |
| reliability |    -1 |  0.59 |
| reliability |     0 |  0.48 |
| reliability |     1 |  0.29 |
| reliability |     2 |  0.14 |

All of these functions take `ci = TRUE` to add confidence limits, if the
model was fitted with `SE = TRUE`. For multiple-group models, they add a
column `group`.
[`itemParTable()`](https://masurp.github.io/ggmirt/reference/itemParTable.md)
returns the item parameters in a wider format, with one row per item and
the item fit (see
[`?itemParTable`](https://masurp.github.io/ggmirt/reference/itemParTable.md)).

## Exporting

Use [`ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html) to
save a plot. Specifying the size in physical units makes the text size
predictable in the manuscript:

``` r

p <- tracePlot(mod)

# Vector format, e.g. for journals
ggsave("trace-plot.pdf", p, width = 16, height = 10, units = "cm")

# Raster format with a resolution suited for print
ggsave("trace-plot.png", p, width = 16, height = 10, units = "cm", dpi = 300)
```

[`ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html) also
works for the plot grids returned by
[`itempersonMap()`](https://masurp.github.io/ggmirt/reference/itempersonMap.md)
and
[`summaryPlot()`](https://masurp.github.io/ggmirt/reference/summaryPlot.md).
