# Plotting item characteristic surfaces

Takes a fitted multidimensional mirt model and plots item characteristic
surfaces: the probability of a response as a function of two latent
dimensions. It is the counterpart of
[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
for models with more than one dimension. The surface is drawn in
perspective with ggplot2 alone, so the result is an ordinary ggplot.

## Usage

``` r
itemSurfacePlot(
  model,
  items = NULL,
  theta_range = c(-4, 4),
  title = "Item Characteristic Surfaces",
  dims = c(1, 2),
  fixed = 0,
  azimuth = 35,
  elevation = 25,
  resolution = 20
)
```

## Arguments

- model:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html),
  with at least two latent dimensions.

- items:

  items to plot, as indices or names. Defaults to all items. Each item
  gets its own panel.

- theta_range:

  numeric vector of length 2 giving the range of both theta axes.

- title:

  title for the plot.

- dims:

  the two latent dimensions to plot, as indices. The first is drawn as
  \\\theta_1\\'s axis, the second as \\\theta_2\\'s.

- fixed:

  value at which all dimensions not in `dims` are held.

- azimuth:

  angle in degrees by which the surface is rotated around its vertical
  axis. Change it if the surface hides its own slope.

- elevation:

  angle in degrees from which the surface is viewed, between 0 (from the
  side) and 90 (from above).

- resolution:

  number of mesh cells along each theta axis.

## Value

a ggplot object. Its data hold the four corners of every mesh cell, with
their coordinates on the latent dimensions (`theta1`, `theta2`), the
probability (`prob`) and the position on the page (`x`, `y`).

## Details

For dichotomous items, the surface shows the probability of a correct
(highest-category) response. For polytomous items, there is one surface
per response category, each in its own panel.

The surfaces are drawn from the model's parameters as returned by
[`coef()`](https://rdrr.io/r/stats/coef.html). For exploratory models
these are the unrotated parameters, not the rotated loadings that
[`summary()`](https://rdrr.io/r/base/summary.html) reports.

A surface can show two dimensions only. For models with more than two,
the dimensions to plot are chosen with `dims` and all others are held
constant at `fixed`.

## How to read this plot

The height and the color of the surface both show the probability of the
response. The surface rises along each dimension the item depends on. If
it rises along one axis only, the item measures that dimension alone. If
it rises along both, a low value on one dimension can be offset by a
high value on the other. The steeper the rise along an axis, the better
the item discriminates on that dimension.

## See also

[`tracePlot()`](https://masurp.github.io/ggmirt/reference/tracePlot.md)
for unidimensional models.

## Examples

``` r
library(mirt)
library(ggmirt)

data <- sim_irt(500, 8, seed = 3)
mod <- mirt(data, 2, verbose = FALSE)
#> Warning: EM cycles terminated after 500 iterations.
# These items fall along the first dimension. Seen from the default angle
# (azimuth = 35), such a surface hides its own slope, so it is turned.
itemSurfacePlot(mod, items = 1:2, azimuth = 215)


# A single item from higher up
itemSurfacePlot(mod, items = 1, azimuth = 215, elevation = 45)

```
