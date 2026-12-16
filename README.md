
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ggmirt <img src="man/figures/logo.png" align="right" width="135" alt="ggmirt logo" />

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://www.tidyverse.org/lifecycle/#experimental)
<!-- badges: end -->

`ggmirt` extends the [`mirt`](https://github.com/philchalmers/mirt)
package (Multidimensional item response theory; Chalmers, 2012) with
publication-ready plots for item response theory analyses. The `mirt`
package already offers several plots (e.g., item plots, trace plots),
but it does not employ `ggplot2`, which provides more flexibility and
customizability. The functions in `ggmirt` recreate these plots with
`ggplot2`, so they can be combined, extended and styled with the usual
`ggplot2` grammar.

### Installation

`ggmirt` is not yet on CRAN, but can be installed from GitHub:

``` r
# install.packages("devtools")
devtools::install_github("masurp/ggmirt")
```

### Usage

``` r
# Load packages
library(mirt)
library(ggmirt)

# Simulate some data
data <- sim_irt(500, 8, seed = 123)

# Run IRT model with mirt (SE = TRUE is needed for confidence intervals)
mod <- mirt(data, 1, itemtype = "2PL", SE = TRUE, verbose = FALSE)

# Plot a summary of the model
summaryPlot(mod, ci = TRUE)
```

<img src="man/figures/README-unnamed-chunk-2-1.png" alt="Summary plot of an IRT model: item-person map, test information, scale characteristic curve and conditional reliability, all with confidence intervals" width="100%" />

`summaryPlot()` combines the most important plots in one figure. Each of
them is also available on its own, along with plots for item and person
fit, local dependence, and the comparison of groups (differential item
functioning). See the
[reference](https://masurp.github.io/ggmirt/reference/index.html) for
all functions.

Single plots are `ggplot` objects, so they can be modified with the
usual `ggplot2` functions. The package style is available as
`theme_ggmirt()` for your own plots.

### Where to go next

- [Getting
  started](https://masurp.github.io/ggmirt/articles/ggmirt.html): the
  workflow from fitting a model to every plot in the package
- [Articles](https://masurp.github.io/ggmirt/articles/index.html):
  tutorials for dichotomous, polytomous, multidimensional and
  multiple-group models, for [checking a
  model](https://masurp.github.io/ggmirt/articles/checking-models.html)
  and for building parallel tests, guides on reading and customizing the
  plots and on the methods behind them, and an
  [FAQ](https://masurp.github.io/ggmirt/articles/faq.html)
- [Reference](https://masurp.github.io/ggmirt/reference/index.html): all
  functions with their arguments
- [Changelog](https://masurp.github.io/ggmirt/news/index.html): what
  changed between versions

### How to cite this package

``` r
citation("ggmirt")
#> To cite ggmirt in publications use:
#> 
#>   Masur P (2026). _ggmirt: Plotting functions to extend 'mirt' for IRT
#>   analyses_. R package version 0.2.0.9000,
#>   <https://masurp.github.io/ggmirt/>.
#> 
#> A BibTeX entry for LaTeX users is
#> 
#>   @Manual{,
#>     title = {ggmirt: Plotting functions to extend 'mirt' for IRT analyses},
#>     author = {Philipp K. Masur},
#>     year = {2026},
#>     note = {R package version 0.2.0.9000},
#>     url = {https://masurp.github.io/ggmirt/},
#>   }
#> 
#> ggmirt only plots models that were fitted with mirt. Please also cite
#> mirt, see citation("mirt").
```

### References

Chalmers, R. P. (2012). mirt: A multidimensional item response theory
package for the R environment. *Journal of Statistical Software, 48*(6),
1–29. <https://doi.org/10.18637/jss.v048.i06>
