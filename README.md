
<!-- README.md is generated from README.Rmd. Please edit that file -->

<div style="padding-top:1em; padding-bottom: 0.5em;">

<img src="man/figures/logo.png" width = 135 align="right" alt="ggmirt logo" />

</div>

# ggmirt

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://www.tidyverse.org/lifecycle/#experimental)
[![CRAN
status](https://www.r-pkg.org/badges/version/ggmirt)](https://CRAN.R-project.org/package=ggmirt)
<!-- badges: end -->

`ggmirt` extends the [`mirt`](https://github.com/philchalmers/mirt)
package (Multidimensional item response theory; Chalmers, 2021) with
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

# Run IRT model with mirt
mod <- mirt(data, 1, itemtype = "2PL", verbose = FALSE)

# Plot item-person map
itempersonMap(mod)
```

<img src="man/figures/README-unnamed-chunk-2-1.png" alt="" width="100%" />

All plots are `ggplot` objects, so they can be modified with the usual
`ggplot2` functions. The package style is available as `theme_ggmirt()`
for your own plots.

### Where to go next

- [Getting
  started](https://masurp.github.io/ggmirt/articles/getting-started.html):
  a guided tour of the fitting workflow and all plotting functions
- [Articles](https://masurp.github.io/ggmirt/articles/index.html):
  tutorials for fitting and visualizing dichotomous, polytomous and
  multidimensional models, and for building parallel tests
- [Reference](https://masurp.github.io/ggmirt/reference/index.html): all
  functions with their arguments
- [Changelog](https://masurp.github.io/ggmirt/news/index.html): version
  history

### How to cite this package

``` r
citation("ggmirt")
#> To cite package 'ggmirt' in publications use:
#> 
#>   Masur P (????). _ggmirt: Plotting functions to extend "mirt" for IRT
#>   analyses_. R package version 0.2.0.
#> 
#> A BibTeX entry for LaTeX users is
#> 
#>   @Manual{,
#>     title = {ggmirt: Plotting functions to extend "mirt" for IRT analyses},
#>     author = {Philipp K. Masur},
#>     note = {R package version 0.2.0},
#>   }
```
