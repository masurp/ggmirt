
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

This package extends the great R-package
[`mirt`](https://github.com/philchalmers/mirt) (Multidimensional item
response theory; Chalmers, 2021) with functions for creating
publication-ready and customizable figures. Although the `mirt`-packages
already includes possibilities to plot various aspects relevant to
understanding IRT analyses (e.g., item plots, trace-plots, etc.), it
does not employ `ggplot2`, which provides more flexibility and
customizability. This package provides some functions to recreate such
plots with ggplot2.

If you want to learn how to use `mirt` in combination with `ggmirt` to
run various IRT analyses, please check out the following tutorials:

- [Item Response Theory I: 3PL, 2PL, & 1PL (Rasch)
  models](https://github.com/ccs-amsterdam/r-course-material/blob/master/tutorials/R_test-theory_3_irt.md)
- [Item Response Theory II: Graded response
  models](https://github.com/ccs-amsterdam/r-course-material/blob/master/tutorials/R_test-theory_3_irt_graded.md)

**Please note:** This package is still under development. It is
currently rather a place where I dump some functions that I use often,
but I have not fully tested them under different scenarios and with
different type of models. If you are interested in contributing, feel
free to reach out.

### Installation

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

``` r
# Item characteristic curves
tracePlot(mod)
```

<img src="man/figures/README-unnamed-chunk-3-1.png" alt="" width="100%" />

``` r
# Item information curves
itemInfoPlot(mod)
```

<img src="man/figures/README-unnamed-chunk-4-1.png" alt="" width="100%" />

``` r
# Scale characteristic curve
scaleCharPlot(mod)
```

<img src="man/figures/README-unnamed-chunk-5-1.png" alt="" width="100%" />

``` r
# Test information curves
testInfoPlot(mod)
```

<img src="man/figures/README-unnamed-chunk-6-1.png" alt="" width="100%" />

``` r
# Item infit and outfit statistics
itemfitPlot(mod)
```

<img src="man/figures/README-unnamed-chunk-7-1.png" alt="" width="100%" />

``` r
# Person fit statisitcs
personfitPlot(mod)
```

<img src="man/figures/README-unnamed-chunk-8-1.png" alt="" width="100%" />

``` r
# Conditional reliability
conRelPlot(mod)
```

<img src="man/figures/README-unnamed-chunk-9-1.png" alt="" width="100%" />

Next to individual plot functions, there is also a comprehensive
summaryPlot()-function, which provides a lot of information about IRT
models with just a line of code.

``` r
summaryPlot(mod)
```

<img src="man/figures/README-unnamed-chunk-10-1.png" alt="" width="100%" />

All plots are ggplot objects, so they can be modified with the usual
ggplot2 functions. The package style is available as `theme_ggmirt()`
for your own plots.

### Polytomous items

All functions also work for polytomous item types such as graded
response or (generalized) partial credit models, as well as for tests
that mix dichotomous and polytomous items. Item characteristic curves
then show the probability of every response category, and the
item-person map shows every threshold.

``` r
# Graded response model for four 4-point Likert items
mod_grm <- mirt(Science, 1, itemtype = "graded", verbose = FALSE)

tracePlot(mod_grm)
```

<img src="man/figures/README-unnamed-chunk-11-1.png" alt="" width="100%" />

``` r
itempersonMap(mod_grm)
```

<img src="man/figures/README-unnamed-chunk-12-1.png" alt="" width="100%" />

Functions that plot along a single theta axis currently support
unidimensional models only. `personDist()`, `itemfitPlot()` and
`personfitPlot()` also work for multidimensional models.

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
