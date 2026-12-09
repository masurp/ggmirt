# The ggmirt plot theme

The theme used by all plots in ggmirt: a minimal theme with hairline
major gridlines, grey axis text, bold left-aligned titles, and the
legend on top. Add it to your own plots to match ggmirt's style, or
override parts of it with
[`ggplot2::theme()`](https://ggplot2.tidyverse.org/reference/theme.html).

## Usage

``` r
theme_ggmirt(base_size = 11, base_family = "")
```

## Arguments

- base_size:

  base font size, in points.

- base_family:

  base font family.

## Value

a ggplot2 theme.

## Examples

``` r
library(ggplot2)
#> Warning: package ‘ggplot2’ was built under R version 4.4.3

ggplot(mtcars, aes(wt, mpg)) +
  geom_point() +
  theme_ggmirt()

```
