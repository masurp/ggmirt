# Comparing test information curves of parallel tests

Takes two fitted mirt models and draws their test information curves on
top of each other. This can be helpful for finding parallel tests.

## Usage

``` r
testInfoCompare(
  model1,
  model2,
  theta_range = c(-4, 4),
  title = "Parallel Tests",
  subtitle = "Test Information Curves",
  labels = NULL
)
```

## Arguments

- model1:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html).

- model2:

  an object of class `SingleGroupClass` returned by
  [`mirt()`](https://philchalmers.github.io/mirt/reference/mirt.html).

- theta_range:

  numeric vector of length 2 giving the x-axis range.

- title:

  title for the plot.

- subtitle:

  subtitle for the plot.

- labels:

  character vector of length 2 naming the two models in the legend.
  Defaults to the expressions passed as `model1` and `model2`.

## Value

a ggplot object.

## Examples

``` r
library(mirt)
library(ggmirt)

data <- expand.table(LSAT7)
mod1 <- mirt(data, 1, verbose = FALSE)
mod2 <- mirt(data[, 1:4], 1, verbose = FALSE)
testInfoCompare(mod1, mod2)

testInfoCompare(mod1, mod2, labels = c("All items", "Items 1-4"))

```
