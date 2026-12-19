# Helper function to simulate IRT data

Function to simulate data that can be used to fit IRT models.

## Usage

``` r
sim_irt(
  n.obs = 100,
  n.items = 10,
  discrimination = 0,
  seed = NULL,
  cut = "random"
)
```

## Arguments

- n.obs:

  Number of observations that should be included in the data set

- n.items:

  Number of items that should be simulated

- discrimination:

  Standard deviation on the log scale

- seed:

  Seed for the random number generation process

- cut:

  Either "random" for a randomized transformation of the model
  probability matrix into the model 0-1 matrix or an integer value
  between 0 and 1.

## Value

A tibble with `n.obs` rows and one column of simulated 0/1 responses per
item (`V1`, `V2`, ...).

## Examples

``` r
library(ggmirt)

sim_irt(n.obs = 200, n.items = 10)
#> # A tibble: 200 x 10
#>       V1    V2    V3    V4    V5    V6    V7    V8    V9   V10
#>    <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
#>  1     0     0     1     0     1     1     1     0     0     0
#>  2     1     1     1     0     1     1     1     1     0     1
#>  3     1     0     1     0     1     1     1     1     0     1
#>  4     1     0     0     0     0     1     1     0     0     0
#>  5     1     0     1     0     1     1     1     1     1     1
#>  6     0     1     1     1     1     0     1     1     0     1
#>  7     0     1     0     0     1     0     1     0     0     0
#>  8     1     0     1     0     0     1     1     1     0     0
#>  9     0     1     1     0     0     1     0     1     0     0
#> 10     1     0     1     0     1     1     1     1     0     1
#> # i 190 more rows
```
