# Plot Design Search Results (Pareto Frontier, Empirical Power Curve, Null Bias)

Plot Design Search Results (Pareto Frontier, Empirical Power Curve, Null
Bias)

## Usage

``` r
# S3 method for class 'sd_result'
plot(x, type = c("frontier", "power", "screening"), design_id = 1L, ...)
```

## Arguments

- x:

  A `"sd_result"` object from
  [`search_designs()`](https://sunbjt.github.io/synthdesign/reference/search_designs.md).

- type:

  Character plot type: `"frontier"` (budget vs. MDE Pareto trade-off),
  `"power"` (empirical power curve across effect sizes), or
  `"screening"` (Level 2 placebo RMSE vs. null relative bias).

- design_id:

  Integer design ID to highlight for `type = "power"`.

- ...:

  Unused.

## Value

A `ggplot2` object.
