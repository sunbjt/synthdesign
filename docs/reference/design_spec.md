# Initialize an Experiment Design Specification

Configures the pre-treatment training length, test window length, and
assignment granularity (unit-level vs. cluster-level) on top of a
`sd_panel`.

## Usage

``` r
design_spec(panel, train_days = 60L, test_days = 14L, cluster_assign = FALSE)
```

## Arguments

- panel:

  A `"sd_panel"` object produced by
  [`prep_panel()`](https://sunbjt.github.io/synthdesign/reference/prep_panel.md).

- train_days:

  Integer number of pre-treatment periods per evaluation window.

- test_days:

  Integer number of post-treatment (test) periods per window.

- cluster_assign:

  Logical. If `TRUE`, assignment is made at the cluster level (all units
  in the same cluster enter treatment or control together). Defaults to
  `FALSE`.

## Value

An object of class `"sd_spec"`.
