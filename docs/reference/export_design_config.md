# Freeze and Export a Selected Design Configuration

Saves an immutable JSON specification containing the exact treated
units, buffer-excluded donors, clean donors, staggered cohort wave
assignments, and pre-registered estimator settings to prevent post-hoc
p-hacking.

## Usage

``` r
export_design_config(result, design_id = 1L, file = NULL)
```

## Arguments

- result:

  A `"sd_result"` object from
  [`search_designs()`](https://sunbjt.github.io/synthdesign/reference/search_designs.md).

- design_id:

  Integer ID of the selected design row in `result$summary_table`.

- file:

  Optional file path ending in `.json` to write the frozen config.

## Value

A list of class `"sd_frozen_config"`.
