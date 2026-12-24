# Prepare and Validate a Balanced Panel for Pre-Experiment Design

Standardizes panel columns, filters out non-like-for-like (LFL) units
with excessive inactive/zero days (prior to any cluster aggregation so
newly opened or closed stores do not distort cluster totals), optionally
excludes anomalous dates (e.g. major holidays), and preserves unit
metadata (budget, strata, cluster mapping).

## Usage

``` r
prep_panel(
  data,
  unit,
  time,
  outcome,
  cluster = NULL,
  budget_col = NULL,
  stratify_cols = NULL,
  exclude_dates = NULL,
  min_active_rate = 0.95,
  aggregate_to_cluster = FALSE
)
```

## Arguments

- data:

  A data.frame or data.table in long format (one row per unit x time).

- unit:

  Character name of the cross-sectional unit ID column (e.g.
  `"store_id"`).

- time:

  Character name of the time column (Date, POSIXct, or integer/numeric).

- outcome:

  Character name of the numeric KPI column (e.g. `"gmv"`).

- cluster:

  Optional character name of a higher-level cluster column (e.g.
  `"city_id"`). Used when cluster-level assignment or reporting is
  desired.

- budget_col:

  Optional character name of a numeric unit-level cost column (if
  time-varying, averaged per unit over the pre-period; if static, taken
  per unit).

- stratify_cols:

  Optional character vector of categorical metadata columns (e.g.
  `c("city_tier", "store_type")`).

- exclude_dates:

  Optional vector of dates/time values to exclude from the historical
  baseline (e.g. major one-off promotions).

- min_active_rate:

  Numeric in `[0, 1]`. Minimum fraction of non-missing, strictly
  positive (`> 0`) outcome periods required for a unit to be kept as a
  valid LFL unit. Defaults to `0.95`.

- aggregate_to_cluster:

  Logical. If `TRUE` and `cluster` is provided, aggregates surviving LFL
  units to the cluster level (`sum`). Defaults to `FALSE`.

## Value

An object of class `"sd_panel"`.
