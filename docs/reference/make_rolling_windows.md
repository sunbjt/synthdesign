# Build Rolling Historical Windows Inside a Panel

Build Rolling Historical Windows Inside a Panel

## Usage

``` r
make_rolling_windows(
  n_times,
  train_days,
  test_days,
  n_windows = 4L,
  window_mode = c("weekly", "non_overlapping", "even")
)
```

## Arguments

- n_times:

  Total periods in panel.

- train_days:

  Number of pre-treatment periods per window.

- test_days:

  Number of post-treatment periods per window.

- n_windows:

  Desired number of rolling windows.

- window_mode:

  Window placement strategy:

  - `"weekly"` (default): steps backward from the latest window in
    multiples of 7 periods (preserving day-of-week alignment when
    `max_start >= 7`).

  - `"non_overlapping"`: steps backward by `test_days` so test periods
    never overlap (number of returned windows is capped by available
    history).

  - `"even"`: evenly spaces `n_windows` across `[1, max_start]`.

## Value

A data.frame with columns `window_id`, `t_start`, `t_post`, `t_end`.
