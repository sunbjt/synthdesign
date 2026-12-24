# Build a Long Panel Data Frame Ready for `coresynth::scm_fit`

Build a Long Panel Data Frame Ready for
[`coresynth::scm_fit`](https://rdrr.io/pkg/coresynth/man/scm_fit.html)

## Usage

``` r
build_coresynth_df(
  dt,
  treated_units,
  clean_donors,
  t_start,
  t_post,
  t_end,
  lift = 0,
  cohort_starts = NULL
)
```
