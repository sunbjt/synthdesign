# Extract Pre- and Post-Period RMSE Safely Across All `coresynth` Estimators

Handles 1D `gap` (`scm`, `sdid`), 2D matrix `gap` (`gsc`, `mc` with
multiple treated units), and `cohort_fits` for staggered `sdid`.

## Usage

``` r
extract_gap_rmses(fit, est)
```
