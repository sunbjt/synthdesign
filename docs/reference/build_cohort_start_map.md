# Assign Staggered Cohort Start Offsets (Unit-Level or Cluster-Level)

When `cluster_assign = TRUE`, cohorts count clusters and every unit in a
cluster shares the same rollout wave. Otherwise cohorts count units
directly. Groups are ordered by baseline volume so waves remain
volume-balanced.

## Usage

``` r
build_cohort_start_map(
  cand,
  unit_meta,
  cohorts,
  t_post,
  test_days,
  cluster_assign = FALSE
)
```
