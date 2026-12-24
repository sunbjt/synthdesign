# Add Operational & Business Constraints to an Experiment Design Specification

Attaches hard operational constraints (treated count, volume share,
budget cap, stratification balance, spatial spillover buffer, forced
inclusion / exclusion lists, and staggered rollout cohort sizes) to a
`"sd_spec"`.

## Usage

``` r
add_constraints(
  spec,
  n_treated = NULL,
  treated_share = NULL,
  max_budget = NULL,
  stratify_by = NULL,
  stratify_tol = 0.1,
  spillover_dist = NULL,
  buffer_km = 0,
  forced_in = NULL,
  forced_out = NULL,
  cohorts = NULL,
  min_clean_donors = 4L
)
```

## Arguments

- spec:

  A `"sd_spec"` object from
  [`design_spec()`](https://sunbjt.github.io/synthdesign/reference/design_spec.md).

- n_treated:

  Integer or length-2 integer vector `c(min, max)` specifying the
  allowed number of treated units (or clusters when
  `cluster_assign = TRUE`).

- treated_share:

  Optional length-2 numeric vector `c(min, max)` in `(0, 1)` bounding
  the treated arm's share of total baseline outcome volume.

- max_budget:

  Optional numeric scalar capping total treated unit budget.

- stratify_by:

  Optional character vector of stratification columns present in
  `panel$unit_meta`.

- stratify_tol:

  Numeric tolerance in `(0, 0.5)` for stratum proportion deviation
  relative to the overall pool. Defaults to `0.10`.

- spillover_dist:

  Optional symmetric distance matrix (with unit IDs as
  rownames/colnames) or long data.frame `(unit_1, unit_2, dist_km)`.

- buffer_km:

  Numeric scalar `>= 0`. Control units within `buffer_km` of any treated
  unit are excluded from the donor pool during estimation to prevent
  spatial spillover contamination.

- forced_in:

  Character vector of unit IDs (or cluster IDs) forced into treatment.

- forced_out:

  Character vector of unit IDs (or cluster IDs) forced to stay
  untreated.

- cohorts:

  Optional integer vector specifying staggered rollout wave sizes (e.g.
  `c(5, 5)` for two waves of 5 units each). Total `sum(cohorts)` must
  lie within `n_treated` if both are supplied.

- min_clean_donors:

  Minimum number of uncontaminated donor units required after buffer
  isolation. Defaults to `4L`.

## Value

Updated `"sd_spec"` object.
