# Generate Feasible, Pre-Trend-Balanced Candidate Designs via MILP (HiGHS)

Stage 1 of the 3-stage funnel. Encodes all hard operational constraints
(unit/cluster counts, volume share, budget cap, stratification balance,
spatial spillover isolation, and forced lists) into a Mixed-Integer
Linear Program solved with
[`highs::highs_solve()`](https://rdrr.io/pkg/highs/man/highs_solve.html),
minimizing L1 imbalance on top SVD pre-trend factors. Uses iterative
no-good cuts and count/budget sweeps to generate diverse feasible
candidates across the Pareto space.

## Usage

``` r
generate_milp_candidates(spec, n_candidates = 40L, n_svd = 4L)
```

## Arguments

- spec:

  A `"sd_spec"` object.

- n_candidates:

  Integer number of diverse candidate designs to generate.

- n_svd:

  Integer number of pre-period SVD factors to balance.

## Value

A list of candidate design lists, each containing `treated_units`,
`excluded_donors`, `clean_donors`, `total_budget`, `treated_share`, and
`surrogate_loss`.
