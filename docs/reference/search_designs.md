# Search Optimal Business-Constrained Experiment Designs via `coresynth`

Executes the 3-stage funnel:

1.  **MILP Feasibility & Balance (`highs`)**: generates diverse
    candidate assignments satisfying all hard business constraints
    (counts, share, budget, stratification, spillover buffer, forced
    lists).

2.  **Fast Rolling Screening (`coresynth`)**: scores candidates across
    multiple historical placebo windows to eliminate high-bias
    configurations.

3.  **Exact Empirical Power & MDE (`coresynth` + inference)**: injects
    target effect sizes across historical windows and runs `coresynth`
    inference (`sdid_inference`, `gsc_inference`, or
    `conformal_inference`) to compute empirical power curves and MDE.

## Usage

``` r
search_designs(
  spec,
  method = c("sdid", "gsc", "scm", "mc"),
  inf_method = "placebo",
  target_effects = c(0.03, 0.05, 0.08, 0.12),
  alpha = 0.05,
  target_power = 0.8,
  n_candidates = 30L,
  top_k = 6L,
  n_windows = 4L,
  window_mode = c("weekly", "non_overlapping", "even"),
  n_boot = 80L,
  workers = 1L,
  seed = 42L
)
```

## Arguments

- spec:

  A `"sd_spec"` object from
  [`design_spec()`](https://sunbjt.github.io/synthdesign/reference/design_spec.md)
  and
  [`add_constraints()`](https://sunbjt.github.io/synthdesign/reference/add_constraints.md).

- method:

  Character estimator backend passed to
  [`coresynth::scm_fit()`](https://rdrr.io/pkg/coresynth/man/scm_fit.html):
  one of `"sdid"` (default, ideal for multi-unit / staggered), `"gsc"`,
  `"scm"`, or `"mc"`.

- inf_method:

  Inference method for `coresynth`: `"placebo"`, `"bootstrap"`,
  `"jackknife"`, or `"conformal"` (for `"scm"` / `"mc"`).

- target_effects:

  Numeric vector of relative effect sizes to simulate (e.g.
  `c(0.03, 0.05, 0.08, 0.12)`).

- alpha:

  Two-sided significance level. Defaults to `0.05`.

- target_power:

  Target statistical power (e.g. `0.80`) used to compute MDE.

- n_candidates:

  Number of diverse MILP candidates to generate in Stage 1.

- top_k:

  Number of top candidates promoted from Stage 2 to Stage 3.

- n_windows:

  Number of rolling historical windows to evaluate (recommended
  `8L`-`12L` for smoother empirical power resolution when history
  allows).

- window_mode:

  Rolling window placement strategy: `"weekly"` (default, steps backward
  in 7-day multiples to preserve day-of-week alignment),
  `"non_overlapping"` (back-to-back non-overlapping test periods), or
  `"even"`.

- n_boot:

  Number of bootstrap/placebo draws passed to `coresynth` inference.

- workers:

  Number of parallel workers (`1L` runs sequentially).

- seed:

  Random seed for reproducibility.

## Value

An object of class `"sd_result"`.
