# Methodology, Rolling Windows & Scaling to Thousands of Stores

## Why Business-Constrained Design Matters

In store- and city-level experiments, the number of cross-sectional
units ($`N \approx 20\text{–}300`$) is too small for naive randomization
to guarantee covariate and trend balance. At the same time, real
deployments face hard operational boundaries: budget caps, stratum
quotas, flagship exclusions, and spatial spillover between nearby
stores.

`synthdesign` pairs two complementary layers:

1.  **Pre-trend & Operational Feasibility (HiGHS MILP)** Standardizes
    historical trajectories, extracts top SVD factors plus baseline
    scale, and solves an L1-linearized Mixed-Integer Linear Program over
    binary assignment variables $`x_i \in \{0,1\}`$ and spillover buffer
    indicators $`z_u \in \{0,1\}`$. Iterative no-good cuts, size sweeps,
    and budget penalty schedules generate diverse feasible candidates
    across the budget-precision space.
2.  **Empirical Screening & Power Calibration (`coresynth`)** Evaluates
    feasible candidates across historical rolling windows using
    [`coresynth::scm_fit()`](https://rdrr.io/pkg/coresynth/man/scm_fit.html)
    (`SDID`, `GSC`, `SCM`, or `MC`)—first as fast point-estimate placebo
    screening (Level 2), then with injected effects and full inference
    (`sdid_inference`, `gsc_inference`, `conformal_inference`) to
    compute empirical power curves and smooth SE-based `mde_se` (Level
    3).

------------------------------------------------------------------------

## Rolling Window Modes (`window_mode`)

[`search_designs()`](https://sunbjt.github.io/synthdesign/reference/search_designs.md)
supports three window placement modes to match your historical span:

- **`"weekly"` (default)**: Steps backward from the latest available
  window in multiples of 7 days, ensuring every pseudo-test window
  starts on the same day of the week to preserve weekly retail
  seasonality.
- **`"non_overlapping"`**: Steps backward by `test_days`, guaranteeing
  completely disjoint pseudo-test windows when long history (e.g.,
  150–180+ days) is available.
- **`"even"`**: Uniformly spaces `n_windows` across the available
  history.

------------------------------------------------------------------------

## Scaling Limits & Best Practices for 1,000+ Stores

- **Sweet Spot (`20 – 300` units)**: Direct store-level MILP +
  `coresynth` runs in seconds to under a minute.
- **Large Chains (`1,000 – 5,000` stores)**:
  1.  **Aggregate to Districts/Cities (`aggregate_to_cluster = TRUE`)**:
      [`prep_panel()`](https://sunbjt.github.io/synthdesign/reference/prep_panel.md)
      automatically filters out non-LFL openings/closures at the store
      level *before* summing into 100–250 clusters, reducing spillover
      and cutting runtime by \>50x.
  2.  **Parallel Level 3 Evaluation**: Set `workers = 4L` or `8L` in
      [`search_designs()`](https://sunbjt.github.io/synthdesign/reference/search_designs.md).
  3.  **Two-Pass Precision Tuning**: Screen broadly with `n_boot = 30L`,
      then refine final 1–2 candidates with `n_windows = 8L–12L` and
      `n_boot = 150L–200L`.
  4.  **Donor Pool Top-K Pre-Pruning**: For strict single-store
      selection in 3,000+ store networks, pre-filter the donor pool to
      the top 150–200 most correlated peers before passing to the QP
      solver.
  5.  **Decision Discipline**: Never pick the lowest-MDE design blindly
      if `null_false_pos_rate > 0`; prefer designs with zero historical
      placebo false positives and verify post-test results with
      [`analyze_experiment()`](https://sunbjt.github.io/synthdesign/reference/analyze_experiment.md)’s
      built-in backdating check.
