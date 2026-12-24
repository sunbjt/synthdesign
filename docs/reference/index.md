# Package index

## 

Panel Preparation

Clean like-for-like (LFL) panels, exclude anomalous dates, and aggregate
clusters.

- [`prep_panel()`](https://sunbjt.github.io/synthdesign/reference/prep_panel.md)
  : Prepare and Validate a Balanced Panel for Pre-Experiment Design

## 

Experiment Spec & Business Constraints

Declare training/test horizons, budgets, stratification, spillover
buffers, and staggered waves.

- [`design_spec()`](https://sunbjt.github.io/synthdesign/reference/design_spec.md)
  : Initialize an Experiment Design Specification
- [`add_constraints()`](https://sunbjt.github.io/synthdesign/reference/add_constraints.md)
  : Add Operational & Business Constraints to an Experiment Design
  Specification

## 

Three-Stage Funnel Search & Post-Test Analysis

Run MILP + coresynth search, freeze configurations, and evaluate
completed experiments.

- [`search_designs()`](https://sunbjt.github.io/synthdesign/reference/search_designs.md)
  :

  Search Optimal Business-Constrained Experiment Designs via `coresynth`

- [`export_design_config()`](https://sunbjt.github.io/synthdesign/reference/export_design_config.md)
  : Freeze and Export a Selected Design Configuration

- [`analyze_experiment()`](https://sunbjt.github.io/synthdesign/reference/analyze_experiment.md)
  : Analyze a Completed Experiment Using a Frozen Design Configuration

## 

Visualization & Package Overview

Inspect Pareto frontiers, empirical power curves, and L2 screening
plots.

- [`plot(`*`<sd_result>`*`)`](https://sunbjt.github.io/synthdesign/reference/plot.sd_result.md)
  : Plot Design Search Results (Pareto Frontier, Empirical Power Curve,
  Null Bias)
- [`synthdesign`](https://sunbjt.github.io/synthdesign/reference/synthdesign-package.md)
  [`synthdesign-package`](https://sunbjt.github.io/synthdesign/reference/synthdesign-package.md)
  : synthdesign: Business-Constrained Pre-Experiment Design Powered by
  coresynth

## 

Internal Pipeline Functions

Low-level MILP, rolling-window, and coresynth adapter helpers.

- [`build_cohort_start_map()`](https://sunbjt.github.io/synthdesign/reference/build_cohort_start_map.md)
  : Assign Staggered Cohort Start Offsets (Unit-Level or Cluster-Level)

- [`build_coresynth_df()`](https://sunbjt.github.io/synthdesign/reference/build_coresynth_df.md)
  :

  Build a Long Panel Data Frame Ready for
  [`coresynth::scm_fit`](https://rdrr.io/pkg/coresynth/man/scm_fit.html)

- [`evaluate_candidates_l3()`](https://sunbjt.github.io/synthdesign/reference/evaluate_candidates_l3.md)
  :

  Level 3 Exact Power & MDE Evaluation via `coresynth`

- [`extract_gap_rmses()`](https://sunbjt.github.io/synthdesign/reference/extract_gap_rmses.md)
  :

  Extract Pre- and Post-Period RMSE Safely Across All `coresynth`
  Estimators

- [`generate_milp_candidates()`](https://sunbjt.github.io/synthdesign/reference/generate_milp_candidates.md)
  : Generate Feasible, Pre-Trend-Balanced Candidate Designs via MILP
  (HiGHS)

- [`make_rolling_windows()`](https://sunbjt.github.io/synthdesign/reference/make_rolling_windows.md)
  : Build Rolling Historical Windows Inside a Panel

- [`run_coresynth_eval()`](https://sunbjt.github.io/synthdesign/reference/run_coresynth_eval.md)
  :

  Run
  [`coresynth::scm_fit`](https://rdrr.io/pkg/coresynth/man/scm_fit.html)
  and Optional Inference

- [`screen_candidates_l2()`](https://sunbjt.github.io/synthdesign/reference/screen_candidates_l2.md)
  :

  Level 2 Screening: Fast Rolling-Origin Point Estimates via `coresynth`

- [`synthdesign`](https://sunbjt.github.io/synthdesign/reference/synthdesign-package.md)
  [`synthdesign-package`](https://sunbjt.github.io/synthdesign/reference/synthdesign-package.md)
  : synthdesign: Business-Constrained Pre-Experiment Design Powered by
  coresynth

- [`verify_candidate_constraints()`](https://sunbjt.github.io/synthdesign/reference/verify_candidate_constraints.md)
  : Verify All Hard Business Constraints on a Rounded MILP Incumbent
