# Level 3 Exact Power & MDE Evaluation via `coresynth`

Level 3 Exact Power & MDE Evaluation via `coresynth`

## Usage

``` r
evaluate_candidates_l3(
  spec,
  selected_candidates,
  windows,
  method = "sdid",
  inf_method = "placebo",
  target_effects = c(0.03, 0.05, 0.08, 0.12),
  alpha = 0.05,
  target_power = 0.8,
  n_boot = 80L,
  workers = 1L,
  seed = 42L
)
```
