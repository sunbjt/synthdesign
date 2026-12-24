# Level 2 Screening: Fast Rolling-Origin Point Estimates via `coresynth`

Balances lowest placebo RMSE with budget/size diversity so
Pareto-frontier candidates across different budgets are promoted to
Level 3.

## Usage

``` r
screen_candidates_l2(spec, candidates, windows, method = "sdid", top_k = 8L)
```
