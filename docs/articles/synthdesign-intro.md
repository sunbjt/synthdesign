# Getting Started with synthdesign

## Overview

`synthdesign` solves a practical problem in multi-store and multi-city
experimentation: **choosing a compliant, balanced, high-power set of
treated units before launching a campaign**, powered by
[`coresynth`](https://cran.r-project.org/package=coresynth) (`SDID`,
`GSC`, `SCM`, `MC`) and `highs` MILP optimization.

This walkthrough demonstrates the full 5-step workflow on a simulated
24-store, 80-day retail panel.

## 1. Simulate a Multi-Store Panel

``` r

library(synthdesign)
set.seed(42)

n_stores <- 24L
n_days <- 80L
dates <- seq.Date(as.Date("2026-06-01"), by = "day", length.out = n_days)
store_ids <- sprintf("S_%02d", seq_len(n_stores))
city_ids <- rep(sprintf("City_%02d", seq_len(6L)), each = 4L)
city_tiers <- rep(c("T1", "T1", "T2", "T2", "T3", "T3"), each = 4L)
store_types <- rep(c("Mall", "Street", "Community"), length.out = n_stores)

# Synthetic 2D coordinates (stores in same city are ~1-5 km apart)
cx <- runif(6L, 0, 120)
cy <- runif(6L, 0, 120)
c_idx <- rep(seq_len(6L), each = 4L)
dist_mat <- as.matrix(dist(cbind(cx[c_idx] + rnorm(n_stores, 0, 1.8),
                                 cy[c_idx] + rnorm(n_stores, 0, 1.8))))
dimnames(dist_mat) <- list(store_ids, store_ids)

base_gmv <- ifelse(store_types == "Mall", 24000, ifelse(store_types == "Street", 18000, 13000)) *
  runif(n_stores, 0.85, 1.15)
promo_cost <- round(base_gmv * 1.1, -2)

f1 <- cumsum(rnorm(n_days, 0, 0.012))
weekend <- 0.12 * as.numeric(as.POSIXlt(dates)$wday %in% c(0, 5, 6))
rows <- lapply(seq_len(n_stores), function(i) {
  mu <- base_gmv[i] * (1 + f1 * runif(1, 0.8, 1.2) + weekend)
  data.frame(
    store_id = store_ids[i],
    city_id = city_ids[i],
    city_tier = city_tiers[i],
    store_type = store_types[i],
    promo_cost = promo_cost[i],
    date = dates,
    gmv = round(pmax(500, mu + rnorm(n_days, 0, 0.02 * base_gmv[i])), 1),
    stringsAsFactors = FALSE
  )
})
raw_df <- do.call(rbind, rows)
# Inject one store that opened late (non-LFL)
raw_df$gmv[raw_df$store_id == "S_24" & raw_df$date <= dates[20]] <- 0
```

## 2. Clean Like-for-Like (LFL) Panel

``` r

panel <- prep_panel(
  raw_df,
  unit = "store_id",
  time = "date",
  outcome = "gmv",
  cluster = "city_id",
  budget_col = "promo_cost",
  stratify_cols = c("city_tier", "store_type"),
  min_active_rate = 0.95
)
panel
#> <sd_panel>
#>   Units (LFL): 23 (dropped 1 raw units)
#>   Time periods: 80 (2026-06-01 to 2026-08-19)
#>   Clusters: 6 (city_id)
#>   Strata cols: city_tier, store_type
```

## 3. Specify Operational Constraints

``` r

spec <- design_spec(panel, train_days = 45L, test_days = 14L) |>
  add_constraints(
    n_treated = c(4L, 7L),
    treated_share = c(0.15, 0.35),
    max_budget = 145000,
    stratify_by = c("city_tier", "store_type"),
    stratify_tol = 0.18,
    spillover_dist = dist_mat,
    buffer_km = 2.0,
    forced_out = "S_01"
  )
spec
#> <sd_spec>
#>   Window: 45 train periods -> 14 test periods
#>   Assignment: Unit-level
#>   n_treated: [4, 7]
#>   treated_share: [15.0%, 35.0%]
#>   max_budget: 145000.00
#>   stratify_by: city_tier, store_type (tol=0.18)
#>   spillover buffer: 2.00 km
```

## 4. Run Three-Stage Funnel Search (`coresynth` SDID)

``` r

res <- search_designs(
  spec,
  method = "sdid",
  inf_method = "placebo",
  target_effects = c(0.01, 0.02, 0.04, 0.06),
  alpha = 0.05,
  target_power = 0.80,
  n_candidates = 14L,
  top_k = 4L,
  n_windows = 4L,
  window_mode = "weekly",
  n_boot = 30L,
  seed = 42L
)
res
#> <sd_result>
#>   Backend: coresynth::scm_fit(method = 'sdid') | Inference: 'placebo'
#>   Evaluated 14 MILP candidates -> Top 4 across 4 historical windows (mode: weekly)
#> 
#> Top Candidate Designs:
#>    design_id n_treated n_clean_donors n_excluded_donors treated_share
#>        <int>     <int>          <int>             <int>        <char>
#> 1:         1         6             16                 1         26.1%
#> 2:         2         4             17                 2         17.0%
#> 3:         3         5             18                 0         22.1%
#> 4:         4         7             15                 1         30.2%
#>    total_budget    mde mde_se null_false_pos_rate pareto_optimal
#>           <num> <char> <char>              <char>         <lgcl>
#> 1:       125300  1.60%  1.55%                0.0%           TRUE
#> 2:        82100  2.40%  1.53%                0.0%           TRUE
#> 3:       106100  2.40%  1.89%                0.0%          FALSE
#> 4:       144600  3.20%  1.90%                0.0%          FALSE
```

### Inspect Diagnostics

``` r

plot(res, type = "frontier")
```

![](synthdesign-intro_files/figure-html/plots-1.png)

``` r

plot(res, type = "power", design_id = 1L)
```

![](synthdesign-intro_files/figure-html/plots-2.png)

## 5. Freeze Design & Analyze Post-Experiment Outcomes

``` r

tmp_json <- tempfile(fileext = ".json")
cfg <- export_design_config(res, design_id = 1L, file = tmp_json)

# Simulate a +6% campaign lift on the frozen treated stores over the final 14 days
obs <- raw_df[raw_df$store_id %in% panel$unit_meta$unit, ]
launch_date <- max(obs$date) - 13L
hit <- obs$store_id %in% cfg$treated_units & obs$date >= launch_date
obs$gmv[hit] <- obs$gmv[hit] * 1.06

analysis <- analyze_experiment(
  observed_data = obs,
  config = tmp_json,
  unit = "store_id",
  time = "date",
  outcome = "gmv",
  treatment_start = launch_date,
  n_boot = 50L
)
analysis
#> <sd_analysis>
#>   Method: coresynth::scm_fit('sdid') | Pre: 66 periods | Post: 14 periods
#>   Treated: 6 | Clean Donors: 16 | Buffer-Excluded Donors: 1
#>   ATT Estimate   : 1282.552 (6.76% relative)
#>   CI & p-value   : [973.996, 1591.107] | p = 0.0196
#>   Backdating ATT : -0.136 (-0.00%, p = 1.0000, pre-period placebo)
```
