# 50-Store Retail Chain Pre-Experiment Design Demo (Powered by `synthdesign` + `coresynth`)
# Scenario:
# - 50 stores across 10 cities (5 stores per city), 90 days of daily GMV history
# - Store types: Mall / Street / Community; City tiers: T1 / T2 / T3
# - 2 stores opened late / renovated (non-LFL, filtered automatically)
# - Operational constraints:
#     * Select 8 to 14 treated stores
#     * Treated volume share between 15% and 30% of chain GMV
#     * Total promo budget <= 320,000 RMB
#     * Stratify by city_tier & store_type (within +/-12% tolerance)
#     * Spatial spillover buffer: exclude control stores within 2.5 km of any treated store
#     * Keep Flagship store S_01 untouched in control (forced_out)
# - Backend causal engine: coresynth::scm_fit(method = "sdid") + sdid_inference()

suppressPackageStartupMessages({
  library(synthdesign)
  library(ggplot2)
})

set.seed(2026)

# 1. Simulate 50 stores x 90 days
n_stores <- 50L
n_days <- 90L
dates <- seq.Date(as.Date("2026-06-01"), by = "day", length.out = n_days)

store_ids <- sprintf("S_%02d", seq_len(n_stores))
city_ids <- rep(sprintf("City_%02d", seq_len(10L)), each = 5L)
city_tiers <- rep(c("T1", "T1", "T1", "T2", "T2", "T2", "T2", "T3", "T3", "T3"), each = 5L)
store_types <- sample(c("Mall", "Street", "Community"), n_stores, replace = TRUE, prob = c(0.35, 0.35, 0.30))

# Coordinates in synthetic 2D space (clustered by city, 0.8 ~ 6 km apart within city)
city_cx <- runif(10L, 0, 200)
city_cy <- runif(10L, 0, 200)
city_idx <- rep(seq_len(10L), each = 5L)
lon_km <- city_cx[city_idx] + rnorm(n_stores, 0, 2.5)
lat_km <- city_cy[city_idx] + rnorm(n_stores, 0, 2.5)
dist_mat <- as.matrix(dist(cbind(lon_km, lat_km)))
dimnames(dist_mat) <- list(store_ids, store_ids)

# Promo cost per store & baseline GMV
base_gmv <- ifelse(store_types == "Mall", 28000, ifelse(store_types == "Street", 21000, 15000)) *
  ifelse(city_tiers == "T1", 1.25, ifelse(city_tiers == "T2", 1.0, 0.82)) *
  runif(n_stores, 0.85, 1.15)
promo_cost <- round(base_gmv * 1.15, -2)

# Common seasonality + city-level shock + store noise
t_seq <- seq_len(n_days)
trend_factor <- 1 + 0.0012 * t_seq + 0.12 * as.numeric(as.POSIXlt(dates)$wday %in% c(0, 5, 6))
city_shocks <- matrix(cumsum(rnorm(10L * n_days, 0, 0.008)), nrow = 10L, ncol = n_days)
store_loadings <- runif(n_stores, 0.7, 1.3)

rows <- vector("list", n_stores)
for (i in seq_len(n_stores)) {
  c_i <- city_idx[i]
  mu <- base_gmv[i] * trend_factor * (1 + store_loadings[i] * city_shocks[c_i, ])
  gmv <- pmax(500, mu + rnorm(n_days, 0, 0.025 * base_gmv[i]))
  rows[[i]] <- data.frame(
    store_id = store_ids[i],
    city_id = city_ids[i],
    city_tier = city_tiers[i],
    store_type = store_types[i],
    promo_cost = promo_cost[i],
    date = dates,
    gmv = round(gmv, 1),
    stringsAsFactors = FALSE
  )
}
raw_panel <- do.call(rbind, rows)

# Inject 2 non-LFL stores (S_49 renovated for 20 days, S_50 opened late)
raw_panel$gmv[raw_panel$store_id == "S_49" & raw_panel$date >= dates[30] & raw_panel$date <= dates[49]] <- 0
raw_panel$gmv[raw_panel$store_id == "S_50" & raw_panel$date <= dates[25]] <- 0

cat("=== STEP 1: LFL Panel Preparation ===\n")
panel <- prep_panel(
  raw_panel,
  unit = "store_id",
  time = "date",
  outcome = "gmv",
  cluster = "city_id",
  budget_col = "promo_cost",
  stratify_cols = c("city_tier", "store_type"),
  exclude_dates = dates[c(45)], # e.g., exclude 1 anomalous promo day
  min_active_rate = 0.95
)
print(panel)

cat("\n=== STEP 2: Business Constraints Specification ===\n")
spec <- design_spec(panel, train_days = 50L, test_days = 14L) |>
  add_constraints(
    n_treated = c(8L, 14L),
    treated_share = c(0.15, 0.30),
    max_budget = 320000,
    stratify_by = c("city_tier", "store_type"),
    stratify_tol = 0.12,
    spillover_dist = dist_mat,
    buffer_km = 2.5,
    forced_out = c("S_01")
  )
print(spec)

cat("\n=== STEP 3: 3-Stage Funnel Search (MILP + coresynth SDID) ===\n")
res <- search_designs(
  spec,
  method = "sdid",
  inf_method = "placebo",
  target_effects = c(0.005, 0.01, 0.015, 0.025, 0.04),
  alpha = 0.05,
  target_power = 0.80,
  n_candidates = 24L,
  top_k = 6L,
  n_windows = 4L,
  n_boot = 50L,
  workers = 1L,
  seed = 2026L
)
print(res)

cat("\nSelected Design #1 Treated Stores:\n")
print(res$candidates$design_1$treated_units)
cat("Buffer-Excluded Donor Stores (within 2.5 km):\n")
print(res$candidates$design_1$excluded_donors)

# Save frozen config & charts
out_dir <- file.path(getwd(), "synthdesign", "demo_outputs")
if (!dir.exists(file.path(getwd(), "synthdesign"))) {
  out_dir <- file.path(getwd(), "demo_outputs")
}
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

cfg_path <- file.path(out_dir, "frozen_design_1.json")
cfg <- export_design_config(res, design_id = 1L, file = cfg_path)

ggsave(file.path(out_dir, "design_frontier.png"), plot(res, type = "frontier"), width = 7.5, height = 5, dpi = 150)
ggsave(file.path(out_dir, "design_power_curve.png"), plot(res, type = "power", design_id = 1L), width = 7.5, height = 5, dpi = 150)
ggsave(file.path(out_dir, "design_l2_screening.png"), plot(res, type = "screening"), width = 7.5, height = 5, dpi = 150)

cat("\n=== STEP 4: Simulated Post-Experiment Evaluation using Frozen Config (+6% Lift) ===\n")
obs_data <- raw_panel[raw_panel$store_id %in% panel$unit_meta$unit, ]
launch_date <- max(obs_data$date) - 13L
hit <- obs_data$store_id %in% cfg$treated_units & obs_data$date >= launch_date
obs_data$gmv[hit] <- obs_data$gmv[hit] * 1.06

analysis <- analyze_experiment(
  observed_data = obs_data,
  config = cfg_path,
  unit = "store_id",
  time = "date",
  outcome = "gmv",
  treatment_start = launch_date,
  n_boot = 100L
)
print(analysis)
cat("\nSaved demo artifacts to:", out_dir, "\n")
