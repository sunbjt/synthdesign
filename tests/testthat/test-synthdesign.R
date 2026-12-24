library(testthat)
library(synthdesign)

make_test_panel <- function(n_units = 20L, n_days = 75L, seed = 101L) {
  set.seed(seed)
  units <- sprintf("S_%02d", seq_len(n_units))
  clusters <- rep(sprintf("C_%02d", seq_len(5L)), each = n_units / 5L)
  tiers <- rep(c("T1", "T2"), length.out = n_units)
  budgets <- seq(10000, 30000, length.out = n_units)
  dates <- seq.Date(as.Date("2026-01-01"), by = "day", length.out = n_days)

  f1 <- cumsum(rnorm(n_days, 0, 0.015))
  f2 <- 0.08 * sin(2 * pi * seq_len(n_days) / 7)
  base_lvl <- seq(800, 1800, length.out = n_units)
  loadings <- rnorm(n_units, 1.0, 0.25)

  rows <- vector("list", n_units)
  for (i in seq_len(n_units)) {
    mu <- base_lvl[i] * (1.0 + loadings[i] * f1 + f2)
    y <- pmax(50, mu + rnorm(n_days, 0, 0.02 * base_lvl[i]))
    rows[[i]] <- data.frame(
      store_id = units[i],
      city_id = clusters[i],
      city_tier = tiers[i],
      promo_cost = budgets[i],
      date = dates,
      gmv = round(y, 2),
      stringsAsFactors = FALSE
    )
  }
  df <- do.call(rbind, rows)
  # Inject one non-LFL store with 50% zero days in C_05
  df$gmv[df$store_id == "S_20" & seq_len(nrow(df)) %% 2 == 0] <- 0
  df
}

test_that("prep_panel filters non-LFL units before cluster aggregation", {
  raw <- make_test_panel()
  p <- prep_panel(
    raw,
    unit = "store_id",
    time = "date",
    outcome = "gmv",
    cluster = "city_id",
    budget_col = "promo_cost",
    stratify_cols = "city_tier",
    min_active_rate = 0.90
  )
  expect_s3_class(p, "sd_panel")
  expect_false("S_20" %in% p$unit_meta$unit)
  expect_true("S_20" %in% p$dropped_units)
  expect_equal(p$n_units, 19L)

  # Cluster-aggregated panel must drop S_20 BEFORE summing C_05 (only 3 stores remain in C_05)
  p_agg <- prep_panel(
    raw,
    unit = "store_id",
    time = "date",
    outcome = "gmv",
    cluster = "city_id",
    budget_col = "promo_cost",
    stratify_cols = "city_tier",
    min_active_rate = 0.90,
    aggregate_to_cluster = TRUE
  )
  expect_equal(p_agg$n_units, 5L)
  expect_true("S_20" %in% p_agg$dropped_units)
  clean_c5_mean <- mean(raw$gmv[raw$city_id == "C_05" & raw$store_id != "S_20"]) * 3
  expect_equal(p_agg$unit_meta[unit == "C_05", mean_y], clean_c5_mean, tolerance = 1e-2)
})

test_that("MILP + coresynth SDID search satisfies budget, strata, buffer, and backdating", {
  raw <- make_test_panel(n_units = 20L, n_days = 75L, seed = 202L)
  p <- prep_panel(
    raw,
    unit = "store_id",
    time = "date",
    outcome = "gmv",
    cluster = "city_id",
    budget_col = "promo_cost",
    stratify_cols = "city_tier"
  )

  u_all <- p$unit_meta$unit
  dmat <- matrix(10.0, nrow = length(u_all), ncol = length(u_all), dimnames = list(u_all, u_all))
  diag(dmat) <- 0.0
  dmat["S_01", "S_02"] <- 1.0
  dmat["S_02", "S_01"] <- 1.0

  spec <- design_spec(p, train_days = 40L, test_days = 10L) |>
    add_constraints(
      n_treated = c(4L, 6L),
      treated_share = c(0.15, 0.40),
      max_budget = 120000,
      stratify_by = "city_tier",
      stratify_tol = 0.25,
      spillover_dist = dmat,
      buffer_km = 2.5,
      forced_in = "S_01",
      forced_out = "S_03"
    )

  res <- search_designs(
    spec,
    method = "sdid",
    inf_method = "placebo",
    target_effects = c(0.05, 0.12),
    n_candidates = 10L,
    top_k = 3L,
    n_windows = 3L,
    n_boot = 20L
  )

  expect_s3_class(res, "sd_result")
  expect_true(nrow(res$summary_table) >= 1L)

  top_cand <- res$candidates$design_1
  expect_true("S_01" %in% top_cand$treated_units)
  expect_false("S_03" %in% top_cand$treated_units)
  expect_true(top_cand$total_budget <= 120000 + 1e-6)
  expect_true(top_cand$n_treated >= 4L && top_cand$n_treated <= 6L)

  if (!("S_02" %in% top_cand$treated_units)) {
    expect_true("S_02" %in% top_cand$excluded_donors)
    expect_false("S_02" %in% top_cand$clean_donors)
  }

  expect_s3_class(plot(res, type = "frontier"), "ggplot")
  expect_s3_class(plot(res, type = "power", design_id = 1L), "ggplot")
  expect_s3_class(plot(res, type = "screening"), "ggplot")

  tmp_json <- tempfile(fileext = ".json")
  cfg <- export_design_config(res, design_id = 1L, file = tmp_json)
  expect_true(file.exists(tmp_json))
  expect_length(cfg$expected_mde, 1L)
  cfg_read <- jsonlite::read_json(tmp_json, simplifyVector = TRUE)
  expect_length(cfg_read$expected_mde, 1L)

  obs <- raw[raw$store_id %in% p$unit_meta$unit, ]
  t_launch <- max(obs$date) - 9L
  hit <- obs$store_id %in% cfg$treated_units & obs$date >= t_launch
  obs$gmv[hit] <- obs$gmv[hit] * 1.10

  ana <- analyze_experiment(obs, config = tmp_json, unit = "store_id", time = "date",
                            outcome = "gmv", treatment_start = t_launch, n_boot = 25L)
  expect_s3_class(ana, "sd_analysis")
  expect_true(ana$main$estimate > 0)
  expect_true(ana$main$p_value < 0.10)
  # Backdating must now be populated for SDID as well
  expect_false(is.null(ana$backdating))
  expect_true(is.finite(ana$backdating$estimate))

  # Error guards on invalid treatment_start / unbalanced panel
  expect_error(
    analyze_experiment(obs, config = tmp_json, unit = "store_id", time = "date",
                       outcome = "gmv", treatment_start = max(obs$date) + 5L),
    "after the last observed date"
  )
  obs_unbal <- obs[-1L, ]
  expect_error(
    analyze_experiment(obs_unbal, config = tmp_json, unit = "store_id", time = "date",
                       outcome = "gmv", treatment_start = t_launch),
    "balanced panel"
  )
})

test_that("staggered cohorts work for both unit-level and cluster-level assignment", {
  raw <- make_test_panel(n_units = 20L, n_days = 75L, seed = 303L)
  p <- prep_panel(raw, unit = "store_id", time = "date", outcome = "gmv",
                  cluster = "city_id", budget_col = "promo_cost")

  # Unit-level staggered
  spec <- design_spec(p, train_days = 40L, test_days = 12L) |>
    add_constraints(cohorts = c(3L, 3L), max_budget = 180000)

  res <- search_designs(
    spec,
    method = "sdid",
    inf_method = "placebo",
    target_effects = c(0.05, 0.12),
    n_candidates = 6L,
    top_k = 2L,
    n_windows = 2L,
    n_boot = 15L
  )
  expect_equal(res$summary_table$n_treated[1L], 6L)

  # Cluster-level staggered (2 waves of 1 cluster each)
  spec_cl <- design_spec(p, train_days = 40L, test_days = 12L, cluster_assign = TRUE) |>
    add_constraints(cohorts = c(1L, 1L))
  res_cl <- search_designs(
    spec_cl,
    method = "sdid",
    inf_method = "placebo",
    target_effects = c(0.05, 0.12),
    n_candidates = 4L,
    top_k = 2L,
    n_windows = 2L,
    n_boot = 15L
  )
  cfg_cl <- export_design_config(res_cl, design_id = 1L)
  expect_equal(length(unique(unlist(cfg_cl$cohort_offsets))), 2L)
})

test_that("gsc (matrix gap) and single-unit scm (conformal + placebo_in_time) work cleanly", {
  raw <- make_test_panel(n_units = 20L, n_days = 75L, seed = 404L)
  p <- prep_panel(raw, unit = "store_id", time = "date", outcome = "gmv", budget_col = "promo_cost")

  # GSC with 3 treated units (matrix gap handling)
  spec_gsc <- design_spec(p, train_days = 40L, test_days = 10L) |>
    add_constraints(n_treated = 3L)
  res_gsc <- search_designs(
    spec_gsc,
    method = "gsc",
    inf_method = "jackknife",
    target_effects = c(0.06, 0.12),
    n_candidates = 4L,
    top_k = 2L,
    n_windows = 2L,
    n_boot = 15L
  )
  expect_true(all(is.finite(res_gsc$l2_screening$mean_placebo_post_rmse)))

  # Single-unit SCM with conformal inference + placebo_in_time backdating
  spec_scm <- design_spec(p, train_days = 40L, test_days = 10L) |>
    add_constraints(n_treated = 1L, forced_in = "S_05")
  res_scm <- search_designs(
    spec_scm,
    method = "scm",
    inf_method = "conformal",
    target_effects = c(0.08, 0.15),
    n_candidates = 2L,
    top_k = 1L,
    n_windows = 2L
  )
  cfg_scm <- export_design_config(res_scm, design_id = 1L)
  obs <- raw[raw$store_id %in% p$unit_meta$unit, ]
  t_launch <- max(obs$date) - 9L
  obs$gmv[obs$store_id == "S_05" & obs$date >= t_launch] <-
    obs$gmv[obs$store_id == "S_05" & obs$date >= t_launch] * 1.15
  ana_scm <- analyze_experiment(obs, cfg_scm, "store_id", "date", "gmv", t_launch)
  expect_true(is.finite(ana_scm$backdating$estimate))
})

test_that("make_rolling_windows supports weekly alignment and non_overlapping modes", {
  # 140 days total, 50 train + 14 test => max_start = 77
  w_wk <- synthdesign:::make_rolling_windows(140L, 50L, 14L, n_windows = 4L, window_mode = "weekly")
  expect_equal(nrow(w_wk), 4L)
  expect_equal(max(w_wk$t_end), 140L)
  # Every window start difference must be a multiple of 7
  expect_true(all(diff(w_wk$t_start) %% 7L == 0L))

  w_no <- synthdesign:::make_rolling_windows(140L, 50L, 14L, n_windows = 4L, window_mode = "non_overlapping")
  expect_equal(nrow(w_no), 4L)
  expect_equal(max(w_no$t_end), 140L)
  # Test windows must not overlap: t_post[i+1] > t_end[i]
  expect_true(all(w_no$t_post[-1L] > w_no$t_end[-nrow(w_no)]))
})
