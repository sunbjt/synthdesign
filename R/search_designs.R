#' Search Optimal Business-Constrained Experiment Designs via `coresynth`
#'
#' Executes the 3-stage funnel:
#' 1. **MILP Feasibility & Balance (`highs`)**: generates diverse candidate
#'    assignments satisfying all hard business constraints (counts, share,
#'    budget, stratification, spillover buffer, forced lists).
#' 2. **Fast Rolling Screening (`coresynth`)**: scores candidates across
#'    multiple historical placebo windows to eliminate high-bias configurations.
#' 3. **Exact Empirical Power & MDE (`coresynth` + inference)**: injects target
#'    effect sizes across historical windows and runs `coresynth` inference
#'    (`sdid_inference`, `gsc_inference`, or `conformal_inference`) to compute
#'    empirical power curves and MDE.
#'
#' @param spec A `"sd_spec"` object from [design_spec()] and [add_constraints()].
#' @param method Character estimator backend passed to `coresynth::scm_fit()`:
#'   one of `"sdid"` (default, ideal for multi-unit / staggered), `"gsc"`,
#'   `"scm"`, or `"mc"`.
#' @param inf_method Inference method for `coresynth`: `"placebo"`, `"bootstrap"`,
#'   `"jackknife"`, or `"conformal"` (for `"scm"` / `"mc"`).
#' @param target_effects Numeric vector of relative effect sizes to simulate
#'   (e.g. `c(0.03, 0.05, 0.08, 0.12)`).
#' @param alpha Two-sided significance level. Defaults to `0.05`.
#' @param target_power Target statistical power (e.g. `0.80`) used to compute MDE.
#' @param n_candidates Number of diverse MILP candidates to generate in Stage 1.
#' @param top_k Number of top candidates promoted from Stage 2 to Stage 3.
#' @param n_windows Number of rolling historical windows to evaluate (recommended
#'   `8L`-`12L` for smoother empirical power resolution when history allows).
#' @param window_mode Rolling window placement strategy: `"weekly"` (default,
#'   steps backward in 7-day multiples to preserve day-of-week alignment),
#'   `"non_overlapping"` (back-to-back non-overlapping test periods), or `"even"`.
#' @param n_boot Number of bootstrap/placebo draws passed to `coresynth` inference.
#' @param workers Number of parallel workers (`1L` runs sequentially).
#' @param seed Random seed for reproducibility.
#'
#' @return An object of class `"sd_result"`.
#' @export
search_designs <- function(
    spec,
    method = c("sdid", "gsc", "scm", "mc"),
    inf_method = "placebo",
    target_effects = c(0.03, 0.05, 0.08, 0.12),
    alpha = 0.05,
    target_power = 0.80,
    n_candidates = 30L,
    top_k = 6L,
    n_windows = 4L,
    window_mode = c("weekly", "non_overlapping", "even"),
    n_boot = 80L,
    workers = 1L,
    seed = 42L) {
  if (!inherits(spec, "sd_spec")) {
    stop("`spec` must be a 'sd_spec' object.", call. = FALSE)
  }
  method <- match.arg(method)
  window_mode <- match.arg(window_mode)

  # Stage 1: MILP
  candidates <- generate_milp_candidates(spec, n_candidates = n_candidates)

  # Build rolling historical windows
  windows <- make_rolling_windows(
    n_times = spec$panel$n_times,
    train_days = spec$train_days,
    test_days = spec$test_days,
    n_windows = n_windows,
    window_mode = window_mode
  )

  # Stage 2: Fast `coresynth` rolling screening
  l2_res <- screen_candidates_l2(
    spec = spec,
    candidates = candidates,
    windows = windows,
    method = method,
    top_k = top_k
  )

  # Stage 3: Exact Power & MDE via `coresynth`
  l3_res <- evaluate_candidates_l3(
    spec = spec,
    selected_candidates = l2_res$selected_candidates,
    windows = windows,
    method = method,
    inf_method = inf_method,
    target_effects = target_effects,
    alpha = alpha,
    target_power = target_power,
    n_boot = n_boot,
    workers = workers,
    seed = seed
  )

  # Compute Pareto frontier flags (minimizing both MDE and total_budget)
  st <- l3_res$summary_table
  is_pareto <- rep(TRUE, nrow(st))
  for (i in seq_len(nrow(st))) {
    for (j in seq_len(nrow(st))) {
      if (i != j) {
        if (st$mde[j] <= st$mde[i] && st$total_budget[j] <= st$total_budget[i] &&
            (st$mde[j] < st$mde[i] || st$total_budget[j] < st$total_budget[i])) {
          is_pareto[i] <- FALSE
          break
        }
      }
    }
  }
  st[, pareto_optimal := is_pareto]

  structure(
    list(
      summary_table = st,
      power_curves = l3_res$power_curves,
      l2_screening = l2_res$l2_table,
      candidates = l3_res$candidates,
      windows = windows,
      spec = spec,
      settings = list(
        method = method,
        inf_method = inf_method,
        target_effects = target_effects,
        alpha = alpha,
        target_power = target_power,
        n_candidates = n_candidates,
        top_k = top_k,
        n_windows = nrow(windows),
        window_mode = window_mode,
        n_boot = n_boot
      )
    ),
    class = "sd_result"
  )
}

#' @export
print.sd_result <- function(x, ...) {
  cat("<sd_result>\n")
  cat(sprintf("  Backend: coresynth::scm_fit(method = '%s') | Inference: '%s'\n",
              x$settings$method, x$settings$inf_method))
  wmode <- if (!is.null(x$settings$window_mode)) x$settings$window_mode else "weekly"
  cat(sprintf("  Evaluated %d MILP candidates -> Top %d across %d historical windows (mode: %s)\n",
              nrow(x$l2_screening), nrow(x$summary_table),
              x$settings$n_windows, wmode))
  cat("\nTop Candidate Designs:\n")
  disp <- data.table::copy(x$summary_table)
  disp[, treated_share := sprintf("%.1f%%", 100 * treated_share)]
  disp[, mde := ifelse(is.finite(mde), sprintf("%.2f%%", 100 * mde), ">grid")]
  disp[, mde_se := ifelse(is.finite(mde_se_approx), sprintf("%.2f%%", 100 * mde_se_approx), "NA")]
  disp[, null_false_pos_rate := ifelse(is.na(null_false_pos_rate), "NA", sprintf("%.1f%%", 100 * null_false_pos_rate))]
  cols <- c("design_id", "n_treated", "n_clean_donors", "n_excluded_donors",
            "treated_share", "total_budget", "mde", "mde_se", "null_false_pos_rate", "pareto_optimal")
  print(disp[, ..cols])
  invisible(x)
}

#' Freeze and Export a Selected Design Configuration
#'
#' Saves an immutable JSON specification containing the exact treated units,
#' buffer-excluded donors, clean donors, staggered cohort wave assignments,
#' and pre-registered estimator settings to prevent post-hoc p-hacking.
#'
#' @param result A `"sd_result"` object from [search_designs()].
#' @param design_id Integer ID of the selected design row in `result$summary_table`.
#' @param file Optional file path ending in `.json` to write the frozen config.
#'
#' @return A list of class `"sd_frozen_config"`.
#' @export
export_design_config <- function(result, design_id = 1L, file = NULL) {
  if (!inherits(result, "sd_result")) {
    stop("`result` must be a 'sd_result' object.", call. = FALSE)
  }
  target_id <- as.integer(design_id)
  key <- paste0("design_", target_id)
  cand <- result$candidates[[key]]
  if (is.null(cand)) {
    stop("Design ID not found: ", design_id, call. = FALSE)
  }
  row_sum <- result$summary_table[design_id == target_id]

  # Persist exact per-unit wave offsets (relative to treatment start) if staggered
  cohort_offsets <- NULL
  if (!is.null(result$spec$constraints$cohorts)) {
    c_map <- build_cohort_start_map(
      cand = cand,
      unit_meta = result$spec$panel$unit_meta,
      cohorts = result$spec$constraints$cohorts,
      t_post = 0L,
      test_days = result$spec$test_days,
      cluster_assign = result$spec$cluster_assign
    )
    cohort_offsets <- as.list(c_map)
  }

  cfg <- list(
    schema_version = 2L,
    created_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    design_id = as.integer(design_id),
    method = result$settings$method,
    inf_method = result$settings$inf_method,
    alpha = result$settings$alpha,
    target_power = result$settings$target_power,
    train_days = result$spec$train_days,
    test_days = result$spec$test_days,
    cluster_assign = result$spec$cluster_assign,
    cohorts = result$spec$constraints$cohorts,
    cohort_offsets = cohort_offsets,
    treated_units = cand$treated_units,
    excluded_donors = cand$excluded_donors,
    clean_donors = cand$clean_donors,
    expected_mde = as.numeric(row_sum$mde),
    total_budget = as.numeric(cand$total_budget),
    treated_share = as.numeric(cand$treated_share)
  )
  class(cfg) <- "sd_frozen_config"

  if (!is.null(file)) {
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    jsonlite::write_json(unclass(cfg), path = file, auto_unbox = TRUE, pretty = TRUE)
  }
  cfg
}

#' Analyze a Completed Experiment Using a Frozen Design Configuration
#'
#' Runs `coresynth::scm_fit()`, statistical inference, and an automatic
#' pre-period backdating falsification check (using `coresynth::placebo_in_time()`
#' for `scm` and pseudo-period refit for `sdid`/`gsc`/`mc`) on observed
#' post-experiment panel data while strictly enforcing the pre-registered
#' donor exclusions and estimator settings.
#'
#' @param observed_data Long data.frame containing observed pre + post panel data.
#' @param config A `"sd_frozen_config"` object or path to an exported `.json` file.
#' @param unit Column name of unit ID.
#' @param time Column name of date/time.
#' @param outcome Column name of outcome KPI.
#' @param treatment_start First date/period of treatment (same type as `time` column).
#' @param n_boot Integer bootstrap/placebo replications for inference.
#'
#' @return A list of class `"sd_analysis"` containing main effect, relative lift,
#'   CI, p-value, backdating check, and the underlying `coresynth` fit object.
#' @export
analyze_experiment <- function(
    observed_data,
    config,
    unit,
    time,
    outcome,
    treatment_start,
    n_boot = 200L) {
  if (is.character(config) && length(config) == 1L) {
    config <- jsonlite::read_json(config, simplifyVector = TRUE)
  }

  dt <- data.table::as.data.table(data.table::copy(observed_data))
  dt[, .unit := as.character(get(unit))]
  if (inherits(dt[[time]], "POSIXt")) {
    dt[, .time := as.Date(get(time))]
  } else {
    dt[, .time := get(time)]
  }
  dt[, .y := as.numeric(get(outcome))]

  t_start_val <- if (inherits(dt$.time, "Date")) as.Date(treatment_start) else treatment_start

  keep_units <- c(config$treated_units, config$clean_donors)
  dt <- dt[.unit %in% keep_units]
  if (nrow(dt) == 0L) {
    stop("No matching treated or clean_donor units found in `observed_data`.", call. = FALSE)
  }
  if (anyDuplicated(dt, by = c(".unit", ".time")) > 0L) {
    stop("Duplicate (unit, time) rows in `observed_data`.", call. = FALSE)
  }

  all_times <- sort(unique(dt$.time))
  t_map <- data.table::data.table(.time = all_times, .time_idx = seq_along(all_times))
  dt <- merge(dt, t_map, by = ".time", all.x = TRUE)
  data.table::setorder(dt, .unit, .time_idx)

  # Ensure balanced panel across kept units
  expected_n <- length(keep_units) * nrow(t_map)
  if (nrow(dt) != expected_n || anyNA(dt$.y)) {
    stop("`observed_data` must be a complete balanced panel with no NAs across treated + clean_donors.", call. = FALSE)
  }

  post_rows <- t_map[.time >= t_start_val]
  if (nrow(post_rows) == 0L) {
    stop("`treatment_start` is after the last observed date in `observed_data`.", call. = FALSE)
  }
  t_post_idx <- min(post_rows$.time_idx)
  if (t_post_idx < 4L) {
    stop("Need at least 3 pre-treatment periods before `treatment_start`.", call. = FALSE)
  }
  n_pre <- t_post_idx - 1L
  n_post <- nrow(t_map) - t_post_idx + 1L

  # Restore exact staggered cohort start times from frozen offsets
  c_starts <- NULL
  if (!is.null(config$cohort_offsets) && length(config$cohort_offsets) > 0L) {
    offsets <- unlist(config$cohort_offsets)
    c_starts <- pmin(t_post_idx + as.integer(offsets), nrow(t_map) - 1L)
    names(c_starts) <- names(offsets)
  }

  df <- build_coresynth_df(
    dt[, .(unit = .unit, time_idx = .time_idx, y = .y)],
    treated_units = config$treated_units,
    clean_donors = config$clean_donors,
    t_start = 1L,
    t_post = t_post_idx,
    t_end = nrow(t_map),
    lift = 0.0,
    cohort_starts = c_starts
  )

  fit <- suppressMessages(suppressWarnings(
    coresynth::scm_fit(y ~ d | id + time, data = df, method = config$method)
  ))
  main_res <- run_coresynth_eval(
    df,
    method = config$method,
    inf_method = config$inf_method,
    n_boot = n_boot,
    alpha = config$alpha,
    run_inf = TRUE
  )

  # Backdating falsification check on pre-period (last 30% of pre-period)
  backdating <- NULL
  if (n_pre >= 10L) {
    t_pseudo_post <- max(4L, floor(0.70 * n_pre) + 1L)
    if (config$method == "scm") {
      pit <- tryCatch(
        suppressMessages(suppressWarnings(coresynth::placebo_in_time(fit, t0_placebo = t_pseudo_post))),
        error = function(e) NULL
      )
      if (!is.null(pit)) {
        backdating <- list(
          estimate = as.numeric(pit$placebo_att),
          fit_rmspe = as.numeric(pit$fit_rmspe),
          eval_rmspe = as.numeric(pit$eval_rmspe),
          p_value = NA_real_
        )
      }
    } else {
      df_bd <- build_coresynth_df(
        dt[, .(unit = .unit, time_idx = .time_idx, y = .y)],
        treated_units = config$treated_units,
        clean_donors = config$clean_donors,
        t_start = 1L,
        t_post = t_pseudo_post,
        t_end = n_pre,
        lift = 0.0,
        cohort_starts = NULL
      )
      bd_eval <- tryCatch(
        run_coresynth_eval(
          df_bd,
          method = config$method,
          inf_method = config$inf_method,
          n_boot = min(as.integer(n_boot), 100L),
          alpha = config$alpha,
          run_inf = TRUE
        ),
        error = function(e) NULL
      )
      if (!is.null(bd_eval)) {
        backdating <- list(
          estimate = bd_eval$estimate,
          rel_estimate = bd_eval$rel_estimate,
          p_value = bd_eval$p_value
        )
      }
    }
  }

  structure(
    list(
      main = main_res,
      backdating = backdating,
      fit = fit,
      config = config,
      n_pre = n_pre,
      n_post = n_post
    ),
    class = "sd_analysis"
  )
}

#' @export
print.sd_analysis <- function(x, ...) {
  m <- x$main
  cat("<sd_analysis>\n")
  cat(sprintf("  Method: coresynth::scm_fit('%s') | Pre: %d periods | Post: %d periods\n",
              x$config$method, x$n_pre, x$n_post))
  cat(sprintf("  Treated: %d | Clean Donors: %d | Buffer-Excluded Donors: %d\n",
              length(x$config$treated_units), length(x$config$clean_donors),
              length(x$config$excluded_donors)))
  cat(sprintf("  ATT Estimate   : %.3f (%.2f%% relative)\n", m$estimate, 100 * m$rel_estimate))
  cat(sprintf("  CI & p-value   : [%.3f, %.3f] | p = %.4f\n",
              m$ci_lower, m$ci_upper, m$p_value))
  if (!is.null(x$backdating) && !is.null(x$backdating$estimate)) {
    if (!is.null(x$backdating$p_value) && is.finite(x$backdating$p_value)) {
      cat(sprintf("  Backdating ATT : %.3f (%.2f%%, p = %.4f, pre-period placebo)\n",
                  x$backdating$estimate, 100 * x$backdating$rel_estimate, x$backdating$p_value))
    } else {
      cat(sprintf("  Backdating ATT : %.3f (pre-period placebo)\n", x$backdating$estimate))
    }
  }
  invisible(x)
}
