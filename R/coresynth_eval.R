#' Build Rolling Historical Windows Inside a Panel
#'
#' @param n_times Total periods in panel.
#' @param train_days Number of pre-treatment periods per window.
#' @param test_days Number of post-treatment periods per window.
#' @param n_windows Desired number of rolling windows.
#' @param window_mode Window placement strategy:
#'   - `"weekly"` (default): steps backward from the latest window in multiples
#'     of 7 periods (preserving day-of-week alignment when `max_start >= 7`).
#'   - `"non_overlapping"`: steps backward by `test_days` so test periods never
#'     overlap (number of returned windows is capped by available history).
#'   - `"even"`: evenly spaces `n_windows` across `[1, max_start]`.
#'
#' @return A data.frame with columns `window_id`, `t_start`, `t_post`, `t_end`.
#' @keywords internal
make_rolling_windows <- function(
    n_times,
    train_days,
    test_days,
    n_windows = 4L,
    window_mode = c("weekly", "non_overlapping", "even")) {
  window_mode <- match.arg(window_mode)
  win_len <- train_days + test_days
  max_start <- n_times - win_len + 1L
  if (max_start < 1L) {
    stop("Not enough time periods for even one (train_days + test_days) window.", call. = FALSE)
  }

  n_w <- max(1L, as.integer(n_windows))
  if (max_start == 1L || n_w <= 1L) {
    starts <- max_start
  } else if (window_mode == "non_overlapping") {
    starts <- rev(seq(from = max_start, to = 1L, by = -test_days))
    if (length(starts) > n_w) {
      starts <- utils::tail(starts, n_w)
    }
  } else if (window_mode == "weekly") {
    if (max_start <= 7L) {
      starts <- unique(as.integer(round(seq(1L, max_start, length.out = min(n_w, max_start)))))
    } else {
      # Step backward from max_start in multiples of 7 so every window aligns on the same weekday
      max_steps <- floor((max_start - 1L) / 7L)
      n_avail_w <- max_steps + 1L
      if (n_avail_w <= n_w) {
        starts <- rev(seq(from = max_start, to = 1L, by = -7L))
      } else {
        # Choose evenly spaced 7-day-aligned steps anchored at max_start
        step_idx <- unique(as.integer(round(seq(0L, max_steps, length.out = n_w))))
        starts <- sort(max_start - 7L * step_idx)
      }
    }
  } else {
    starts <- unique(as.integer(round(seq(1L, max_start, length.out = min(n_w, max_start)))))
  }

  data.frame(
    window_id = seq_along(starts),
    t_start = starts,
    t_post = starts + train_days,
    t_end = starts + win_len - 1L
  )
}

#' Assign Staggered Cohort Start Offsets (Unit-Level or Cluster-Level)
#'
#' When `cluster_assign = TRUE`, cohorts count clusters and every unit in a
#' cluster shares the same rollout wave. Otherwise cohorts count units directly.
#' Groups are ordered by baseline volume so waves remain volume-balanced.
#'
#' @keywords internal
build_cohort_start_map <- function(cand, unit_meta, cohorts, t_post, test_days, cluster_assign = FALSE) {
  treated_units <- cand$treated_units
  if (is.null(cohorts)) {
    out <- rep(t_post, length(treated_units))
    names(out) <- treated_units
    return(out)
  }

  n_waves <- length(cohorts)
  step <- max(1L, floor(test_days / (n_waves + 1L)))
  wave_starts <- pmin(t_post + (seq_len(n_waves) - 1L) * step, t_post + test_days - 2L)

  if (isTRUE(cluster_assign)) {
    sub_m <- unit_meta[unit %in% treated_units, .(grp_y = sum(mean_y)), by = cluster]
    data.table::setorder(sub_m, -grp_y)
    ordered_grp <- sub_m$cluster
    if (length(ordered_grp) != sum(cohorts)) {
      stop("Number of treated clusters does not match sum(cohorts).", call. = FALSE)
    }
    grp_wave <- integer(length(ordered_grp))
    names(grp_wave) <- ordered_grp
    pos <- 1L
    for (w in seq_len(n_waves)) {
      cnt <- cohorts[w]
      grp_wave[pos:(pos + cnt - 1L)] <- wave_starts[w]
      pos <- pos + cnt
    }
    u_sub <- unit_meta[unit %in% treated_units]
    out <- grp_wave[u_sub$cluster]
    names(out) <- u_sub$unit
    return(out)
  }

  sub_m <- unit_meta[unit %in% treated_units]
  data.table::setorder(sub_m, -mean_y)
  ordered_u <- sub_m$unit
  if (length(ordered_u) != sum(cohorts)) {
    stop("Number of treated units does not match sum(cohorts).", call. = FALSE)
  }
  out <- integer(length(ordered_u))
  names(out) <- ordered_u
  pos <- 1L
  for (w in seq_len(n_waves)) {
    cnt <- cohorts[w]
    out[pos:(pos + cnt - 1L)] <- wave_starts[w]
    pos <- pos + cnt
  }
  out
}

#' Build a Long Panel Data Frame Ready for `coresynth::scm_fit`
#'
#' @keywords internal
build_coresynth_df <- function(
    dt,
    treated_units,
    clean_donors,
    t_start,
    t_post,
    t_end,
    lift = 0.0,
    cohort_starts = NULL) {
  keep_u <- c(treated_units, clean_donors)
  sub <- dt[unit %in% keep_u & time_idx >= t_start & time_idx <= t_end,
            .(id = unit, time = time_idx, y = y)]
  sub <- data.table::copy(sub)
  sub[, d := 0L]

  if (is.null(cohort_starts)) {
    sub[id %in% treated_units & time >= t_post, d := 1L]
  } else {
    for (u in names(cohort_starts)) {
      sub[id == u & time >= cohort_starts[[u]], d := 1L]
    }
  }

  if (abs(lift) > 0) {
    sub[d == 1L, y := y * (1.0 + lift)]
  }
  as.data.frame(sub)
}

#' Extract Pre- and Post-Period RMSE Safely Across All `coresynth` Estimators
#'
#' Handles 1D `gap` (`scm`, `sdid`), 2D matrix `gap` (`gsc`, `mc` with multiple
#' treated units), and `cohort_fits` for staggered `sdid`.
#'
#' @keywords internal
extract_gap_rmses <- function(fit, est) {
  pre_rmse <- NA_real_
  post_rmse <- NA_real_

  calc_from_gap <- function(g, tp) {
    if (is.null(g) || length(g) == 0L || is.null(tp) || length(tp) != 1L || !is.finite(tp)) {
      return(c(NA_real_, NA_real_))
    }
    tp <- as.integer(tp)
    if (is.matrix(g)) {
      nr <- nrow(g)
      pr <- if (tp >= 1L && tp <= nr) sqrt(mean(g[seq_len(tp), , drop = FALSE]^2, na.rm = TRUE)) else NA_real_
      po <- if (tp < nr) sqrt(mean(g[(tp + 1L):nr, , drop = FALSE]^2, na.rm = TRUE)) else NA_real_
      return(c(pr, po))
    }
    g_vec <- as.numeric(g)
    len_g <- length(g_vec)
    pr <- if (tp >= 1L && tp <= len_g) sqrt(mean(g_vec[seq_len(tp)]^2, na.rm = TRUE)) else NA_real_
    po <- if (tp < len_g) sqrt(mean(g_vec[(tp + 1L):len_g]^2, na.rm = TRUE)) else NA_real_
    c(pr, po)
  }

  res <- calc_from_gap(fit$gap, fit$T_pre)
  pre_rmse <- res[1L]
  post_rmse <- res[2L]

  # Staggered SDID stores per-cohort fits instead of top-level gap
  if (!is.finite(post_rmse) && !is.null(fit$cohort_fits) && length(fit$cohort_fits) > 0L) {
    c_vals <- lapply(fit$cohort_fits, function(cf) calc_from_gap(cf$gap, cf$T_pre))
    prs <- vapply(c_vals, `[`, numeric(1L), 1L)
    pos <- vapply(c_vals, `[`, numeric(1L), 2L)
    if (any(is.finite(prs))) pre_rmse <- mean(prs, na.rm = TRUE)
    if (any(is.finite(pos))) post_rmse <- mean(pos, na.rm = TRUE)
  }

  if (!is.finite(post_rmse) && is.finite(est)) {
    post_rmse <- abs(est)
  }
  list(pre_rmse = pre_rmse, post_rmse = post_rmse)
}

#' Run `coresynth::scm_fit` and Optional Inference
#'
#' @keywords internal
run_coresynth_eval <- function(
    df,
    method = "sdid",
    inf_method = "placebo",
    n_boot = 100L,
    alpha = 0.05,
    run_inf = TRUE,
    seed = 42L) {
  fit <- suppressMessages(suppressWarnings(
    coresynth::scm_fit(y ~ d | id + time, data = df, method = method)
  ))

  est <- as.numeric(fit$estimate)
  post_treated_mean <- mean(df$y[df$d == 1L], na.rm = TRUE)
  cf_mean <- post_treated_mean - est
  rel_est <- if (is.finite(cf_mean) && abs(cf_mean) > 1e-8) est / cf_mean else NA_real_

  rmses <- extract_gap_rmses(fit, est)

  p_val <- NA_real_
  se_val <- NA_real_
  ci_lo <- NA_real_
  ci_hi <- NA_real_

  if (isTRUE(run_inf)) {
    level <- 1.0 - alpha
    inf_obj <- tryCatch({
      if (method == "sdid") {
        im <- if (inf_method %in% c("placebo", "bootstrap", "jackknife", "jackknife_global")) inf_method else "placebo"
        suppressMessages(suppressWarnings(
          coresynth::sdid_inference(fit, method = im, n_boot = as.integer(n_boot), level = level, seed = seed)
        ))
      } else if (method == "gsc") {
        im <- if (inf_method %in% c("bootstrap", "jackknife", "jackknife_global")) inf_method else "jackknife"
        suppressMessages(suppressWarnings(
          coresynth::gsc_inference(fit, method = im, n_boot = as.integer(n_boot), level = level, seed = seed)
        ))
      } else if (method %in% c("scm", "mc")) {
        suppressMessages(suppressWarnings(
          coresynth::conformal_inference(fit, level = level)
        ))
      } else if (method == "si") {
        suppressMessages(suppressWarnings(
          coresynth::si_inference(fit, level = level)
        ))
      } else {
        NULL
      }
    }, error = function(e) NULL)

    if (!is.null(inf_obj)) {
      p_val <- as.numeric(inf_obj$p_value)
      se_val <- if (!is.null(inf_obj$se)) as.numeric(inf_obj$se) else NA_real_
      ci_lo <- as.numeric(inf_obj$ci_lower)
      ci_hi <- as.numeric(inf_obj$ci_upper)
    }
  }

  list(
    estimate = est,
    rel_estimate = rel_est,
    cf_mean = cf_mean,
    pre_rmse = rmses$pre_rmse,
    post_rmse = rmses$post_rmse,
    p_value = p_val,
    se = se_val,
    ci_lower = ci_lo,
    ci_upper = ci_hi
  )
}

#' Level 2 Screening: Fast Rolling-Origin Point Estimates via `coresynth`
#'
#' Balances lowest placebo RMSE with budget/size diversity so Pareto-frontier
#' candidates across different budgets are promoted to Level 3.
#'
#' @keywords internal
screen_candidates_l2 <- function(spec, candidates, windows, method = "sdid", top_k = 8L) {
  dt <- spec$panel$data
  meta <- spec$panel$unit_meta
  cohorts <- spec$constraints$cohorts

  rows <- vector("list", length(candidates))
  for (i in seq_along(candidates)) {
    cand <- candidates[[i]]
    w_res <- lapply(seq_len(nrow(windows)), function(w_idx) {
      w <- windows[w_idx, ]
      c_map <- build_cohort_start_map(cand, meta, cohorts, w$t_post, spec$test_days, spec$cluster_assign)
      df <- build_coresynth_df(dt, cand$treated_units, cand$clean_donors,
                               w$t_start, w$t_post, w$t_end, lift = 0.0, cohort_starts = c_map)
      tryCatch(
        run_coresynth_eval(df, method = method, run_inf = FALSE),
        error = function(e) NULL
      )
    })
    w_res <- Filter(Negate(is.null), w_res)
    if (length(w_res) == 0L) next

    ests <- vapply(w_res, function(r) r$estimate, numeric(1L))
    rel_ests <- vapply(w_res, function(r) r$rel_estimate, numeric(1L))
    pre_rmses <- vapply(w_res, function(r) r$pre_rmse, numeric(1L))
    post_rmses <- vapply(w_res, function(r) r$post_rmse, numeric(1L))

    rows[[i]] <- list(
      candidate_id = cand$candidate_id,
      mean_placebo_att = mean(ests, na.rm = TRUE),
      abs_placebo_rel_bias = mean(abs(rel_ests), na.rm = TRUE),
      mean_pre_rmse = mean(pre_rmses, na.rm = TRUE),
      mean_placebo_post_rmse = mean(post_rmses, na.rm = TRUE)
    )
  }

  valid_idx <- which(!vapply(rows, is.null, logical(1L)))
  if (length(valid_idx) == 0L) {
    stop("All candidate designs failed coresynth fitting during Level 2 screening.", call. = FALSE)
  }

  l2_df <- data.table::rbindlist(rows[valid_idx])
  cand_map <- stats::setNames(candidates, vapply(candidates, function(x) x$candidate_id, integer(1L)))

  l2_df[, budget := vapply(candidate_id, function(cid) cand_map[[as.character(cid)]]$total_budget, numeric(1L))]
  l2_df[, treated_share := vapply(candidate_id, function(cid) cand_map[[as.character(cid)]]$treated_share, numeric(1L))]
  l2_df[, n_treated := vapply(candidate_id, function(cid) cand_map[[as.character(cid)]]$n_treated, integer(1L))]
  l2_df[, n_clean_donors := vapply(candidate_id, function(cid) cand_map[[as.character(cid)]]$n_clean_donors, integer(1L))]
  l2_df[, n_excluded_donors := vapply(candidate_id, function(cid) cand_map[[as.character(cid)]]$n_excluded_donors, integer(1L))]

  l2_df[, l2_score := mean_placebo_post_rmse * (1.0 + abs_placebo_rel_bias)]
  data.table::setorder(l2_df, l2_score)

  n_keep <- min(as.integer(top_k), nrow(l2_df))
  # Pick best candidate from each distinct n_treated bucket first, then fill remaining by l2_score
  by_size <- l2_df[, .SD[1L], by = n_treated]
  data.table::setorder(by_size, l2_score)
  best_ids <- utils::head(by_size$candidate_id, n_keep)
  if (length(best_ids) < n_keep) {
    rem_ids <- setdiff(l2_df$candidate_id, best_ids)
    best_ids <- c(best_ids, utils::head(rem_ids, n_keep - length(best_ids)))
  }

  list(
    l2_table = l2_df,
    selected_candidates = unname(cand_map[as.character(best_ids)])
  )
}

#' Level 3 Exact Power & MDE Evaluation via `coresynth`
#'
#' @keywords internal
evaluate_candidates_l3 <- function(
    spec,
    selected_candidates,
    windows,
    method = "sdid",
    inf_method = "placebo",
    target_effects = c(0.03, 0.05, 0.08, 0.12),
    alpha = 0.05,
    target_power = 0.80,
    n_boot = 80L,
    workers = 1L,
    seed = 42L) {
  dt <- spec$panel$data
  meta <- spec$panel$unit_meta
  cohorts <- spec$constraints$cohorts
  effects_grid <- sort(unique(c(0.0, target_effects)))

  eval_one_candidate <- function(cand) {
    curve_rows <- vector("list", length(effects_grid))
    null_ses <- numeric()
    null_ests <- numeric()

    for (e_idx in seq_along(effects_grid)) {
      eff <- effects_grid[e_idx]
      win_outs <- lapply(seq_len(nrow(windows)), function(w_idx) {
        w <- windows[w_idx, ]
        c_map <- build_cohort_start_map(cand, meta, cohorts, w$t_post, spec$test_days, spec$cluster_assign)
        df <- build_coresynth_df(dt, cand$treated_units, cand$clean_donors,
                                 w$t_start, w$t_post, w$t_end, lift = eff, cohort_starts = c_map)
        run_coresynth_eval(
          df,
          method = method,
          inf_method = inf_method,
          n_boot = n_boot,
          alpha = alpha,
          run_inf = TRUE,
          seed = seed + w_idx
        )
      })

      pvals <- vapply(win_outs, function(r) r$p_value, numeric(1L))
      ests <- vapply(win_outs, function(r) r$estimate, numeric(1L))
      rel_ests <- vapply(win_outs, function(r) r$rel_estimate, numeric(1L))
      ses <- vapply(win_outs, function(r) r$se, numeric(1L))
      cf_means <- vapply(win_outs, function(r) r$cf_mean, numeric(1L))

      if (eff == 0.0) {
        null_ses <- ses
        null_ests <- rel_ests
        emp_power <- if (all(is.na(pvals))) NA_real_ else mean(pvals < alpha, na.rm = TRUE)
      } else {
        emp_power <- if (all(is.na(pvals))) NA_real_ else mean(pvals < alpha & ests > 0, na.rm = TRUE)
      }

      curve_rows[[e_idx]] <- data.table::data.table(
        candidate_id = cand$candidate_id,
        effect_size = eff,
        empirical_power = emp_power,
        mean_est_rel = mean(rel_ests, na.rm = TRUE),
        mean_est_abs = mean(ests, na.rm = TRUE),
        mean_se_rel = mean(ses / pmax(cf_means, 1e-8), na.rm = TRUE)
      )
    }

    curve_dt <- data.table::rbindlist(curve_rows)

    pos_dt <- curve_dt[effect_size >= 0]
    data.table::setorder(pos_dt, effect_size)
    valid_p <- is.finite(pos_dt$empirical_power)

    mde_emp <- if (!any(valid_p)) {
      Inf
    } else {
      p_sub <- pos_dt$empirical_power[valid_p]
      e_sub <- pos_dt$effect_size[valid_p]
      p_mono <- cummax(p_sub)
      if (max(p_mono) < target_power) {
        Inf
      } else if (min(p_mono) >= target_power) {
        min(e_sub[e_sub > 0])
      } else {
        stats::approx(x = p_mono, y = e_sub, xout = target_power, ties = min)$y
      }
    }

    mean_rel_se <- curve_dt[effect_size == 0.0, mean_se_rel]
    z_crit <- stats::qnorm(1.0 - alpha / 2.0) + stats::qnorm(target_power)
    mde_se <- if (is.finite(mean_rel_se)) z_crit * mean_rel_se else NA_real_
    mde_headline <- if (is.finite(mde_emp)) mde_emp else mde_se

    summary_row <- data.table::data.table(
      candidate_id = cand$candidate_id,
      n_treated = cand$n_treated,
      n_clean_donors = cand$n_clean_donors,
      n_excluded_donors = cand$n_excluded_donors,
      treated_share = cand$treated_share,
      total_budget = cand$total_budget,
      null_false_pos_rate = curve_dt[effect_size == 0.0, empirical_power],
      null_mean_rel_bias = mean(abs(null_ests), na.rm = TRUE),
      mde_empirical = mde_emp,
      mde_se_approx = mde_se,
      mde = mde_headline,
      power_at_min_target = curve_dt[effect_size == min(target_effects), empirical_power],
      power_at_max_target = curve_dt[effect_size == max(target_effects), empirical_power]
    )

    list(
      summary = summary_row,
      curve = curve_dt,
      candidate = cand
    )
  }

  if (workers > 1L) {
    old_plan <- future::plan()
    on.exit(future::plan(old_plan), add = TRUE)
    future::plan(future::multisession, workers = as.integer(workers))
    l3_list <- furrr::future_map(
      selected_candidates,
      eval_one_candidate,
      .options = furrr::furrr_options(seed = seed)
    )
  } else {
    l3_list <- lapply(selected_candidates, eval_one_candidate)
  }

  summary_dt <- data.table::rbindlist(lapply(l3_list, function(x) x$summary))
  curves_dt <- data.table::rbindlist(lapply(l3_list, function(x) x$curve))
  data.table::setorder(summary_dt, mde, total_budget)
  summary_dt[, design_id := seq_len(.N)]
  data.table::setcolorder(summary_dt, c("design_id", setdiff(names(summary_dt), "design_id")))

  id_map <- stats::setNames(summary_dt$design_id, as.character(summary_dt$candidate_id))
  curves_dt[, design_id := unname(id_map[as.character(candidate_id)])]

  ordered_cands <- lapply(summary_dt$candidate_id, function(cid) {
    idx <- which(vapply(l3_list, function(x) x$candidate$candidate_id == cid, logical(1L)))
    cand_obj <- l3_list[[idx]]$candidate
    cand_obj$design_id <- id_map[[as.character(cid)]]
    cand_obj
  })
  names(ordered_cands) <- paste0("design_", summary_dt$design_id)

  list(
    summary_table = summary_dt,
    power_curves = curves_dt,
    candidates = ordered_cands
  )
}
