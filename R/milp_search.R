#' Verify All Hard Business Constraints on a Rounded MILP Incumbent
#'
#' @keywords internal
verify_candidate_constraints <- function(
    x_sel,
    sel_grps,
    treated_idx,
    n_bounds,
    grp_vol,
    tot_vol,
    grp_budget,
    grp_size,
    grp_map,
    meta,
    cons,
    tol_eps = 1e-5) {
  n_g <- length(sel_grps)
  if (n_g < n_bounds[1L] || n_g > n_bounds[2L]) return(FALSE)

  if (!is.null(cons$treated_share)) {
    sh <- sum(grp_vol[sel_grps]) / tot_vol
    if (sh < cons$treated_share[1L] - tol_eps || sh > cons$treated_share[2L] + tol_eps) return(FALSE)
  }

  if (!is.null(cons$max_budget)) {
    if (sum(grp_budget[sel_grps]) > cons$max_budget + tol_eps) return(FALSE)
  }

  if (!is.null(cons$stratify_by)) {
    tol <- cons$stratify_tol + tol_eps
    n_u_treat <- length(treated_idx)
    if (n_u_treat == 0L) return(FALSE)
    for (scol in cons$stratify_by) {
      lvls <- unique(meta[[scol]])
      for (lv in lvls) {
        p_s <- mean(meta[[scol]] == lv)
        p_treat <- mean(meta[[scol]][treated_idx] == lv)
        if (abs(p_treat - p_s) > tol) return(FALSE)
      }
    }
  }
  TRUE
}

#' Generate Feasible, Pre-Trend-Balanced Candidate Designs via MILP (HiGHS)
#'
#' Stage 1 of the 3-stage funnel. Encodes all hard operational constraints
#' (unit/cluster counts, volume share, budget cap, stratification balance,
#' spatial spillover isolation, and forced lists) into a Mixed-Integer Linear
#' Program solved with `highs::highs_solve()`, minimizing L1 imbalance on top
#' SVD pre-trend factors. Uses iterative no-good cuts and count/budget sweeps
#' to generate diverse feasible candidates across the Pareto space.
#'
#' @param spec A `"sd_spec"` object.
#' @param n_candidates Integer number of diverse candidate designs to generate.
#' @param n_svd Integer number of pre-period SVD factors to balance.
#'
#' @return A list of candidate design lists, each containing `treated_units`,
#'   `excluded_donors`, `clean_donors`, `total_budget`, `treated_share`, and
#'   `surrogate_loss`.
#' @keywords internal
generate_milp_candidates <- function(spec, n_candidates = 40L, n_svd = 4L) {
  panel <- spec$panel
  meta <- panel$unit_meta
  dt <- panel$data
  cons <- spec$constraints

  # Build unit x time matrix over historical periods
  wide <- data.table::dcast(dt, unit ~ time_idx, value.var = "y")
  wide <- wide[match(meta$unit, wide$unit)]
  Y_mat <- as.matrix(wide[, -1L, with = FALSE]) # N_u x T

  # Standardize each unit's pre-period trajectory for shape SVD + include relative volume
  row_means <- rowMeans(Y_mat, na.rm = TRUE)
  row_sds <- apply(Y_mat, 1L, stats::sd, na.rm = TRUE)
  row_sds[row_sds < 1e-8] <- 1.0
  Y_std <- sweep(sweep(Y_mat, 1L, row_means, "-"), 1L, row_sds, "/")

  k_svd <- min(as.integer(n_svd), nrow(Y_std) - 1L, ncol(Y_std))
  sv <- svd(Y_std, nu = k_svd, nv = 0L)
  F_unit <- sv$u
  if (ncol(F_unit) > 0L) {
    F_unit <- scale(F_unit)
  }
  vol_std <- as.numeric(scale(meta$mean_y))
  feat_unit <- cbind(F_unit, vol_std) # N_u x K
  feat_unit[!is.finite(feat_unit)] <- 0.0

  # Determine decision level: unit-level or cluster-level
  if (spec$cluster_assign) {
    groups <- unique(meta$cluster)
    grp_map <- lapply(groups, function(g) which(meta$cluster == g))
  } else {
    groups <- meta$unit
    grp_map <- as.list(seq_along(groups))
  }
  N <- length(groups)
  K <- ncol(feat_unit)

  grp_vol <- vapply(grp_map, function(idx) sum(meta$mean_y[idx]), numeric(1L))
  grp_budget <- vapply(grp_map, function(idx) sum(meta$budget[idx]), numeric(1L))
  grp_size <- vapply(grp_map, length, numeric(1L))
  tot_vol <- sum(grp_vol)

  grp_feat <- matrix(0.0, nrow = N, ncol = K)
  for (g in seq_len(N)) {
    idx <- grp_map[[g]]
    grp_feat[g, ] <- colSums(feat_unit[idx, , drop = FALSE])
  }
  pool_feat_mean <- colMeans(feat_unit)

  use_buffer <- !is.null(cons$spillover_adj) && cons$buffer_km > 0
  N_u <- nrow(meta)

  # Decision vector:
  # x[1..N] (binary): group g is treated
  # t_pos[1..K], t_neg[1..K] (continuous >= 0): L1 balance residuals on SVD+volume
  # z[1..N_u] (binary, optional if use_buffer): unit u is excluded from clean donors
  n_z <- if (use_buffer) N_u else 0L
  n_vars <- N + 2L * K + n_z

  base_L <- c(rep(0.0, N), rep(1.0, 2L * K), rep(0.05, n_z))
  lower <- c(rep(0.0, N), rep(0.0, 2L * K), rep(0.0, n_z))
  upper <- c(rep(1.0, N), rep(Inf, 2L * K), rep(1.0, n_z))
  types <- c(rep(2L, N), rep(1L, 2L * K), rep(2L, n_z))

  # Fixed inclusions / exclusions
  if (length(cons$forced_in) > 0L) {
    for (g in seq_len(N)) {
      if (any(meta$unit[grp_map[[g]]] %in% cons$forced_in) || groups[g] %in% cons$forced_in) {
        lower[g] <- 1.0
      }
    }
  }
  if (length(cons$forced_out) > 0L) {
    for (g in seq_len(N)) {
      if (any(meta$unit[grp_map[[g]]] %in% cons$forced_out) || groups[g] %in% cons$forced_out) {
        upper[g] <- 0.0
      }
    }
  }

  rows_A <- list()
  lhs_vec <- numeric()
  rhs_vec <- numeric()

  add_row <- function(row_vals, lhs_val, rhs_val) {
    rows_A[[length(rows_A) + 1L]] <<- row_vals
    lhs_vec <<- c(lhs_vec, lhs_val)
    rhs_vec <<- c(rhs_vec, rhs_val)
  }

  # 1. Treated count constraint (row 1 is always count constraint for optional count cycling)
  n_bounds <- if (!is.null(cons$n_treated)) cons$n_treated else c(1L, max(1L, floor(N / 2)))
  r_cnt <- numeric(n_vars)
  r_cnt[seq_len(N)] <- 1.0
  add_row(r_cnt, n_bounds[1L], n_bounds[2L])

  # 2. Volume share constraint
  if (!is.null(cons$treated_share)) {
    r_vol <- numeric(n_vars)
    r_vol[seq_len(N)] <- grp_vol
    add_row(r_vol, cons$treated_share[1L] * tot_vol, cons$treated_share[2L] * tot_vol)
  }

  # 3. Budget constraint
  if (!is.null(cons$max_budget)) {
    r_bud <- numeric(n_vars)
    r_bud[seq_len(N)] <- grp_budget
    add_row(r_bud, -Inf, cons$max_budget)
  }

  # 4. Stratification balance constraints
  if (!is.null(cons$stratify_by)) {
    tol <- cons$stratify_tol
    for (scol in cons$stratify_by) {
      lvls <- unique(meta[[scol]])
      for (lv in lvls) {
        in_lv_u <- as.numeric(meta[[scol]] == lv)
        p_s <- mean(in_lv_u)
        grp_in_lv <- vapply(grp_map, function(idx) sum(in_lv_u[idx]), numeric(1L))
        r_hi <- numeric(n_vars)
        r_hi[seq_len(N)] <- grp_in_lv - (p_s + tol) * grp_size
        add_row(r_hi, -Inf, 0.0)
        r_lo <- numeric(n_vars)
        r_lo[seq_len(N)] <- grp_in_lv - (p_s - tol) * grp_size
        add_row(r_lo, 0.0, Inf)
      }
    }
  }

  # 5. Feature balance linearization
  for (k in seq_len(K)) {
    r_f <- numeric(n_vars)
    r_f[seq_len(N)] <- grp_feat[, k] - grp_size * pool_feat_mean[k]
    r_f[N + k] <- -1.0
    r_f[N + K + k] <- 1.0
    add_row(r_f, 0.0, 0.0)
  }

  # 6. Spillover buffer constraints
  if (use_buffer) {
    adj <- cons$spillover_adj
    z_offset <- N + 2L * K
    for (u in seq_len(N_u)) {
      for (g in seq_len(N)) {
        idx <- grp_map[[g]]
        if (any(adj[idx, u])) {
          r_z <- numeric(n_vars)
          r_z[z_offset + u] <- 1.0
          r_z[g] <- -1.0
          add_row(r_z, 0.0, Inf)
        }
      }
    }
    r_min_d <- numeric(n_vars)
    r_min_d[(z_offset + 1L):(z_offset + N_u)] <- 1.0
    add_row(r_min_d, -Inf, N_u - cons$min_clean_donors)
  }

  A_mat <- do.call(rbind, rows_A)
  candidates <- list()

  # Sweep across target treated counts when n_bounds[2] > n_bounds[1] to populate Pareto frontier
  count_grid <- seq.int(n_bounds[1L], n_bounds[2L])
  # Small budget weight schedule (from 0 = pure balance to mild budget saving)
  max_b_scale <- max(grp_budget, 1.0)
  budget_penalties <- c(0.0, 0.15, 0.35)

  for (iter in seq_len(n_candidates)) {
    lhs_iter <- lhs_vec
    rhs_iter <- rhs_vec
    L_iter <- base_L

    # On the first pass over count_grid, try pinning each count to explore size/budget trade-offs;
    # fall back to full range [n_bounds[1], n_bounds[2]] if a specific count is infeasible.
    pinned_cnt <- NULL
    if (length(count_grid) > 1L && iter <= length(count_grid) * 2L) {
      pinned_cnt <- count_grid[((iter - 1L) %% length(count_grid)) + 1L]
      lhs_iter[1L] <- pinned_cnt
      rhs_iter[1L] <- pinned_cnt
    }
    b_pen <- budget_penalties[((iter - 1L) %% length(budget_penalties)) + 1L]
    if (b_pen > 0) {
      L_iter[seq_len(N)] <- b_pen * (grp_budget / max_b_scale)
    }

    res <- highs::highs_solve(
      L = L_iter,
      lower = lower,
      upper = upper,
      A = A_mat,
      lhs = lhs_iter,
      rhs = rhs_iter,
      types = types,
      control = highs::highs_control(
        log_to_console = FALSE,
        time_limit = 0.4,
        mip_rel_gap = 0.05
      )
    )
    sol <- res$primal_solution
    has_incumbent <- !is.null(sol) && length(sol) == n_vars && all(is.finite(sol)) &&
      (res$status_message %in% c("Optimal", "Time limit reached") || res$status %in% c(7L, 0L, 13L))

    # If pinned count was infeasible, retry with full [n_bounds[1], n_bounds[2]]
    if (!has_incumbent && !is.null(pinned_cnt)) {
      res <- highs::highs_solve(
        L = L_iter,
        lower = lower,
        upper = upper,
        A = A_mat,
        lhs = lhs_vec,
        rhs = rhs_vec,
        types = types,
        control = highs::highs_control(
          log_to_console = FALSE,
          time_limit = 0.4,
          mip_rel_gap = 0.05
        )
      )
      sol <- res$primal_solution
      has_incumbent <- !is.null(sol) && length(sol) == n_vars && all(is.finite(sol)) &&
        (res$status_message %in% c("Optimal", "Time limit reached") || res$status %in% c(7L, 0L, 13L))
    }

    if (!has_incumbent) {
      if (iter == 1L && length(candidates) == 0L) {
        stop("No feasible design satisfies all constraints. Relax budget, treated_share, or stratification.", call. = FALSE)
      }
      if (!is.null(pinned_cnt)) next else break
    }

    x_sel <- as.integer(round(sol[seq_len(N)]))
    sel_grps <- which(x_sel == 1L)
    if (length(sel_grps) == 0L) break

    treated_idx <- sort(unlist(grp_map[sel_grps]))
    treated_units <- meta$unit[treated_idx]

    is_valid <- verify_candidate_constraints(
      x_sel = x_sel, sel_grps = sel_grps, treated_idx = treated_idx,
      n_bounds = n_bounds, grp_vol = grp_vol, tot_vol = tot_vol,
      grp_budget = grp_budget, grp_size = grp_size, grp_map = grp_map,
      meta = meta, cons = cons
    )

    if (use_buffer) {
      adj <- cons$spillover_adj
      near_any <- apply(adj[treated_idx, , drop = FALSE], 2L, any)
      excluded_donors <- setdiff(meta$unit[near_any], treated_units)
    } else {
      excluded_donors <- character(0)
    }
    clean_donors <- setdiff(meta$unit, c(treated_units, excluded_donors))

    if (is_valid && length(clean_donors) >= cons$min_clean_donors) {
      candidates[[length(candidates) + 1L]] <- list(
        candidate_id = length(candidates) + 1L,
        treated_units = treated_units,
        treated_clusters = groups[sel_grps],
        excluded_donors = excluded_donors,
        clean_donors = clean_donors,
        n_treated = length(treated_units),
        n_treated_groups = length(sel_grps),
        n_clean_donors = length(clean_donors),
        n_excluded_donors = length(excluded_donors),
        total_budget = sum(meta$budget[treated_idx]),
        treated_share = sum(meta$mean_y[treated_idx]) / sum(meta$mean_y),
        surrogate_loss = sum(sol[(N + 1L):(N + 2L * K)])
      )
    }

    # No-good cut to forbid identical selection
    r_cut <- numeric(n_vars)
    r_cut[seq_len(N)] <- ifelse(x_sel == 1L, 1.0, -1.0)
    A_mat <- rbind(A_mat, r_cut)
    lhs_vec <- c(lhs_vec, -Inf)
    rhs_vec <- c(rhs_vec, sum(x_sel) - 1.0)
  }

  if (length(candidates) == 0L) {
    stop("MILP could not find any valid candidates with sufficient clean donors.", call. = FALSE)
  }
  candidates
}
