#' Initialize an Experiment Design Specification
#'
#' Configures the pre-treatment training length, test window length, and
#' assignment granularity (unit-level vs. cluster-level) on top of a `sd_panel`.
#'
#' @param panel A `"sd_panel"` object produced by [prep_panel()].
#' @param train_days Integer number of pre-treatment periods per evaluation window.
#' @param test_days Integer number of post-treatment (test) periods per window.
#' @param cluster_assign Logical. If `TRUE`, assignment is made at the cluster
#'   level (all units in the same cluster enter treatment or control together).
#'   Defaults to `FALSE`.
#'
#' @return An object of class `"sd_spec"`.
#' @export
design_spec <- function(
    panel,
    train_days = 60L,
    test_days = 14L,
    cluster_assign = FALSE) {
  if (!inherits(panel, "sd_panel")) {
    stop("`panel` must be a 'sd_panel' object from prep_panel().", call. = FALSE)
  }
  train_days <- as.integer(train_days)
  test_days <- as.integer(test_days)
  if (train_days < 5L || test_days < 2L) {
    stop("`train_days` must be >= 5 and `test_days` >= 2.", call. = FALSE)
  }
  if (train_days + test_days > panel$n_times) {
    stop(
      sprintf("`train_days + test_days` (%d) exceeds available periods (%d).",
              train_days + test_days, panel$n_times),
      call. = FALSE
    )
  }

  structure(
    list(
      panel = panel,
      train_days = train_days,
      test_days = test_days,
      cluster_assign = isTRUE(cluster_assign),
      constraints = list(
        n_treated = NULL,
        treated_share = NULL,
        max_budget = NULL,
        stratify_by = NULL,
        stratify_tol = 0.10,
        spillover_adj = NULL,
        buffer_km = 0,
        forced_in = character(0),
        forced_out = character(0),
        cohorts = NULL,
        min_clean_donors = 4L
      )
    ),
    class = "sd_spec"
  )
}

#' Add Operational & Business Constraints to an Experiment Design Specification
#'
#' Attaches hard operational constraints (treated count, volume share, budget
#' cap, stratification balance, spatial spillover buffer, forced inclusion /
#' exclusion lists, and staggered rollout cohort sizes) to a `"sd_spec"`.
#'
#' @param spec A `"sd_spec"` object from [design_spec()].
#' @param n_treated Integer or length-2 integer vector `c(min, max)` specifying
#'   the allowed number of treated units (or clusters when `cluster_assign = TRUE`).
#' @param treated_share Optional length-2 numeric vector `c(min, max)` in `(0, 1)`
#'   bounding the treated arm's share of total baseline outcome volume.
#' @param max_budget Optional numeric scalar capping total treated unit budget.
#' @param stratify_by Optional character vector of stratification columns present
#'   in `panel$unit_meta`.
#' @param stratify_tol Numeric tolerance in `(0, 0.5)` for stratum proportion
#'   deviation relative to the overall pool. Defaults to `0.10`.
#' @param spillover_dist Optional symmetric distance matrix (with unit IDs as
#'   rownames/colnames) or long data.frame `(unit_1, unit_2, dist_km)`.
#' @param buffer_km Numeric scalar `>= 0`. Control units within `buffer_km` of
#'   any treated unit are excluded from the donor pool during estimation to
#'   prevent spatial spillover contamination.
#' @param forced_in Character vector of unit IDs (or cluster IDs) forced into treatment.
#' @param forced_out Character vector of unit IDs (or cluster IDs) forced to stay untreated.
#' @param cohorts Optional integer vector specifying staggered rollout wave sizes
#'   (e.g. `c(5, 5)` for two waves of 5 units each). Total `sum(cohorts)` must lie
#'   within `n_treated` if both are supplied.
#' @param min_clean_donors Minimum number of uncontaminated donor units required
#'   after buffer isolation. Defaults to `4L`.
#'
#' @return Updated `"sd_spec"` object.
#' @export
add_constraints <- function(
    spec,
    n_treated = NULL,
    treated_share = NULL,
    max_budget = NULL,
    stratify_by = NULL,
    stratify_tol = 0.10,
    spillover_dist = NULL,
    buffer_km = 0,
    forced_in = NULL,
    forced_out = NULL,
    cohorts = NULL,
    min_clean_donors = 4L) {
  if (!inherits(spec, "sd_spec")) {
    stop("`spec` must be a 'sd_spec' object.", call. = FALSE)
  }

  units_all <- spec$panel$unit_meta$unit
  if (!is.null(n_treated)) {
    if (length(n_treated) == 1L) n_treated <- c(n_treated, n_treated)
    n_treated <- as.integer(n_treated)
    if (length(n_treated) != 2L || n_treated[1L] < 1L || n_treated[1L] > n_treated[2L]) {
      stop("`n_treated` must be a positive integer or c(min, max).", call. = FALSE)
    }
  }

  if (!is.null(cohorts)) {
    cohorts <- as.integer(cohorts)
    if (any(cohorts < 1L)) {
      stop("All elements of `cohorts` must be >= 1.", call. = FALSE)
    }
    tot_coh <- sum(cohorts)
    if (is.null(n_treated)) {
      n_treated <- c(tot_coh, tot_coh)
    } else if (tot_coh < n_treated[1L] || tot_coh > n_treated[2L]) {
      stop("`sum(cohorts)` must fall inside `n_treated` bounds.", call. = FALSE)
    }
  }

  if (!is.null(treated_share)) {
    if (length(treated_share) != 2L || treated_share[1L] < 0 || treated_share[2L] > 1 ||
        treated_share[1L] > treated_share[2L]) {
      stop("`treated_share` must be c(min, max) within [0, 1].", call. = FALSE)
    }
  }

  if (!is.null(stratify_by)) {
    miss_s <- setdiff(stratify_by, names(spec$panel$unit_meta))
    if (length(miss_s) > 0L) {
      stop("Stratify column(s) not found in panel metadata: ", paste(miss_s, collapse = ", "), call. = FALSE)
    }
  }

  forced_in <- if (is.null(forced_in)) character(0) else intersect(as.character(forced_in), units_all)
  forced_out <- if (is.null(forced_out)) character(0) else intersect(as.character(forced_out), units_all)
  if (length(intersect(forced_in, forced_out)) > 0L) {
    stop("`forced_in` and `forced_out` cannot overlap.", call. = FALSE)
  }

  # Normalize spillover adjacency matrix (logical N x N: TRUE if unit j is within buffer_km of unit i)
  spillover_adj <- NULL
  if (!is.null(spillover_dist) && buffer_km > 0) {
    n_u <- length(units_all)
    adj <- matrix(FALSE, nrow = n_u, ncol = n_u, dimnames = list(units_all, units_all))
    if (is.matrix(spillover_dist)) {
      common <- intersect(units_all, rownames(spillover_dist))
      sub_m <- spillover_dist[common, common, drop = FALSE]
      adj[common, common] <- (sub_m <= buffer_km)
    } else if (is.data.frame(spillover_dist) && ncol(spillover_dist) >= 3L) {
      df_d <- spillover_dist
      u1 <- as.character(df_d[[1L]])
      u2 <- as.character(df_d[[2L]])
      dk <- as.numeric(df_d[[3L]])
      hit <- which(dk <= buffer_km & u1 %in% units_all & u2 %in% units_all)
      for (idx in hit) {
        adj[u1[idx], u2[idx]] <- TRUE
        adj[u2[idx], u1[idx]] <- TRUE
      }
    } else {
      stop("`spillover_dist` must be a symmetric distance matrix or 3-col data.frame(u1, u2, dist_km).", call. = FALSE)
    }
    diag(adj) <- TRUE
    spillover_adj <- adj
  }

  spec$constraints <- list(
    n_treated = n_treated,
    treated_share = treated_share,
    max_budget = max_budget,
    stratify_by = stratify_by,
    stratify_tol = stratify_tol,
    spillover_adj = spillover_adj,
    buffer_km = buffer_km,
    forced_in = forced_in,
    forced_out = forced_out,
    cohorts = cohorts,
    min_clean_donors = as.integer(min_clean_donors)
  )
  spec
}

#' @export
print.sd_spec <- function(x, ...) {
  c_list <- x$constraints
  cat("<sd_spec>\n")
  cat(sprintf("  Window: %d train periods -> %d test periods\n", x$train_days, x$test_days))
  cat(sprintf("  Assignment: %s\n", if (x$cluster_assign) "Cluster-level" else "Unit-level"))
  if (!is.null(c_list$n_treated)) {
    cat(sprintf("  n_treated: [%d, %d]\n", c_list$n_treated[1L], c_list$n_treated[2L]))
  }
  if (!is.null(c_list$treated_share)) {
    cat(sprintf("  treated_share: [%.1f%%, %.1f%%]\n",
                100 * c_list$treated_share[1L], 100 * c_list$treated_share[2L]))
  }
  if (!is.null(c_list$max_budget)) {
    cat(sprintf("  max_budget: %.2f\n", c_list$max_budget))
  }
  if (!is.null(c_list$stratify_by)) {
    cat(sprintf("  stratify_by: %s (tol=%.2f)\n",
                paste(c_list$stratify_by, collapse = ", "), c_list$stratify_tol))
  }
  if (!is.null(c_list$spillover_adj)) {
    cat(sprintf("  spillover buffer: %.2f km\n", c_list$buffer_km))
  }
  if (!is.null(c_list$cohorts)) {
    cat(sprintf("  staggered cohorts: %s\n", paste(c_list$cohorts, collapse = " -> ")))
  }
  invisible(x)
}
