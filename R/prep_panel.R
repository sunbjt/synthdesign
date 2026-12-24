#' Prepare and Validate a Balanced Panel for Pre-Experiment Design
#'
#' Standardizes panel columns, filters out non-like-for-like (LFL) units with
#' excessive inactive/zero days (prior to any cluster aggregation so newly
#' opened or closed stores do not distort cluster totals), optionally excludes
#' anomalous dates (e.g. major holidays), and preserves unit metadata (budget,
#' strata, cluster mapping).
#'
#' @param data A data.frame or data.table in long format (one row per unit x time).
#' @param unit Character name of the cross-sectional unit ID column (e.g. `"store_id"`).
#' @param time Character name of the time column (Date, POSIXct, or integer/numeric).
#' @param outcome Character name of the numeric KPI column (e.g. `"gmv"`).
#' @param cluster Optional character name of a higher-level cluster column
#'   (e.g. `"city_id"`). Used when cluster-level assignment or reporting is desired.
#' @param budget_col Optional character name of a numeric unit-level cost column
#'   (if time-varying, averaged per unit over the pre-period; if static, taken per unit).
#' @param stratify_cols Optional character vector of categorical metadata columns
#'   (e.g. `c("city_tier", "store_type")`).
#' @param exclude_dates Optional vector of dates/time values to exclude from the
#'   historical baseline (e.g. major one-off promotions).
#' @param min_active_rate Numeric in `[0, 1]`. Minimum fraction of non-missing,
#'   strictly positive (`> 0`) outcome periods required for a unit to be kept as
#'   a valid LFL unit. Defaults to `0.95`.
#' @param aggregate_to_cluster Logical. If `TRUE` and `cluster` is provided,
#'   aggregates surviving LFL units to the cluster level (`sum`). Defaults to `FALSE`.
#'
#' @return An object of class `"sd_panel"`.
#' @export
prep_panel <- function(
    data,
    unit,
    time,
    outcome,
    cluster = NULL,
    budget_col = NULL,
    stratify_cols = NULL,
    exclude_dates = NULL,
    min_active_rate = 0.95,
    aggregate_to_cluster = FALSE) {
  if (!is.data.frame(data)) {
    stop("`data` must be a data.frame or data.table.", call. = FALSE)
  }
  dt <- data.table::as.data.table(data.table::copy(data))

  req_cols <- c(unit, time, outcome, cluster, budget_col, stratify_cols)
  missing_cols <- setdiff(req_cols, names(dt))
  if (length(missing_cols) > 0L) {
    stop("Missing column(s) in `data`: ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }

  # Standardize core columns
  dt[, .unit := as.character(get(unit))]
  raw_time <- dt[[time]]
  if (inherits(raw_time, "POSIXt")) {
    dt[, .time := as.Date(get(time))]
  } else {
    dt[, .time := get(time)]
  }
  dt[, .y := as.numeric(get(outcome))]

  if (!is.null(exclude_dates) && length(exclude_dates) > 0L) {
    ex_vals <- if (inherits(dt$.time, "Date")) as.Date(exclude_dates) else exclude_dates
    dt <- dt[!(dt$.time %in% ex_vals)]
  }

  if (nrow(dt) == 0L) {
    stop("No rows remain after `exclude_dates` filtering.", call. = FALSE)
  }

  # Check duplicate (unit, time)
  if (anyDuplicated(dt, by = c(".unit", ".time")) > 0L) {
    stop("Duplicate (unit, time) rows detected. Aggregate or deduplicate first.", call. = FALSE)
  }

  all_times <- sort(unique(dt$.time))
  n_times <- length(all_times)

  # LFL filtering BEFORE optional cluster aggregation so openings/closures don't bias clusters
  unit_stats <- dt[, .(
    n_rows = .N,
    n_active = sum(!is.na(.y) & is.finite(.y) & .y > 0)
  ), by = .unit]
  unit_stats[, active_rate := n_active / n_times]

  kept_units <- unit_stats[n_rows == n_times & active_rate >= min_active_rate, .unit]
  dropped_units <- setdiff(unit_stats$.unit, kept_units)

  if (length(kept_units) < 4L) {
    stop(
      sprintf("Only %d units passed LFL filtering (need >= 4). Try lowering `min_active_rate`.", length(kept_units)),
      call. = FALSE
    )
  }

  dt <- dt[.unit %in% kept_units]

  if (!is.null(cluster)) {
    dt[, .cluster := as.character(get(cluster))]
  } else {
    dt[, .cluster := .unit]
  }

  # Optional cluster aggregation on clean LFL units
  if (!is.null(cluster) && isTRUE(aggregate_to_cluster)) {
    agg_dt <- dt[, .(
      .y = sum(.y, na.rm = TRUE)
    ), by = .(.unit = .cluster, .time)]

    meta_parts <- list()
    if (!is.null(budget_col)) {
      # Average daily cluster budget across periods (sum across member units)
      b_dt <- dt[, .(.budget_tmp = sum(as.numeric(get(budget_col)), na.rm = TRUE) / n_times), by = .(.unit = .cluster)]
      meta_parts$budget <- b_dt
    }
    if (!is.null(stratify_cols)) {
      s_dt <- dt[, lapply(.SD, function(x) as.character(x[1L])), by = .(.unit = .cluster), .SDcols = stratify_cols]
      meta_parts$strata <- s_dt
    }
    dt <- agg_dt
    dt[, .cluster := .unit]
    if (!is.null(meta_parts$budget)) {
      dt <- merge(dt, meta_parts$budget, by = ".unit", all.x = TRUE)
      data.table::setnames(dt, ".budget_tmp", budget_col)
    }
    if (!is.null(meta_parts$strata)) {
      dt <- merge(dt, meta_parts$strata, by = ".unit", all.x = TRUE)
    }
    if (data.table::uniqueN(dt$.unit) < 4L) {
      stop("Fewer than 4 clusters remain after LFL filtering and cluster aggregation.", call. = FALSE)
    }
  }

  data.table::setorder(dt, .unit, .time)

  # Integer sequential time index for coresynth & rolling window slicing
  time_map <- data.table::data.table(.time = all_times, .time_idx = seq_len(n_times))
  dt <- merge(dt, time_map, by = ".time", all.x = TRUE)
  data.table::setorder(dt, .unit, .time_idx)

  # Build clean unit metadata table
  unit_meta <- dt[, .(
    cluster = .cluster[1L],
    mean_y = mean(.y, na.rm = TRUE),
    total_y = sum(.y, na.rm = TRUE),
    sd_y = stats::sd(.y, na.rm = TRUE)
  ), by = .unit]
  data.table::setnames(unit_meta, ".unit", "unit")

  if (!is.null(budget_col)) {
    b_meta <- dt[, .(budget = mean(as.numeric(get(budget_col)), na.rm = TRUE)), by = .(.unit)]
    data.table::setnames(b_meta, ".unit", "unit")
    unit_meta <- merge(unit_meta, b_meta, by = "unit", all.x = TRUE)
  } else {
    unit_meta[, budget := 1.0]
  }

  if (!is.null(stratify_cols)) {
    s_meta <- dt[, lapply(.SD, function(x) as.character(x[1L])), by = .(.unit), .SDcols = stratify_cols]
    data.table::setnames(s_meta, ".unit", "unit")
    unit_meta <- merge(unit_meta, s_meta, by = "unit", all.x = TRUE)
  }

  data.table::setorder(unit_meta, unit)

  structure(
    list(
      data = dt[, .(unit = .unit, time = .time, time_idx = .time_idx, y = .y, cluster = .cluster)],
      unit_meta = unit_meta,
      time_map = time_map,
      dropped_units = dropped_units,
      col_map = list(
        unit = unit,
        time = time,
        outcome = outcome,
        cluster = cluster,
        budget_col = budget_col,
        stratify_cols = stratify_cols,
        aggregate_to_cluster = isTRUE(aggregate_to_cluster)
      ),
      n_units = nrow(unit_meta),
      n_times = n_times
    ),
    class = "sd_panel"
  )
}

#' @export
print.sd_panel <- function(x, ...) {
  cat("<sd_panel>\n")
  cat(sprintf("  Units (LFL): %d (dropped %d raw units)\n", x$n_units, length(x$dropped_units)))
  cat(sprintf("  Time periods: %d (%s to %s)\n",
              x$n_times, as.character(min(x$time_map$.time)), as.character(max(x$time_map$.time))))
  if (!is.null(x$col_map$cluster)) {
    cat(sprintf("  Clusters: %d (%s%s)\n",
                data.table::uniqueN(x$unit_meta$cluster),
                x$col_map$cluster,
                if (isTRUE(x$col_map$aggregate_to_cluster)) ", aggregated" else ""))
  }
  if (!is.null(x$col_map$stratify_cols)) {
    cat(sprintf("  Strata cols: %s\n", paste(x$col_map$stratify_cols, collapse = ", ")))
  }
  invisible(x)
}
