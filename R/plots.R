#' Plot Design Search Results (Pareto Frontier, Empirical Power Curve, Null Bias)
#'
#' @param x A `"sd_result"` object from [search_designs()].
#' @param type Character plot type: `"frontier"` (budget vs. MDE Pareto trade-off),
#'   `"power"` (empirical power curve across effect sizes), or `"screening"`
#'   (Level 2 placebo RMSE vs. null relative bias).
#' @param design_id Integer design ID to highlight for `type = "power"`.
#' @param ... Unused.
#'
#' @return A `ggplot2` object.
#' @export
plot.sd_result <- function(x, type = c("frontier", "power", "screening"), design_id = 1L, ...) {
  type <- match.arg(type)

  if (type == "frontier") {
    df <- as.data.frame(x$summary_table)
    df$mde_pct <- 100 * df$mde
    df$pareto_label <- ifelse(df$pareto_optimal, "Pareto Optimal", "Dominated")
    p <- ggplot2::ggplot(df, ggplot2::aes(x = total_budget, y = mde_pct, color = pareto_label)) +
      ggplot2::geom_point(ggplot2::aes(size = n_treated), alpha = 0.85) +
      ggplot2::geom_text(
        ggplot2::aes(label = paste0("#", design_id)),
        vjust = -1.0, size = 3.3, check_overlap = TRUE, show.legend = FALSE
      ) +
      ggplot2::scale_color_manual(values = c("Pareto Optimal" = "#1f77b4", "Dominated" = "#999999")) +
      ggplot2::labs(
        title = sprintf("Business-Constrained Pareto Frontier (coresynth: %s)", toupper(x$settings$method)),
        subtitle = sprintf("Target Power: %.0f%% | Alpha: %.2f | %d Historical Windows",
                           100 * x$settings$target_power, x$settings$alpha, x$settings$n_windows),
        x = "Total Treated Budget",
        y = "Minimum Detectable Effect (MDE, %)",
        color = "Status",
        size = "Treated Units"
      ) +
      ggplot2::theme_minimal(base_size = 12)
    return(p)
  }

  if (type == "power") {
    did_val <- as.integer(design_id)
    sub_c <- as.data.frame(x$power_curves[design_id == did_val])
    if (nrow(sub_c) == 0L) {
      stop("design_id not found in power_curves.", call. = FALSE)
    }
    row_s <- x$summary_table[design_id == did_val]
    mde_val <- 100 * row_s$mde[1L]
    tgt_p <- 100 * x$settings$target_power

    sub_c$eff_pct <- 100 * sub_c$effect_size
    sub_c$pwr_pct <- 100 * sub_c$empirical_power

    p <- ggplot2::ggplot(sub_c, ggplot2::aes(x = eff_pct, y = pwr_pct)) +
      ggplot2::geom_line(color = "#1f77b4", linewidth = 1.1) +
      ggplot2::geom_point(color = "#1f77b4", size = 2.8) +
      ggplot2::geom_hline(yintercept = tgt_p, linetype = "dashed", color = "#d62728") +
      ggplot2::labs(
        title = sprintf("Empirical Power Curve - Design #%d (coresynth: %s)",
                        did_val, toupper(x$settings$method)),
        subtitle = sprintf("Treated: %d | Clean Donors: %d | MDE@%.0f%%: %s | Budget: %.0f",
                           row_s$n_treated[1L], row_s$n_clean_donors[1L], tgt_p,
                           ifelse(is.finite(mde_val), sprintf("%.2f%%", mde_val), ">grid"),
                           row_s$total_budget[1L]),
        x = "Injected Relative Lift (%)",
        y = "Empirical Detection Power (%)"
      ) +
      ggplot2::coord_cartesian(ylim = c(0, 105)) +
      ggplot2::theme_minimal(base_size = 12)

    if (is.finite(mde_val)) {
      p <- p + ggplot2::geom_vline(xintercept = mde_val, linetype = "dotted", color = "#2ca02c", linewidth = 0.9)
    }
    return(p)
  }

  # type == "screening"
  l2_df <- as.data.frame(x$l2_screening)
  l2_df$selected <- l2_df$candidate_id %in% x$summary_table$candidate_id
  p <- ggplot2::ggplot(l2_df, ggplot2::aes(x = mean_placebo_post_rmse, y = 100 * abs_placebo_rel_bias, color = selected)) +
    ggplot2::geom_point(size = 2.6, alpha = 0.85) +
    ggplot2::scale_color_manual(values = c("TRUE" = "#ff7f0e", "FALSE" = "#7f7f7f")) +
    ggplot2::labs(
      title = "Level 2 Fast Screening: Placebo Post-RMSE vs. Null Bias",
      subtitle = "Highlighted candidates promoted to Level 3 full inference",
      x = "Mean Placebo Post-Period RMSE",
      y = "Mean Absolute Null Relative Bias (%)",
      color = "Promoted to L3"
    ) +
    ggplot2::theme_minimal(base_size = 12)
  p
}
