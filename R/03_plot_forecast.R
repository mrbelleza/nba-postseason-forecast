library(dplyr)
library(ggplot2)
library(arrow)

# Plots projected win intervals (P10-P90) and Top-10 postseason probabilities by conference
plot_nba_postseason_forecast <- function(forecast_path = "data/processed/postseason_forecast_calibrated.parquet",
                                         out_path      = NULL) {
  df <- read_parquet(forecast_path) |>
    group_by(conference) |>
    arrange(desc(prob_postseason), desc(proj_wins_mean)) |>
    mutate(
      rank_conf  = row_number(),
      team_label = sprintf("%2d. %s (%d-%d)", rank_conf, team_abbr, wins_current, losses_current),
      team_label = factor(team_label, levels = rev(team_label)),
      prob_label = sprintf("%.1f%%", prob_postseason * 100),
      tier_group = case_when(
        rank_conf <= 6  ~ "Top 6 (Direct Playoffs)",
        rank_conf <= 10 ~ "Seeds 7-10 (Play-In Zone)",
        TRUE            ~ "Lottery / Eliminated"
      ),
      tier_group = factor(
        tier_group,
        levels = c("Top 6 (Direct Playoffs)", "Seeds 7-10 (Play-In Zone)", "Lottery / Eliminated")
      )
    ) |>
    ungroup()
  
  max_date <- max(df$as_of_date)
  as_of    <- format(max_date, "%b %d, %Y")
  
  if (is.null(out_path)) {
    out_path <- sprintf("nba_postseason_forecast_%s.png", format(max_date, "%Y%m%d"))
  }
  
  p <- ggplot(df, aes(y = team_label)) +
    # Dashed horizontal line marking the 10th-seed Play-In cutoff
    geom_hline(yintercept = 5.5, linetype = "dashed", color = "#64748b", linewidth = 0.5) +
    # P10 - P90 confidence interval segment
    geom_segment(
      aes(x = proj_wins_p10, xend = proj_wins_p90, yend = team_label, color = tier_group),
      linewidth = 2.6, alpha = 0.35
    ) +
    # Mean projected regular-season wins
    geom_point(aes(x = proj_wins_mean, color = tier_group), size = 3.2) +
    # Right-aligned postseason qualification probability label
    geom_text(
      aes(x = 67.5, label = prob_label, color = tier_group),
      hjust = 1, size = 3.1, fontface = "bold",
      show.legend = FALSE
    ) +
    facet_wrap(~ conference, scales = "free_y") +
    scale_color_manual(
      values = c(
        "Top 6 (Direct Playoffs)"   = "#0f766e",
        "Seeds 7-10 (Play-In Zone)" = "#d97706",
        "Lottery / Eliminated"      = "#94a3b8"
      )
    ) +
    scale_x_continuous(limits = c(10, 68), breaks = seq(15, 60, by = 15)) +
    labs(
      title    = "2026-27 NBA Postseason Forecast (Play-In + Playoffs)",
      subtitle = sprintf("100,000 Monte Carlo simulations | Projected Wins (Mean & P10-P90) and Top-10 Probability as of %s", as_of),
      x        = "Projected Regular Season Wins (82 Games)",
      y        = NULL,
      color    = NULL,
      caption  = "Model: Exponentially-weighted Ridge Net Rating (lambda = 0.035, gamma = 5.0, tanh cap = 15) + Official NBA Tiebreakers | Data: hoopR"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      legend.position    = "top",
      panel.grid.minor   = element_blank(),
      panel.grid.major.y = element_line(color = "#f1f5f9"),
      strip.text         = element_text(face = "bold", size = 12),
      plot.title         = element_text(face = "bold", size = 14),
      plot.subtitle      = element_text(color = "#475569", size = 9.5),
      plot.caption       = element_text(color = "#64748b", size = 8, margin = margin(t = 10))
    )
  
  ggsave(out_path, plot = p, width = 12, height = 7, dpi = 300, bg = "white")
  invisible(p)
}

if (sys.nframe() == 0) {
  plot_nba_postseason_forecast()
}