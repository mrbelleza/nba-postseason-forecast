library(dplyr)
library(ggplot2)
library(arrow)

# Computes single-slate probability shifts between consecutive forecast snapshots and plots top movers
plot_nba_daily_movers <- function(curr_path = "data/processed/postseason_forecast_calibrated.parquet",
                                  prev_path = "data/processed/postseason_forecast_prev.parquet",
                                  min_shift = 1.0,
                                  out_path  = NULL) {
  if (!file.exists(prev_path)) {
    stop("Previous forecast snapshot not found at: ", prev_path,
         "\nSave yesterday's forecast to 'postseason_forecast_prev.parquet' before overwriting.")
  }
  
  curr_df <- read_parquet(curr_path)
  prev_df <- read_parquet(prev_path) |>
    select(
      conference, team_abbr,
      prev_date      = as_of_date,
      wins_prev      = wins_current,
      losses_prev    = losses_current,
      proj_wins_prev = proj_wins_mean,
      prob_prev      = prob_postseason
    )
  
  movers_df <- curr_df |>
    left_join(prev_df, by = c("conference", "team_abbr")) |>
    mutate(
      delta_wins = proj_wins_mean - proj_wins_prev,
      delta_prob = (prob_postseason - prob_prev) * 100
    ) |>
    filter(abs(delta_prob) >= min_shift) |>
    arrange(desc(abs(delta_prob)))
  
  if (nrow(movers_df) == 0) {
    message("No teams shifted by >= ", min_shift, " percentage points.")
    return(invisible(NULL))
  }
  
  curr_date <- max(curr_df$as_of_date)
  prev_date <- max(prev_df$prev_date)
  
  if (is.null(out_path)) {
    out_path <- sprintf("nba_postseason_movers_%s.png", format(curr_date, "%Y%m%d"))
  }
  
  plot_data <- movers_df |>
    mutate(
      label_team = sprintf("%s (%s)", team_abbr, conference),
      label_team = reorder(label_team, delta_prob),
      direction  = ifelse(delta_prob >= 0, "Gain", "Drop"),
      val_label  = sprintf("%+.1f%%", delta_prob)
    )
  
  # Dynamic x-axis padding so text labels never clip at the chart borders
  x_min <- min(plot_data$delta_prob) - 5
  x_max <- max(plot_data$delta_prob) + 5
  
  p <- ggplot(plot_data, aes(x = delta_prob, y = label_team, fill = direction)) +
    geom_col(width = 0.65, show.legend = FALSE) +
    geom_vline(xintercept = 0, color = "#334155", linewidth = 0.5) +
    geom_text(
      aes(
        label = val_label,
        hjust = ifelse(delta_prob >= 0, -0.15, 1.15)
      ),
      size = 3.5, fontface = "bold", color = "#1e293b"
    ) +
    scale_fill_manual(values = c("Gain" = "#0f766e", "Drop" = "#dc2626")) +
    scale_x_continuous(
      limits = c(x_min, x_max),
      labels = function(x) sprintf("%+d%%", round(x))
    ) +
    labs(
      title    = "2026-27 NBA Postseason Odds: Overnight Movers",
      subtitle = sprintf(
        "Change in Top-10 qualification probability (%s vs. %s | Teams shifting >= %.1f pp)",
        format(prev_date, "%b %d"), format(curr_date, "%b %d, %Y"), min_shift
      ),
      x        = "Probability Shift (Percentage Points)",
      y        = NULL,
      caption  = "100,000 Monte Carlo simulations | Data: hoopR"
    ) +
    theme_minimal(base_size = 11) +
    theme(
      panel.grid.minor   = element_blank(),
      panel.grid.major.y = element_blank(),
      plot.title         = element_text(face = "bold", size = 13),
      plot.subtitle      = element_text(color = "#475569", size = 9.5),
      plot.caption       = element_text(color = "#64748b", size = 8, margin = margin(t = 10))
    )
  
  ggsave(out_path, plot = p, width = 9, height = 5, dpi = 300, bg = "white")
  invisible(list(movers = movers_df, plot = p))
}

if (sys.nframe() == 0) {
  plot_nba_daily_movers()
}