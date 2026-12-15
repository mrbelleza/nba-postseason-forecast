library(dplyr)
library(arrow)

# Estimates latent team strength (SOS-adjusted Net Rating) via time-decayed Ridge regression
estimate_team_ratings <- function(games_df,
                                  teams_df,
                                  decay_lambda = 0.035, # ~19.8-day half-life (calibrated via Log-Loss)
                                  ridge_gamma  = 5.0,   # Bayesian shrinkage toward league-average zero
                                  garbage_cap  = 15.0) { # Smooth tanh cap to dampen garbage-time noise
  n_games <- nrow(games_df)
  n_teams <- nrow(teams_df)
  
  # Build design matrix X (n_games x 31): [team_1 ... team_30, home_court]
  X <- matrix(0, nrow = n_games, ncol = n_teams + 1)
  X[cbind(seq_len(n_games), games_df$home_idx)] <-  1
  X[cbind(seq_len(n_games), games_df$away_idx)] <- -1
  X[, n_teams + 1] <- 1
  
  # Apply smooth hyperbolic tangent dampening to extreme blowout margins
  y_raw   <- games_df$net_rating_home
  y_clean <- if (is.finite(garbage_cap)) garbage_cap * tanh(y_raw / garbage_cap) else y_raw
  
  # Compute exponential time-decay weights relative to the most recent game date
  ref_date <- max(games_df$game_date)
  days_ago <- as.numeric(ref_date - games_df$game_date)
  weights  <- exp(-decay_lambda * days_ago)
  
  # Solve weighted Ridge normal equations: (X'WX + P) * beta = X'Wy
  Xw   <- X * weights
  XtWX <- crossprod(Xw, X)
  XtWy <- crossprod(Xw, y_clean)
  diag(XtWX)[1:n_teams] <- diag(XtWX)[1:n_teams] + ridge_gamma
  
  beta_hat  <- as.numeric(solve(XtWX, XtWy))
  theta_hat <- beta_hat[1:n_teams]
  alpha_hat <- beta_hat[n_teams + 1]
  
  # Estimate weighted residual standard deviation (sigma) for game-outcome probabilities
  residuals <- y_clean - as.numeric(X %*% beta_hat)
  sigma_est <- sqrt(sum(weights * residuals^2) / sum(weights))
  
  teams_df |>
    mutate(
      net_rating_adj = theta_hat,
      home_advantage = alpha_hat,
      sigma_game     = sigma_est
    )
}

# Runs vectorized Monte Carlo season simulations and resolves official NBA cutoff tiebreakers
run_nba_postseason_sim <- function(teams_df,
                                   played_df,
                                   rem_df,
                                   ratings_df,
                                   n_sims = 100000,
                                   seed   = 42) {
  set.seed(seed)
  n_teams <- nrow(teams_df)
  n_rem   <- nrow(rem_df)
  
  # Tally realized wins and build historical Head-to-Head (H2H) matrix
  wins_current <- tabulate(played_df$home_idx[played_df$home_score > played_df$away_score], nbins = n_teams) +
    tabulate(played_df$away_idx[played_df$away_score > played_df$home_score], nbins = n_teams)
  
  conf_played    <- played_df |> filter(is_conference_game)
  conf_wins_past <- tabulate(conf_played$home_idx[conf_played$home_score > conf_played$away_score], nbins = n_teams) +
    tabulate(conf_played$away_idx[conf_played$away_score > conf_played$home_score], nbins = n_teams)
  
  h2h_past     <- matrix(0L, nrow = n_teams, ncol = n_teams)
  past_winners <- ifelse(played_df$home_score > played_df$away_score, played_df$home_idx, played_df$away_idx)
  past_losers  <- ifelse(played_df$home_score > played_df$away_score, played_df$away_idx, played_df$home_idx)
  for (g in seq_len(nrow(played_df))) {
    h2h_past[past_winners[g], past_losers[g]] <- h2h_past[past_winners[g], past_losers[g]] + 1L
  }
  
  # Compute home win probabilities and draw boolean outcome matrix (n_rem x n_sims)
  theta  <- ratings_df$net_rating_adj
  alpha  <- ratings_df$home_advantage[1]
  sigma  <- ratings_df$sigma_game[1]
  p_home <- pnorm((theta[rem_df$home_idx] - theta[rem_df$away_idx] + alpha) / sigma)
  
  W_rem <- matrix(runif(n_rem * n_sims) < p_home, nrow = n_rem, ncol = n_sims)
  storage.mode(W_rem) <- "numeric"
  
  # Accumulate simulated wins across all iterations via incidence matrix multiplication
  H_inc <- matrix(0, nrow = n_teams, ncol = n_rem)
  A_inc <- matrix(0, nrow = n_teams, ncol = n_rem)
  H_inc[cbind(rem_df$home_idx, seq_len(n_rem))] <- 1
  A_inc[cbind(rem_df$away_idx, seq_len(n_rem))] <- 1
  
  wins_total      <- wins_current + (H_inc %*% W_rem) + (A_inc %*% (1 - W_rem))
  conf_mask       <- as.numeric(rem_df$is_conference_game)
  conf_wins_total <- conf_wins_past + (sweep(H_inc, 2, conf_mask, `*`) %*% W_rem) +
    (sweep(A_inc, 2, conf_mask, `*`) %*% (1 - W_rem))
  
  # Evaluate Top-10 qualification per conference using official NBA tiebreaking rules at the cutoff
  made_postseason <- matrix(FALSE, nrow = n_teams, ncol = n_sims)
  
  for (conf_name in c("East", "West")) {
    c_idx   <- which(teams_df$conference == conf_name)
    c_divs  <- teams_df$division[c_idx]
    W_c     <- wins_total[c_idx, , drop = FALSE]
    ConfW_c <- conf_wins_total[c_idx, , drop = FALSE]
    
    for (m in seq_len(n_sims)) {
      w_m  <- W_c[, m]
      ord  <- order(w_m, decreasing = TRUE)
      w_10 <- w_m[ord[10]]
      w_11 <- w_m[ord[11]]
      
      if (w_10 > w_11) {
        # Clear cutoff with no tie at 10th place
        made_postseason[c_idx[ord[1:10]], m] <- TRUE
      } else {
        # Tie at the 10th-place cutoff: separate guaranteed teams from tied group
        guaranteed  <- which(w_m > w_10)
        slots_left  <- 10L - length(guaranteed)
        tied_local  <- which(w_m == w_10)
        tied_global <- c_idx[tied_local]
        
        # Tiebreaker 1: Combined Head-to-Head win percentage among tied teams
        h2h_m   <- h2h_past[tied_global, tied_global, drop = FALSE]
        in_tied <- which(rem_df$home_idx %in% tied_global & rem_df$away_idx %in% tied_global)
        if (length(in_tied) > 0) {
          for (g in in_tied) {
            h_pos <- match(rem_df$home_idx[g], tied_global)
            a_pos <- match(rem_df$away_idx[g], tied_global)
            if (W_rem[g, m] == 1) {
              h2h_m[h_pos, a_pos] <- h2h_m[h_pos, a_pos] + 1L
            } else {
              h2h_m[a_pos, h_pos] <- h2h_m[a_pos, h_pos] + 1L
            }
          }
        }
        h2h_wins  <- rowSums(h2h_m)
        h2h_games <- h2h_wins + colSums(h2h_m)
        h2h_pct   <- ifelse(h2h_games > 0, h2h_wins / h2h_games, 0.5)
        
        # Tiebreaker 2: Division leader status
        is_div_leader <- vapply(tied_local, function(loc_i) {
          div_peers <- which(c_divs == c_divs[loc_i])
          w_m[loc_i] == max(w_m[div_peers])
        }, logical(1))
        
        # Tiebreaker 3: Conference win total
        conf_w_tied <- ConfW_c[tied_local, m]
        
        tie_order    <- order(h2h_pct, is_div_leader, conf_w_tied, runif(length(tied_local)), decreasing = TRUE)
        winners_tied <- tied_local[tie_order[seq_len(slots_left)]]
        made_postseason[c_idx[c(guaranteed, winners_tied)], m] <- TRUE
      }
    }
  }
  
  teams_df |>
    mutate(
      as_of_date      = max(played_df$game_date),
      wins_current    = wins_current,
      losses_current  = tabulate(played_df$home_idx[played_df$home_score < played_df$away_score], nbins = n_teams) +
        tabulate(played_df$away_idx[played_df$away_score < played_df$home_score], nbins = n_teams),
      net_rating_adj  = theta,
      proj_wins_mean  = rowMeans(wins_total),
      proj_wins_p10   = apply(wins_total, 1, quantile, probs = 0.10),
      proj_wins_p90   = apply(wins_total, 1, quantile, probs = 0.90),
      prob_postseason = rowMeans(made_postseason)
    ) |>
    arrange(conference, desc(prob_postseason), desc(proj_wins_mean))
}

if (sys.nframe() == 0) {
  teams_dim       <- read_parquet("data/processed/teams_dim.parquet")
  games_played    <- read_parquet("data/processed/games_played.parquet")
  games_remaining <- read_parquet("data/processed/games_remaining.parquet")
  
  ratings_df  <- estimate_team_ratings(games_played, teams_dim)
  forecast_df <- run_nba_postseason_sim(teams_dim, games_played, games_remaining, ratings_df, n_sims = 100000)
  
  write_parquet(ratings_df,  "data/processed/team_ratings_calibrated.parquet")
  write_parquet(forecast_df, "data/processed/postseason_forecast_calibrated.parquet")
}