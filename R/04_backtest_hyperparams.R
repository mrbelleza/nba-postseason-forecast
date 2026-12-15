library(dplyr)
library(tidyr)
library(purrr)
library(arrow)

# Fits weighted Ridge model on past games and predicts win probabilities for the next game date
fit_and_predict_day <- function(train_df, test_df, n_teams,
                                decay_lambda, ridge_gamma, garbage_cap) {
  n_train <- nrow(train_df)
  
  X <- matrix(0, nrow = n_train, ncol = n_teams + 1)
  X[cbind(seq_len(n_train), train_df$home_idx)] <-  1
  X[cbind(seq_len(n_train), train_df$away_idx)] <- -1
  X[, n_teams + 1] <- 1
  
  y_raw   <- train_df$net_rating_home
  y_clean <- if (is.finite(garbage_cap)) garbage_cap * tanh(y_raw / garbage_cap) else y_raw
  
  ref_date <- max(train_df$game_date)
  days_ago <- as.numeric(ref_date - train_df$game_date)
  weights  <- exp(-decay_lambda * days_ago)
  
  Xw   <- X * weights
  XtWX <- crossprod(Xw, X)
  XtWy <- crossprod(Xw, y_clean)
  diag(XtWX)[1:n_teams] <- diag(XtWX)[1:n_teams] + ridge_gamma
  
  beta_hat  <- as.numeric(solve(XtWX, XtWy))
  theta_hat <- beta_hat[1:n_teams]
  alpha_hat <- beta_hat[n_teams + 1]
  
  residuals <- y_clean - as.numeric(X %*% beta_hat)
  sigma_est <- sqrt(sum(weights * residuals^2) / sum(weights))
  
  mu_test <- theta_hat[test_df$home_idx] - theta_hat[test_df$away_idx] + alpha_hat
  p_home  <- pnorm(mu_test / sigma_est)
  
  # Clip extreme probabilities to ensure numerical stability in Log-Loss
  pmin(pmax(p_home, 1e-6), 1 - 1e-6)
}

# Executes strict causal walk-forward validation across all post-burn-in game dates
evaluate_hyperparams <- function(games_df, n_teams,
                                 decay_lambda, ridge_gamma, garbage_cap,
                                 burn_in_days = 10) {
  unique_dates <- sort(unique(games_df$game_date))
  eval_dates   <- unique_dates[(burn_in_days + 1):length(unique_dates)]
  
  preds_list <- vector("list", length(eval_dates))
  
  for (i in seq_along(eval_dates)) {
    d <- eval_dates[i]
    train_df <- games_df[games_df$game_date < d, ]
    test_df  <- games_df[games_df$game_date == d, ]
    
    p_hat <- fit_and_predict_day(
      train_df, test_df, n_teams,
      decay_lambda = decay_lambda,
      ridge_gamma  = ridge_gamma,
      garbage_cap  = garbage_cap
    )
    
    preds_list[[i]] <- tibble(
      y_true = test_df$home_win,
      p_pred = p_hat
    )
  }
  
  all_preds <- bind_rows(preds_list)
  
  tibble(
    decay_lambda = decay_lambda,
    ridge_gamma  = ridge_gamma,
    garbage_cap  = garbage_cap,
    n_eval_games = nrow(all_preds),
    log_loss     = -mean(all_preds$y_true * log(all_preds$p_pred) +
                           (1 - all_preds$y_true) * log(1 - all_preds$p_pred)),
    brier_score  = mean((all_preds$p_pred - all_preds$y_true)^2),
    accuracy     = mean((all_preds$p_pred > 0.5) == all_preds$y_true)
  )
}

if (sys.nframe() == 0) {
  teams_dim    <- read_parquet("data/processed/teams_dim.parquet")
  games_played <- read_parquet("data/processed/games_played.parquet") |>
    mutate(home_win = as.numeric(home_score > away_score))
  
  param_grid <- expand_grid(
    decay_lambda = c(0.015, 0.025, 0.030, 0.035, 0.045),
    ridge_gamma  = c(3.5, 5.0, 6.5, 8.0),
    garbage_cap  = c(15.0, 18.0, 22.0, Inf)
  )
  
  backtest_results <- pmap_dfr(
    param_grid,
    ~ evaluate_hyperparams(
      games_df     = games_played,
      n_teams      = nrow(teams_dim),
      decay_lambda = ..1,
      ridge_gamma  = ..2,
      garbage_cap  = ..3,
      burn_in_days = 10
    )
  ) |>
    arrange(log_loss)
  
  write_parquet(backtest_results, "data/processed/backtest_results.parquet")
  print(backtest_results, n = 15)
}