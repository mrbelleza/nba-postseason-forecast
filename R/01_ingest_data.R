library(hoopR)
library(dplyr)
library(arrow)

# Standardizes divergent ESPN team abbreviations to official 3-letter NBA codes
normalize_nba_abbr <- function(abbr) {
  case_when(
    abbr == "GS"   ~ "GSW",
    abbr == "NO"   ~ "NOP",
    abbr == "NY"   ~ "NYK",
    abbr == "SA"   ~ "SAS",
    abbr == "UTAH" ~ "UTA",
    abbr == "WSH"  ~ "WAS",
    abbr == "PHO"  ~ "PHX",
    TRUE           ~ abbr
  )
}

# Fetches season schedule, box scores, and team metadata via hoopR and exports to Parquet
ingest_nba_season_data <- function(season_year = 2027, out_dir = "data/processed") {
  raw_teams    <- hoopR::nba_teams()
  raw_schedule <- load_nba_schedule(seasons = season_year)
  raw_team_box <- load_nba_team_box(seasons = season_year)
  
  # Build 30-franchise dimension table with integer index (1:30) for matrix indexing
  teams_dim <- raw_teams |>
    transmute(
      team_abbr  = normalize_nba_abbr(team_abbreviation),
      team_name  = team_name,
      conference = conference,
      division   = division
    ) |>
    arrange(conference, team_abbr) |>
    mutate(team_idx = row_number())
  
  # Estimate game possessions using Dean Oliver's formula
  possessions_df <- raw_team_box |>
    filter(season_type == 2) |>
    mutate(
      game_id  = as.character(game_id),
      est_poss = field_goals_attempted +
        0.44 * free_throws_attempted -
        offensive_rebounds +
        turnovers
    ) |>
    group_by(game_id) |>
    summarise(possessions = mean(est_poss, na.rm = TRUE), .groups = "drop")
  
  # Clean regular-season schedule (season_type == 2) and map indices, conference, and division
  clean_schedule <- raw_schedule |>
    filter(season_type == 2) |>
    transmute(
      game_id    = as.character(id),
      game_date  = as.Date(date),
      completed  = status_type_completed,
      home_abbr  = normalize_nba_abbr(home_abbreviation),
      away_abbr  = normalize_nba_abbr(away_abbreviation),
      home_score = as.numeric(home_score),
      away_score = as.numeric(away_score)
    ) |>
    # Inner joins automatically filter out non-NBA exhibition/preseason matchups
    inner_join(
      teams_dim |> select(team_abbr, home_idx = team_idx, home_conf = conference, home_div = division),
      by = c("home_abbr" = "team_abbr")
    ) |>
    inner_join(
      teams_dim |> select(team_abbr, away_idx = team_idx, away_conf = conference, away_div = division),
      by = c("away_abbr" = "team_abbr")
    ) |>
    mutate(
      is_conference_game = (home_conf == away_conf),
      is_division_game   = (home_div == away_div)
    )
  
  # Completed games with possession-adjusted Net Rating (points per 100 possessions)
  games_played <- clean_schedule |>
    filter(completed == TRUE) |>
    left_join(possessions_df, by = "game_id") |>
    mutate(
      possessions     = coalesce(possessions, 99.0),
      margin_raw      = home_score - away_score,
      net_rating_home = (margin_raw / possessions) * 100
    ) |>
    arrange(game_date, game_id)
  
  # Remaining future schedule to be simulated
  games_remaining <- clean_schedule |>
    filter(completed == FALSE) |>
    select(
      game_id, game_date,
      home_abbr, away_abbr,
      home_idx, away_idx,
      is_conference_game, is_division_game
    ) |>
    arrange(game_date, game_id)
  
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  write_parquet(teams_dim,       file.path(out_dir, "teams_dim.parquet"))
  write_parquet(games_played,    file.path(out_dir, "games_played.parquet"))
  write_parquet(games_remaining, file.path(out_dir, "games_remaining.parquet"))
  
  invisible(list(teams = teams_dim, played = games_played, remaining = games_remaining))
}

if (sys.nframe() == 0) {
  ingest_nba_season_data(season_year = 2027)
}