# Games of a schedule of nflreadr. `result` is NA for games not played yet.
schedule_games <- function(season, game_type, week, result = 1L) {
  data.frame(
    season = as.integer(season),
    game_type = game_type,
    week = as.integer(week),
    result = as.integer(result)
  )
}

# `n` rows of stats of a week, in the columns of nflapi that matter here
stats_rows <- function(season, season_type, week, n, yards = 1) {
  data.frame(
    season = rep(as.integer(season), n),
    season_type = season_type,
    week = rep(as.integer(week), n),
    team_abbr = "NE",
    player_gsis_id = sprintf("00-%07d", seq_len(n)),
    yards = rep(yards, n)
  )
}
