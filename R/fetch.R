# The stats of `type` in `weeks` (see weeks_to_fetch()), with the weeks of
# nflverse. Every failed request is an error, so nothing is published.
fetch_stats <- function(weeks, type) {
  stats <- lapply(seq_len(nrow(weeks)), function(i) {
    row <- weeks[i, ]
    out <- fetch_statboard(
      season = row$season,
      type = type,
      week = if (row$week == 0) NULL else row$ngs_week,
      season_type = row$season_type
    )
    if (nrow(out) == 0) {
      return(NULL)
    }
    out$week <- row$week
    out
  })
  out <- dplyr::bind_rows(stats)
  message("Fetched ", nrow(out), " rows of ", type, " stats.")
  out
}

# Only this function calls NGS, so that tests can replace it
fetch_statboard <- function(season, type, week, season_type) {
  nflapi::nflapi_ngs_statboard(
    season = season,
    type = type,
    week = week,
    season_type = season_type
  )
}
