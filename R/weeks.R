# The weeks of the seasons of `schedule` to fetch: the season stats (week 0)
# and every week with a finished game. NGS skips the week of the Pro Bowl, so
# its Super Bowl (`ngs_week`) is one week later than in nflverse (`week`).
# `in_progress` marks seasons with games that weren't played yet.
weeks_to_fetch <- function(schedule) {
  open_seasons <- unique(schedule$season[is.na(schedule$result)])
  played <- schedule |>
    dplyr::filter(!is.na(.data$result)) |>
    dplyr::distinct(.data$season, .data$game_type, .data$week) |>
    dplyr::mutate(
      season = as.integer(.data$season),
      season_type = dplyr::if_else(.data$game_type == "REG", "REG", "POST"),
      week = as.integer(.data$week),
      ngs_week = .data$week + as.integer(.data$game_type == "SB"),
      .keep = "none"
    )
  totals <- played |>
    dplyr::filter(.data$season_type == "REG") |>
    dplyr::distinct(.data$season) |>
    dplyr::mutate(season_type = "REG", week = 0L, ngs_week = NA_integer_)

  dplyr::bind_rows(totals, played) |>
    dplyr::mutate(in_progress = .data$season %in% open_seasons) |>
    dplyr::arrange(.data$season, .data$week)
}

# The week of nflverse of the Super Bowl of each season
weeks_super_bowl <- function(schedule) {
  schedule |>
    dplyr::filter(.data$game_type == "SB") |>
    dplyr::distinct(.data$season, sb_week = as.integer(.data$week))
}
