merge_key <- c("season", "season_type", "week")

# Replaces the published rows of the fetched weeks. A week is only replaced by
# at least as many rows: NGS returns fewer players for some past weeks than it
# did when they were published, so a week that would lose rows keeps them.
# The season stats (week 0) of a season in progress are always replaced,
# because players drop below the growing minimum of attempts as it goes on.
merge_stats <- function(published, fetched, weeks, type) {
  count_rows <- \(x) dplyr::count(x, dplyr::across(dplyr::all_of(merge_key)))
  weeks <- weeks[c(merge_key, "in_progress")]
  fetched_n <- if (nrow(fetched) == 0) {
    dplyr::mutate(weeks, n = 0L)
  } else {
    dplyr::left_join(weeks, count_rows(fetched), by = merge_key)
  }
  compare <- fetched_n |>
    dplyr::left_join(
      count_rows(published),
      by = merge_key,
      suffix = c("_fetched", "_published")
    ) |>
    dplyr::mutate(
      n_fetched = dplyr::coalesce(.data$n_fetched, 0L),
      n_published = dplyr::coalesce(.data$n_published, 0L),
      may_shrink = .data$week == 0 & .data$in_progress
    )

  lost <- dplyr::filter(
    compare,
    !.data$may_shrink,
    .data$n_fetched < .data$n_published
  )
  if (nrow(lost) > 0) {
    warning(
      "Kept the published ",
      type,
      " stats of weeks with fewer fetched rows: ",
      toString(paste0(
        lost$season,
        " week ",
        lost$week,
        " (",
        lost$n_fetched,
        " of ",
        lost$n_published,
        ")"
      )),
      call. = FALSE
    )
  }

  replace <- dplyr::filter(
    compare,
    .data$n_fetched > 0,
    .data$may_shrink | .data$n_fetched >= .data$n_published
  )
  if (nrow(replace) == 0) {
    return(published)
  }
  dplyr::bind_rows(
    dplyr::anti_join(published, replace, by = merge_key),
    dplyr::semi_join(fetched, replace, by = merge_key)
  ) |>
    dplyr::arrange(.data$season, .data$week) |>
    as.data.frame()
}

# The published data in the form of the fetched data: team abbreviations of
# nflreadr and the weeks of nflverse. Data published before nflapi had "LAR"
# and the Super Bowl one week later.
merge_normalize <- function(published, schedule) {
  published |>
    dplyr::left_join(weeks_super_bowl(schedule), by = "season") |>
    dplyr::mutate(
      week = dplyr::if_else(
        .data$season_type == "POST" & .data$week == .data$sb_week + 1L,
        .data$sb_week,
        .data$week,
        missing = .data$week
      ),
      team_abbr = nflreadr::clean_team_abbrs(.data$team_abbr),
      sb_week = NULL
    ) |>
    as.data.frame()
}
