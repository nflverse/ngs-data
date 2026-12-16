test_that("fetch_stats() gives the weeks of nflverse", {
  weeks <- weeks_to_fetch(schedule_games(
    2024,
    c("REG", "WC", "SB"),
    c(1, 19, 22)
  ))
  local_mocked_bindings(fetch_statboard = function(
    season,
    type,
    week,
    season_type
  ) {
    expect_equal(type, "passing")
    if (identical(week, 19L)) {
      return(data.frame())
    }
    stats_rows(season, season_type, week %||% 99, 2)
  })

  expect_message(stats <- fetch_stats(weeks, "passing"), "Fetched 6 rows")
  expect_equal(stats$week, c(0L, 0L, 1L, 1L, 22L, 22L))
  expect_equal(stats$season_type, rep(c("REG", "POST"), c(4, 2)))
})
