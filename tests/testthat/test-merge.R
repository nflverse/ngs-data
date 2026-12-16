test_that("merge_stats() never replaces a week with fewer rows", {
  published <- rbind(
    stats_rows(2025, "REG", 0, 3),
    stats_rows(2026, "REG", 0, 3),
    stats_rows(2026, "REG", 1, 3),
    stats_rows(2026, "REG", 2, 3),
    stats_rows(2026, "REG", 3, 2)
  )
  fetched <- rbind(
    stats_rows(2025, "REG", 0, 2, yards = 2),
    stats_rows(2026, "REG", 0, 2, yards = 2),
    stats_rows(2026, "REG", 1, 3, yards = 2),
    stats_rows(2026, "REG", 2, 2, yards = 2),
    stats_rows(2026, "REG", 4, 1, yards = 2)
  )
  weeks <- data.frame(
    season = c(2025L, rep(2026L, 5)),
    season_type = "REG",
    week = c(0L, 0:4),
    in_progress = c(FALSE, rep(TRUE, 5))
  )

  expect_snapshot(stats <- merge_stats(published, fetched, weeks, "passing"))
  expect_equal(stats$season, rep(c(2025L, 2026L), c(3, 11)))
  expect_equal(stats$week, rep(c(0:4), c(5, 3, 3, 2, 1)))
  expect_equal(stats$yards, rep(c(1, 2, 1, 2), c(3, 5, 5, 1)))

  expect_identical(
    merge_stats(published, fetched[0, ], weeks[0, ], "passing"),
    published
  )
})

test_that("merge_normalize() uses the weeks and teams of nflverse", {
  published <- rbind(
    stats_rows(2020, "POST", c(20, 22), 1),
    stats_rows(2024, "POST", 23, 1),
    stats_rows(2024, "REG", 22, 1)
  )
  published$team_abbr <- c("LAR", "NE", "LA", NA)
  schedule <- schedule_games(c(2020, 2024), "SB", c(21, 22))

  out <- merge_normalize(published, schedule)

  expect_equal(out$week, c(20L, 21L, 22L, 22L))
  expect_equal(out$team_abbr, c("LA", "NE", "LA", NA))
})
