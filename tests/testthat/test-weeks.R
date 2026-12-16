test_that("weeks_to_fetch() has the season stats and the weeks with results", {
  schedule <- rbind(
    schedule_games(2024, "REG", c(1, 1, 2)),
    schedule_games(2024, "REG", 3, result = NA),
    schedule_games(2024, c("WC", "SB"), c(19, 22)),
    schedule_games(2025, "REG", 1, result = NA)
  )

  weeks <- weeks_to_fetch(schedule)

  expect_equal(weeks$season, rep(2024L, 5))
  expect_equal(weeks$season_type, c("REG", "REG", "REG", "POST", "POST"))
  expect_equal(weeks$week, c(0L, 1L, 2L, 19L, 22L))
  expect_equal(weeks$ngs_week, c(NA, 1L, 2L, 19L, 23L))
  expect_all_true(weeks$in_progress)

  schedule$result <- 1L
  expect_all_false(weeks_to_fetch(schedule)$in_progress)
})
