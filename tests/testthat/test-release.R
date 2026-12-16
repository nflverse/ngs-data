test_that("release_update() only publishes types that changed", {
  published <- rbind(
    stats_rows(2026, "REG", 1, 2),
    stats_rows(2026, "REG", 2, 2)
  )
  saved <- local_release(published, schedule_games(2026, "REG", 1:2))
  local_mocked_bindings(fetch_statboard = function(
    season,
    type,
    week,
    season_type
  ) {
    if (is.null(week)) {
      return(data.frame())
    }
    stats_rows(season, season_type, week, 2, yards = (type == "rushing") + 1)
  })

  expect_snapshot(release_update(2026))
  expect_named(saved, "rushing")
  expect_equal(saved$rushing$week, rep(1:2, each = 2))
  expect_equal(saved$rushing$yards, rep(2, 4))
})

test_that("release_update() publishes nothing if a request fails", {
  saved <- local_release(
    stats_rows(2026, "REG", 1, 2),
    schedule_games(2026, "REG", 1)
  )
  local_mocked_bindings(fetch_statboard = function(
    season,
    type,
    week,
    season_type
  ) {
    if (type == "receiving") {
      stop("Can't load the receiving statboard.")
    }
    stats_rows(season, season_type, week %||% 0, 3)
  })

  expect_snapshot(release_update(2026), error = TRUE)
  expect_length(names(saved), 0)
})

test_that("release_update() publishes nothing without the published stats", {
  saved <- local_release(data.frame(), schedule_games(2026, "REG", 1))
  local_mocked_bindings(
    fetch_statboard = function(season, type, week, season_type) {
      stats_rows(season, season_type, week %||% 0, 3)
    }
  )

  expect_snapshot(release_update(2026), error = TRUE)
  expect_length(names(saved), 0)
})

test_that("release_update() fetches nothing without the schedules", {
  saved <- local_release(
    stats_rows(2026, "REG", 1, 2),
    schedule_games(2026, "REG", 1)[0, ]
  )
  local_mocked_bindings(fetch_statboard = \(...) stop("not called"))

  expect_snapshot(release_update(2026), error = TRUE)
  expect_length(names(saved), 0)
})
