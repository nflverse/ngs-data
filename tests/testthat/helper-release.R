# Published stats of every type and a schedule of nflreadr. Saved stats end
# up in the returned environment.
local_release <- function(published, schedule, env = parent.frame()) {
  saved <- new.env()
  local_mocked_bindings(
    release_load_schedules = \() schedule,
    release_load_stats = \(type) published,
    release_save = function(stats, type) saved[[type]] <- stats,
    .env = env
  )
  saved
}
