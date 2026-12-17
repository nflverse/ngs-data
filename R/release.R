# Runs an update in the workflow. The data are the files `ngs_{type}` of the
# release `nextgen_stats` of nflverse/nflverse-data. Only the fetched weeks of
# `seasons` change.
release_update <- function(
  seasons,
  types = c("passing", "rushing", "receiving")
) {
  schedule <- release_schedule()
  weeks <- weeks_to_fetch(schedule[schedule$season %in% seasons, ])
  message(
    "Fetching ",
    nrow(weeks),
    " weeks of ",
    toString(seasons),
    "."
  )
  # all stats first, so that a failed request publishes nothing
  fetched <- lapply(stats::setNames(nm = types), \(x) fetch_stats(weeks, x))

  for (type in types) {
    published <- release_download(type)
    normalized <- merge_normalize(published, schedule)
    stats <- merge_stats(normalized, fetched[[type]], weeks, type)
    if (identical(stats, published)) {
      message("No changes of the ", type, " stats.")
      next
    }
    release_save(stats, type)
    message("Published ", nrow(stats), " rows of ", type, " stats.")
  }
  invisible()
}

release_schedule <- function() {
  schedule <- release_load_schedules()
  if (nrow(schedule) == 0) {
    stop("Can't load the schedules of nflreadr.", call. = FALSE)
  }
  schedule
}

# The published stats as a plain data frame. In the workflow, nflreadr retries
# failed downloads and then errors (options of the image r-runner), but it
# returns no rows elsewhere.
release_download <- function(type) {
  published <- as.data.frame(release_load_stats(type))
  if (nrow(published) == 0) {
    stop("Can't load the published ", type, " stats.", call. = FALSE)
  }
  attributes(published) <- attributes(published)[c(
    "names",
    "row.names",
    "class"
  )]
  published
}

# Only the next three functions call nflreadr or GitHub, so that tests can
# replace them.
release_load_schedules <- function() nflreadr::load_schedules(TRUE)

release_load_stats <- function(type) {
  nflreadr::load_nextgen_stats(seasons = TRUE, stat_type = type)
}

release_save <- function(stats, type) {
  nflversedata::nflverse_save(
    stats,
    file_name = paste0("ngs_", type),
    nflverse_type = paste("Next Gen Stats weekly", type, "data"),
    release_tag = "nextgen_stats",
    file_types = c("rds", "csv", "parquet", "csv.gz")
  )
}
