# merge_stats() never replaces a week with fewer rows

    Code
      stats <- merge_stats(published, fetched, weeks, "passing")
    Condition
      Warning:
      Kept the published passing stats of weeks with fewer fetched rows: 2025 week 0 (2 of 3), 2026 week 2 (2 of 3), 2026 week 3 (0 of 2)

