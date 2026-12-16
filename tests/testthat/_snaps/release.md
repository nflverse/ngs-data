# release_update() only publishes types that changed

    Code
      release_update(2026)
    Message
      Fetching 3 weeks of 2026.
      Fetched 4 rows of passing stats.
      Fetched 4 rows of rushing stats.
      Fetched 4 rows of receiving stats.
      No changes of the passing stats.
      Published 4 rows of rushing stats.
      No changes of the receiving stats.

# release_update() publishes nothing if a request fails

    Code
      release_update(2026)
    Message
      Fetching 2 weeks of 2026.
      Fetched 6 rows of passing stats.
      Fetched 6 rows of rushing stats.
    Condition
      Error in `fetch_statboard()`:
      ! Can't load the receiving statboard.

# release_update() publishes nothing without the published stats

    Code
      release_update(2026)
    Message
      Fetching 2 weeks of 2026.
      Fetched 6 rows of passing stats.
      Fetched 6 rows of rushing stats.
      Fetched 6 rows of receiving stats.
    Condition
      Error:
      ! Can't load the published passing stats.

# release_update() fetches nothing without the schedules

    Code
      release_update(2026)
    Condition
      Error:
      ! Can't load the schedules of nflreadr.

