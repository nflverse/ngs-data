## This repo

`release_update()` (`R/release.R`) runs the update in the workflow: it fetches the weeks of `weeks_to_fetch()` (`R/weeks.R`) with `fetch_stats()` (`R/fetch.R`), merges them into the published files with `merge_stats()` (`R/merge.R`) and uploads the files that changed.

### Safety

- This repo is public: code, logs, issues and artifacts. Never put URLs or headers of Next Gen Stats, raw responses, tokens or the code of private packages into it. Requests and parsing belong to the private package nflapi.
- A week never loses rows (see `merge_stats()`). Don't remove that check.
- Never run `release_update()` with the real `release_save()` locally, unless the maintainer asks.
- Workflows with secrets never run on pull requests. Don't use `pull_request_target`. Don't cache the private packages.
- Don't work around a refused request (403) of a source.

### Code and tests

- Every function has tests. Only the functions that call NGS, nflreadr or GitHub (`fetch_statboard()`, `release_load_schedules()`, `release_load_stats()`, `release_save()`) are mocked instead.
- Tests never call live sources and don't need nflapi.
- `R CMD check` skips snapshot tests, so also run `CI=true Rscript -e 'devtools::test(stop_on_failure = TRUE)'`.
- Run `air format` and `jarl check` on the files you change.

## Git

- `main` needs a pull request. Work on a branch.
- Only push when the user asks, and run the full test suite with snapshots first.
