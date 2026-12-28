# ngs-data

Updates the weekly passing, rushing and receiving stats of [Next Gen Stats](https://nextgenstats.nfl.com) in the release [`nextgen_stats`](https://github.com/nflverse/nflverse-data/releases/tag/nextgen_stats) of nflverse-data. Load them with `nflreadr::load_nextgen_stats()` in R or `nflreadpy.load_nextgen_stats()` in Python.

## The data

- One file per type (`ngs_passing`, `ngs_rushing`, `ngs_receiving`) with all seasons since 2016.
- Week `0` combines a player's regular-season stats across teams. Since `team_abbr` lists at most one team, grouping these rows by `team_abbr` can give incorrect team totals.
- The postseason has the weeks of nflverse schedules, so the Super Bowl is week 22 since 2021 (21 before).
- The passing file lists only quarterbacks, the rushing file only running backs and fullbacks, and the receiving file only wide receivers and tight ends.
- Next Gen Stats only lists players who meet a minimum number of attempts, carries or targets. The minimum for season totals increases during the season.

## The update

The workflow `update_ngs.yaml` runs every night, started by the crontab of an nflverse server ([schedule](https://status.nflverse.com/#schedule)). It fetches every week with a finished game of the current season with nflapi (private) and replaces these weeks in the published files. Its inputs rebuild other seasons.

- A failed request stops the update before anything is published.
- A week never loses rows. Next Gen Stats returns fewer players for many past weeks than it did when they were published, so such a week keeps all its published rows, including the old values of the players still listed, and the run shows a warning. Only the season stats of a season in progress may lose rows, because the minimum grows during a season.
- Files are only uploaded if they changed.
