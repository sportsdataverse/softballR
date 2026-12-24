# softballR (development version)

* `ncaa_softball_pbp()` reads the page stats.ncaa.org serves now and keeps every
  entry on it. It used to drop steals, runs and advances listed on their own
  row, and it labeled the away team's half of each inning "bottom"; that half is
  now "top", in `top_bottom` and in `play_id`. Substitutions are now included.
  The row number in `play_id` counts the added entries, so new ids do not match
  those of the published 2021 to 2023 files.
* `load_ncaa_softball_pbp()` documents the known faults of the published 2021 to
  2023 files, which an earlier version of the scraper wrote.

* `load_ncaa_softball_groups()`, `load_ncaa_softball_group_seasons()`,
  `load_ncaa_softball_group_aliases()` and
  `load_ncaa_softball_team_group_seasons()` — season-by-season division and
  conference reference tables from the `ncaa_softball_groups`
  sportsdataverse-data release: each group's name and parent as of every
  season, every source's ids and names for it, and each team's division and
  conference by season (1982+).
