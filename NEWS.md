# softballR (development version)

* `ncaa_softball_pbp()` reads the page stats.ncaa.org serves now and keeps every
  entry on it. It used to drop steals, runs and advances listed on their own
  row, and it labeled the away team's half of each inning "bottom"; that half is
  now "top", in `top_bottom` and in `play_id`. Substitutions are now included.
  The row number in `play_id` counts the added entries, so the same id
  can be a different play in the published 2021 to 2023 files: do not join on it.
* `load_ncaa_softball_pbp()`: the published 2021 to 2023 files were corrected on
  December 24, 2026. The halves were reversed; the away team now bats in the
  "top" half, in `top_bottom` and in `play_id`. Rows run inning by inning with
  the top half first, and 10,361 repeated rows are gone from the 2021 D1 file.
  Files downloaded before that date do not match, so download them again and
  drop any code that swaps the halves or sorts "bottom" first. The help page
  lists the faults that remain.
* `load_ncaa_softball_pbp()` and `load_ncaa_softball_scoreboard()`: the published
  files were repaired on December 25, 2026. If you downloaded them before that
  date, download them again. In the play-by-play, 587 more games end on the right
  score, 191 games without a usable score have `NA` runs, and 17 games filed under
  two ids keep one. In the scoreboards, wrong team names and ids are corrected and
  most missing home scores are filled in. The help pages list what is still wrong.
* `load_ncaa_softball_scoreboard()`: 735 doubleheaders whose scores were paired
  wrongly, nearly all of 2013 to 2018, were repaired in the published files, the
  last of them on December 25, 2026: 631 rows of games that never happened or were
  repeats are gone, and 1,070 games have another score. If you downloaded the files
  on or before that date, download them again. The help page says which seasons
  still have the fault.
* `load_ncaa_softball_scoreboard()`: in the published files of 2018, home and away
  were swapped in most games. 21,023 games were put right on December 25, 2026. If
  your code swaps the teams of 2018, remove that step and download the files again.
* `load_ncaa_softball_scoreboard()` now loads 2025, for all three divisions. A
  season without a published file gives an error that names the valid seasons.
* `ncaa_softball_scoreboard()` and `ncaa_softball_season_scoreboard()` name every
  team. A team from outside the NCAA has no logo on the page; its name used to be
  dropped, which moved the home team into the away columns and could put a team
  from the next game in the home columns. Its id and logo are `NA`. Games of about
  13 innings or more keep their home score, and names read "Texas A&M", not
  "Texas A&amp;M". Both functions now cover 2025.
* The loaders that read the softballR-data repository now all use its current
  address, `sportsdataverse/softballR-data`.

* `load_ncaa_softball_groups()`, `load_ncaa_softball_group_seasons()`,
  `load_ncaa_softball_group_aliases()` and
  `load_ncaa_softball_team_group_seasons()` — season-by-season division and
  conference reference tables from the `ncaa_softball_groups`
  sportsdataverse-data release: each group's name and parent as of every
  season, every source's ids and names for it, and each team's division and
  conference by season (1982+).
