# Offline: the tables of a real stats.ncaa.org page (contest 1855202, Nebraska at
# California, March 2020, Nebraska won 8-2), read from a local file.

page <- function() {
  rvest::html_table(rvest::read_html(test_path("fixtures", "ncaa_pbp_1855202.html")))
}

test_that("every entry of the page is kept, in order", {
  skip_on_cran()
  tables <- page()
  innings <- Filter(function(x) identical(names(x)[2], "Score"), tables)
  # one row per inning is the "R: 0, H: 0, E: 0, LOB: 0" line, not a play
  entries <- sum(vapply(innings, nrow, integer(1))) - length(innings)

  x <- .parse_ncaa_softball_pbp(tables, 1855202)

  expect_equal(nrow(x), entries)
  expect_equal(unique(x$inning), 1:7)
  expect_false(any(grepl("LOB:", x$events)))
  expect_true("R. Unzicker stole second." %in% x$events)
  expect_true("Edwards scored on a wild pitch, unearned." %in% x$events)
  expect_equal(anyDuplicated(x$play_id), 0L)
  expect_named(x, c("team", "away_team_runs", "opponent", "home_team_runs", "inning",
                    "top_bottom", "events", "game_id", "play_id"))
})

test_that("the away team bats in the top half and only then scores", {
  skip_on_cran()
  x <- .parse_ncaa_softball_pbp(page(), 1855202)

  expect_equal(unique(x$team[x$top_bottom == "top"]), "Nebraska")
  expect_equal(unique(x$team[x$top_bottom == "bottom"]), "California")
  expect_equal(x$play_id[1], "1855202_1_0_1")

  away <- diff(as.numeric(x$away_team_runs))
  home <- diff(as.numeric(x$home_team_runs))
  expect_equal(c(sum(away), sum(home)), c(8, 2))
  expect_equal(unique(x$top_bottom[-1][away > 0]), "top")
  expect_equal(unique(x$top_bottom[-1][home > 0]), "bottom")
})

test_that("a bottom-half row is complete", {
  skip_on_cran()
  x <- .parse_ncaa_softball_pbp(page(), 1855202)

  expect_equal(as.list(x[nrow(x), ]), list(
    team = "California", away_team_runs = "8", opponent = "Nebraska",
    home_team_runs = "2", inning = 7L, top_bottom = "bottom",
    events = "Smith, M. lined out to rf.", game_id = 1855202, play_id = "1855202_7_1_3"
  ))
})

test_that("an inning in progress, with the home side still empty, is read", {
  skip_on_cran()
  plays <- c("Lee walked.", "Diaz stole second.")
  inning <- dplyr::tibble(A = c(plays, "R: 0, H: 0, E: 0, LOB: 2"), Score = "0-0", B = NA)
  x <- .parse_ncaa_softball_pbp(list(inning), 1)

  expect_equal(x$events, plays)
  expect_equal(x$top_bottom, c("top", "top"))
})

test_that("a page with no innings is an error, not an empty season", {
  skip_on_cran()
  expect_error(.parse_ncaa_softball_pbp(page()[1:1], 1), "No play-by-play found")
})
