# Offline, on a made-up page: no livestream_scoreboards page is saved. The team
# cells copy the layout of saved stats.ncaa.org scoreboards, where a team from
# outside the NCAA has an empty logo cell and its name as plain text.

team <- function(id, name, score, link = TRUE, before = "", after = "") {
  logo <- if (link) sprintf('<img height="20px" width="30px" alt="x" src="http://logos/%s.gif" />', id) else ""
  text <- if (link) sprintf('<a target="TEAMS_WIN" class="skipMask" href="/teams/%s"> %s</a>', id, name) else name
  sprintf('%s<td valign="middle">\n%s</td>\n<td valign="middle" class="">\n%s\n</td>\n%s<td align="right"><div id="score_%s">\n%s\n</div></td>',
          before, logo, text, after, id, score)
}

game <- function(id, away, home, date = "02/09/2023", status = "Final", innings = 7) {
  line <- paste(rep('<td align="right">\n0\n</td>\n', innings), collapse = "")
  sprintf('<tr id="contest_%s">\n%s\n</tr>\n<tr id="contest_%s">\n%s\n</tr>\n', id,
          do.call(team, c(away, before = sprintf('<td rowspan="2" valign="middle">\n%s\n</td>\n', date),
                          after = sprintf('<td rowspan="2"><table><tr>%s</tr><tr>%s</tr></table><div class="livestream_x">\n%s\n</div></td>\n', line, line, status))),
          id, do.call(team, home))
}

read <- function(...) .parse_ncaa_softball_scoreboard(rvest::read_html(paste0("<table>", ..., "</table>")))

yale <- list("11", "Yale (3-0)", 5)
rice <- list("22", "#4 Rice (10-2-1)", 2)
francis <- list("0", "St. Francis (IL)", 1, link = FALSE)

test_that("a team without a logo keeps its name and does not take the next team's", {
  skip_on_cran()
  x <- read(game("1", francis, yale), game("2", rice, francis), game("3", yale, rice))

  expect_named(x, c("away_team", "away_team_id", "away_team_logo", "away_team_runs",
                    "home_team", "home_team_id", "home_team_logo", "home_team_runs",
                    "game_date", "game_id", "status"))
  expect_equal(x$away_team, c("St. Francis (IL)", "Rice", "Yale"))
  expect_equal(x$home_team, c("Yale", "St. Francis (IL)", "Rice"))
  expect_equal(x$away_team_id, c(NA, "22", "11"))
  expect_equal(x$home_team_id, c("11", NA, "22"))
  expect_equal(x$home_team_logo, c("http://logos/11.gif", NA, "http://logos/22.gif"))
  expect_equal(x$away_team_runs, c(1, 2, 5))
  expect_equal(x$home_team_runs, c(5, 1, 2))
  expect_equal(x$game_id, c("1", "2", "3"))
})

test_that("a long game keeps its home score, and names are decoded", {
  skip_on_cran()
  x <- read(game("1", list("11", "Texas A&amp;M (1-0)", 3), list("22", "Saint Mary&#39;s (CA)", 4), innings = 21))

  expect_equal(x$home_team_runs, 4)
  expect_equal(c(x$away_team, x$home_team), c("Texas A&M", "Saint Mary's (CA)"))
})

test_that("only final games are kept, and a canceled game does not remove its neighbor", {
  skip_on_cran()
  x <- read(game("1", yale, rice, date = "02/09/2023 (1)"), game("2", yale, rice, status = "Canceled"),
            game("3", yale, rice, status = "Top 5th"),
            game("4", rice, yale, date = "02/10/2023<br/>*If necessary"))

  expect_equal(x$game_id, c("1", "4"))
  expect_equal(x$game_date, c("02/09/2023", "02/10/2023"))
  expect_null(read("<tr><td>No games</td></tr>"))
  expect_null(read(game("2", yale, rice, status = "Canceled")))
})

test_that("a series header, extra cells and extra text do not change the teams", {
  skip_on_cran()
  header <- '<td colspan="2"><a href="/teams/9"><img height="20px" width="30px" alt="x" src="http://logos/9.gif" /> #4 Piedmont (25-18)</a></td>'
  page <- paste0(game("1", francis, yale, status = "Final<br/>(8)"), game("2", yale, list("0", "Warner", "4<br/>x", link = FALSE)))
  page <- gsub('(<tr id="contest_[0-9]+">\n)', paste0("\\1", header), page)
  page <- gsub('<td align="right"><div id="score_', '<td>0</td><td>2</td><td align="right"><div id="score_', page, fixed = TRUE)
  x <- read(page)

  expect_equal(x$away_team, c("St. Francis (IL)", "Yale"))
  expect_equal(x$home_team, c("Yale", "Warner"))
  expect_equal(x$away_team_logo, c(NA, "http://logos/11.gif"))
  expect_equal(x$home_team_logo, c("http://logos/11.gif", NA))
  expect_equal(x$home_team_runs, c(5, 4))
})

test_that("a logo with a link of its own does not hide the name", {
  skip_on_cran()
  page <- gsub('(<img [^>]*>)', '<a target="TEAMS_WIN" href="/teams/11">\\1</a>', game("1", yale, francis))
  x <- read(page)
  expect_equal(x$away_team, "Yale")
  expect_equal(x$away_team_logo, "http://logos/11.gif")
  expect_equal(x$home_team, "St. Francis (IL)")
})

test_that("a game without a readable team name or score does not stop the rest", {
  skip_on_cran()
  expect_message(x <- read(game("1", list("0", "", 3, link = FALSE), yale), game("2", rice, yale)), "game 1")
  expect_equal(x$away_team, c(NA, "Rice"))
  expect_equal(read(game("1", list("11", "Yale", ""), rice), game("2", rice, yale))$game_id, "2")
  expect_equal(nrow(read(game("2", rice, yale), game("2", rice, yale))), 1)
})
