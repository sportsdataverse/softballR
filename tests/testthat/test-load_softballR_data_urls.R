# Offline: collect the addresses each loader opens instead of downloading them.
addresses <- function(loader, ...) {
  opened <- character()
  environment(loader) <- list2env(
    list(url = function(x) { opened <<- c(opened, x); textConnection("") },
         readRDS = function(con) data.frame(game_date = as.Date("2023-02-10"))),
    parent = environment(loader))
  loader(...)
  sub("?raw=true", "", opened, fixed = TRUE)
}

test_that("loaders open the softballR-data files at the sportsdataverse address", {
  skip_on_cran()
  repo <- "https://github.com/sportsdataverse/softballR-data/blob/main/data/"

  expect_equal(addresses(load_ncaa_softball_pbp, 2023, "D2"), paste0(repo, "d2_ncaa_pbp_2023.RDS"))
  expect_equal(addresses(load_naia_softball_pbp, 2023), paste0(repo, "naia_pbp_2023.RDS"))
  expect_equal(addresses(load_naia_softball_scoreboard, 2023), paste0(repo, "naia_scoreboard_2023.RDS"))
  expect_equal(addresses(load_espn_softball_scoreboard, 2023),
               paste0(repo, c("espn_scoreboard_2023.RDS", "espn_scoreboard_2015_2022.RDS")))

  expect_equal(addresses(load_ncaa_softball_scoreboard, 2023), paste0(repo, "ncaa_scoreboard_2023.RDS"))
  expect_equal(addresses(load_ncaa_softball_scoreboard, 2023, "D3"), paste0(repo, "ncaa_scoreboard_D3_2023.RDS"))
  expect_equal(addresses(load_ncaa_softball_scoreboard, 2022:2023),
               paste0(repo, c("ncaa_scoreboard_2022.RDS", "ncaa_scoreboard_2023.RDS")))
  expect_equal(addresses(load_ncaa_softball_scoreboard, 2022:2023, "D2"),
               paste0(repo, c("ncaa_scoreboard_D2_2022.RDS", "ncaa_scoreboard_D2_2023.RDS")))

  expect_equal(addresses(load_ncaa_softball_scoreboard, 2012:2025),
               paste0(repo, "ncaa_scoreboard_", 2012:2025, ".RDS"))
  for (d in c("D2", "D3")) {
    expect_equal(addresses(load_ncaa_softball_scoreboard, 2016:2025, d),
                 paste0(repo, "ncaa_scoreboard_", d, "_", 2016:2025, ".RDS"))
  }

  # Two sets of Division III files are saved with a capital D
  expect_equal(addresses(load_ncaa_softball_playerbox, 2021:2022, "Hitting", "D3"),
               paste0(repo, c("D3_hitting_box_scores_2021.RDS", "d3_hitting_box_scores_2022.RDS")))
  expect_equal(addresses(load_ncaa_softball_playerbox, 2020:2021, "Pitching", "D3"),
               paste0(repo, c("D3_pitching_box_scores_2020.RDS", "d3_pitching_box_scores_2021.RDS")))
  expect_equal(addresses(load_ncaa_softball_playerbox, 2023, "Fielding"), paste0(repo, "d1_fielding_box_scores_2023.RDS"))
})
