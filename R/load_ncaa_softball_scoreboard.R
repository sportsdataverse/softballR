#' Load NCAA Scoreboard
#'
#' @description Supports 2012-2025 for D1 and 2016-2025 for D2 and D3.
#'
#'   The files were repaired in December 2026, most recently on REPAIR_DATE: wrong
#'   team names and ids and the scores of many doubleheaders were corrected, most
#'   missing home scores were filled in, and home and away, which were swapped in
#'   most games of 2018, were put right. If you downloaded them before that date,
#'   download them again.
#'
#'   Known faults that remain:
#'   * The home team is unknown (`NA`) in 1,473 games, mostly D2 and D3 games of
#'     2018, 2019 and 2025 and, in D1, games of 2012 to 2015.
#'   * In about 430 more games the home team shown may belong to the next game on
#'     the page.
#'   * In both cases the away team's name, id and logo can be the home team's. The
#'     name moved but the runs did not, so the runs next to such a name are the
#'     opponent's.
#'   * 14 games show the same team as both away and home.
#'   * The home score is missing in 141 games, 84 of them D2 games of 2024.
#'   * Many doubleheaders of 2012 to 2018 still have rows or scores that are
#'     wrong. (About 735 others were repaired in December 2026.)
#'     - About 410, most of them D1 games of 2012 and 2013, list four rows for
#'       two games: every away score with every home score, or each result twice.
#'     - 56 days of 2013 to 2018 list three rows. Six of them have a box score
#'       for each row. Most others are probably two games and a third row that
#'       repeats one of them or shows a score that never happened.
#'     - About 35 days of 2013 to 2018 list two rows that disagree with a box
#'       score.
#'
#'     The score next to a `game_id` can belong to another row. For 2013 to 2018,
#'     trust the runs in the hitting box scores
#'     ([load_ncaa_softball_playerbox()]), added up by team and `game_id`; not
#'     every game has one. The box scores of 2012 are incomplete, so its days
#'     with two or three rows can't be checked.
#'   * In 815 games of 2018 (75 in D1, 371 in D2 and 369 in D3) home and away
#'     could not be settled, and most are probably still swapped. In about 450 of
#'     them a team is missing. On about 80 days when two teams met twice, one game
#'     was put right and the other could not be, so the teams change sides. The
#'     rest of the 2018 games were settled from the box scores, which list the
#'     visiting team first, so don't swap the whole season. As far as the box
#'     scores show, each team has its own runs, apart from the games in the points
#'     above.
#'   * Some games are listed twice, under two ids: at least 17 in 2021 to 2023,
#'     and more in 2012 to 2018.
#'
#'   Teams from outside the NCAA have no id or logo on the page, so theirs are
#'   `NA`. Keep that in mind when you join on a team id.
#' @param season YYYY format, pass season or vector of seasons
#' @param division "D1", "D2", or "D3"
#'
#' @return dataframe of all games from NCAA website from selected season
#' @importFrom glue glue
#' @export
#'
#' @examples try(load_ncaa_softball_scoreboard(2023:2025))
load_ncaa_softball_scoreboard <- function(season, division = "D1"){

  if(!is.numeric(season)) return("Invalid Input")

  if(!(division %in% c("D1", "D2", "D3"))) stop("Invalid Division")

  # The ceiling is the last season published in softballR-data, for all three divisions
  .check_softball_season(season, floor = if(division == "D1") 2012 else 2016, ceiling = 2025)

  if(length(season) == 1){

    if(division == "D1"){

      url <- glue::glue("https://github.com/sportsdataverse/softballR-data/blob/main/data/ncaa_scoreboard_{season}.RDS?raw=true")

    } else{

      url <- glue::glue("https://github.com/sportsdataverse/softballR-data/blob/main/data/ncaa_scoreboard_{division}_{season}.RDS?raw=true")

    }

    con <- url(url)

    on.exit(close(con))

    scoreboard <- try(readRDS(con), silent = TRUE)

  } else{

    scoreboard <- data.frame()

    for(i in 1:length(season)){

      if(division == "D1"){

        url <- glue::glue("https://github.com/sportsdataverse/softballR-data/blob/main/data/ncaa_scoreboard_{season[i]}.RDS?raw=true")

      } else{

        url <- glue::glue("https://github.com/sportsdataverse/softballR-data/blob/main/data/ncaa_scoreboard_{division}_{season[i]}.RDS?raw=true")

      }

      con <- url(url)

      on.exit(close(con))

      scoreboard <- rbind(scoreboard, try(readRDS(con), silent = TRUE))
    }

  }

  return(scoreboard)

}
