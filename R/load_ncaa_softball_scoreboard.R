#' Load NCAA Scoreboard
#'
#' @description Supports 2012-2024 for D1 and 2016-2024 for D2 and D3.
#'
#'   The files were repaired on December 25, 2026: team names, team ids and
#'   missing home scores were filled in. Download files from before that date
#'   again. The home team is still unknown (`NA`) in some games, mostly D2 and D3
#'   games of 2018 and 2019; there the away columns can hold the home team.
#' @param season YYYY format, pass season or vector of seasons
#' @param division "D1", "D2", or "D3"
#'
#' @return dataframe of all games from NCAA website from selected season
#' @importFrom glue glue
#' @export
#'
#' @examples try(load_ncaa_softball_scoreboard(2022:2024))
load_ncaa_softball_scoreboard <- function(season, division = "D1"){

  if(!is.numeric(season)) return("Invalid Input")

  if(!(division %in% c("D1", "D2", "D3"))) stop("Invalid Division")

  if(min(season) < 2012 | max(season) > 2024) stop("Invalid Season")
  if(min(season) < 2016 & division != "D1") stop("Invalid Season")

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
