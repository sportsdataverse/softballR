#' Load NCAA Player Box Scores
#'
#' @description Hitting: D1 from 2012, D2 and D3 from 2016. Pitching: D1 from
#'   2015, D2 and D3 from 2016. Fielding: D1 2023 only. Any season up to the
#'   current calendar year is accepted; one the release has not published yet
#'   fails at the download.
#' @param season YYYY can also use vector of years
#' @param category Hitting, Pitching, or Fielding
#' @param division D1, D2, or D3
#' @importFrom glue glue
#' @importFrom stringr str_replace
#'
#' @return dataframe of all box scores from NCAA website from selected season
#' @export
#'
#' @examples try(load_ncaa_softball_playerbox(2021:2024, category = "Hitting"))
load_ncaa_softball_playerbox <- function(season = 2024, category, division = "D1"){

  if(!(category %in% c("Hitting", "Pitching", "Fielding"))) return("Invalid Category")

  if(category == "Fielding" & (length(season) > 1 | season[1] != 2023)) return("Only includes 2023 data... for now")

  # first season the softballR-data release ships per division and category
  floor <- if (division == "D1") c(Hitting = 2012, Pitching = 2015, Fielding = 2023)[[category]] else 2016
  .check_softball_season(season, floor = floor)

  if(!(division %in% c("D1", "D2", "D3"))) stop("Invalid Division")

  division <- stringr::str_replace(division, "D", "d")

  url <- c()

  if(category == "Hitting"){

    for(i in season){
      if(division == "d3" & category == "Hitting" & i == 2021) {url <- c(url, "https://github.com/sportsdataverse/softballR-data/blob/main/data/D3_hitting_box_scores_2021.RDS?raw=true"); next}

      url <- c(url, glue::glue("https://github.com/sportsdataverse/softballR-data/blob/main/data/{division}_hitting_box_scores_{i}.RDS?raw=true"))
    }

  } else if(category == "Pitching"){

    for(i in season){
      if(division == "d3" & category == "Pitching" & i %in% 2016:2020) {url <- c(url, glue::glue("https://github.com/sportsdataverse/softballR-data/blob/main/data/D3_pitching_box_scores_{i}.RDS?raw=true")); next}
      
      url <- c(url, glue::glue("https://github.com/sportsdataverse/softballR-data/blob/main/data/{division}_pitching_box_scores_{i}.RDS?raw=true"))
    }

  } else if(category == "Fielding"){

    url <- glue::glue("https://github.com/sportsdataverse/softballR-data/blob/main/data/d1_fielding_box_scores_2023.RDS?raw=true")

  }

  box <- data.frame()

  for(i in url){

    con <- url(i)

    on.exit(close(con))

    box <- bind_rows(box, readRDS(con))

  }

  return(box)

}
