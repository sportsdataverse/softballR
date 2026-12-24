#' Load NCAA PBP
#'
#' @description Play-by-play for every game of an NCAA season. The
#'   softballR-data release holds 2021 to 2023 (D1, D2 and D3); any season up to the
#'   current calendar year is accepted and a season that has not been published
#'   yet returns a `try-error` from the download.
#'
#'   Known faults in the published 2021 to 2023 files:
#'   * `top_bottom` is the wrong way round: plays marked "bottom" are the away
#'     team's, played in the top of the inning. The half inside `play_id` is
#'     wrong the same way.
#'   * Substitutions, and entries with only a steal, a run or an advance, are
#'     mostly missing, so runs and bases do not add up play by play.
#'   * `play_id` counts only the rows kept. The same id from
#'     [ncaa_softball_pbp()] is a different play: do not join on it.
#'   * 10,361 rows of the 2021 D1 file are repeated. `dplyr::distinct()` drops
#'     them.
#'   * About half the games of the 2023 D2 file have their innings out of order.
#'     Within a game, sort by `inning`, then `top_bottom` ("bottom" first,
#'     because of the first fault), then the last number of `play_id`
#'     as a number.
#' @param season YYYY
#' @param division D1, D2, or D3
#'
#' @return dataframe of all play by play data for an NCAA season
#' @importFrom glue glue
#' @importFrom stringr str_replace
#' @export
#'
#' @examples try(load_ncaa_softball_pbp(2023))
load_ncaa_softball_pbp <- function(season, division = "D1"){

  if(!is.numeric(season)) stop("Invalid Input")

  .check_softball_season(season, floor = 2021)

  if(!(division %in% c("D1", "D2", "D3"))) stop("Invalid division")

  division_id <- stringr::str_replace(division, "D", "d")

  url <- glue::glue("https://github.com/tmking2002/softballR-data/blob/main/data/{division_id}_ncaa_pbp_{season}.RDS?raw=true")

  con <- url(url)

  on.exit(close(con))

  scoreboard <- try(readRDS(con), silent = TRUE)

  return(scoreboard)

}
