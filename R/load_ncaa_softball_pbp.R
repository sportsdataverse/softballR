#' Load NCAA PBP
#'
#' @description Play-by-play for the games of an NCAA season. The
#'   softballR-data release holds 2021 to 2023 (D1, D2 and D3); any season up to the
#'   current calendar year is accepted and a season that has not been published
#'   yet returns a `try-error` from the download.
#'
#'   The 2021 to 2023 files were corrected on December 24, 2026. The away team
#'   now bats in the "top" half, in `top_bottom` and in `play_id`; the halves
#'   were reversed before. Rows run inning by inning with the top half first, and
#'   10,361 repeated rows are gone from the 2021 D1 file. Files downloaded
#'   before that date do not match: download them again, and drop any code that
#'   swaps the halves or sorts "bottom" first.
#'
#'   Scores were repaired on December 25, 2026. If you downloaded these files
#'   before that date, download them again. 587 more games now end on the
#'   scoreboard's score, and 17 games that were filed under two ids keep one. The
#'   runs of 191 games are `NA`, because the page gave no usable score for them.
#'   Except for those 17, the counts here and below cover all three divisions'
#'   files, and a game between two divisions is in both files and counts twice.
#'
#'   Known faults that remain in those files:
#'   * Substitutions, and entries with only a steal, a run or an advance, are
#'     mostly missing, so runs and bases do not add up play by play.
#'   * `play_id` does not count those missing entries. The same id from
#'     [ncaa_softball_pbp()] can be a different play: do not join on it.
#'   * The row number in `play_id` starts at 2 in 85,953 top halves, because the
#'     page's header line was counted as row 1. The skipped number is not a play.
#'   * The last score still differs from the scoreboard in 790 games, mostly
#'     because the play that scored is not in the file.
#'   * 1,238 games on the scoreboard have no plays. At least 18 of them are the
#'     second listing of a game whose plays are under its other id.
#' @param season YYYY
#' @param division D1, D2, or D3
#'
#' @return dataframe of the published play by play data for an NCAA season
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

  url <- glue::glue("https://github.com/sportsdataverse/softballR-data/blob/main/data/{division_id}_ncaa_pbp_{season}.RDS?raw=true")

  con <- url(url)

  on.exit(close(con))

  scoreboard <- try(readRDS(con), silent = TRUE)

  return(scoreboard)

}
