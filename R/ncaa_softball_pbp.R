#' Get NCAA play-by-play data for a game
#'
#' @param game_id NCAA contest ID, as in `stats.ncaa.org/contests/{game_id}`
#' @description Reads the play-by-play page of one game on stats.ncaa.org. Every
#'   entry on the page is kept, in page order: plate appearances, steals, runs
#'   and advances on their own row, and substitutions.
#'
#' @return A tibble with one row per page entry:
#'
#'  |col_name       |types     |description                                                            |
#'  |:--------------|:---------|:----------------------------------------------------------------------|
#'  |team           |character |Team at bat.                                                           |
#'  |away_team_runs |character |Runs so far of the away team, the one that bats first.                 |
#'  |opponent       |character |Team in the field.                                                     |
#'  |home_team_runs |character |Runs so far of the home team.                                          |
#'  |inning         |integer   |Inning number.                                                         |
#'  |top_bottom     |character |Half of the inning: "top" when the away team bats, otherwise "bottom". |
#'  |events         |character |Text of the entry.                                                     |
#'  |game_id        |numeric   |The `game_id` passed in.                                               |
#'  |play_id        |character |`game_id`, inning, half (0 top, 1 bottom) and row, joined with "_".    |
#'
#' @importFrom glue glue
#' @importFrom rvest read_html html_table
#' @export
#'
#' @examples
#' try(ncaa_softball_pbp(2377327))
ncaa_softball_pbp <- function(game_id){

  tables <- glue::glue("https://stats.ncaa.org/contests/{game_id}/play_by_play") %>%
    rvest::read_html() %>%
    rvest::html_table()

  .parse_ncaa_softball_pbp(tables, game_id)

}

# The page has one table per inning: away team, "Score" (away-home), home team.
.parse_ncaa_softball_pbp <- function(tables, game_id){

  innings <- Filter(function(x) ncol(x) == 3 && identical(names(x)[2], "Score"), tables)

  if(length(innings) == 0) stop("No play-by-play found for game ", game_id)

  teams <- names(innings[[1]])[c(1, 3)]

  plays <- lapply(seq_along(innings), function(i){

    # html_table() reads an empty column as logical NA
    inning <- lapply(innings[[i]], function(x) ifelse(is.na(x), "", as.character(x)))
    away <- inning[[1]]
    home <- inning[[3]]

    # A play has text on one side; the inning ends with a "R: 0, H: 0, E: 0, LOB: 0" line
    keep <- xor(away != "", home != "") & !grepl("^R: [0-9]+, H: ", paste0(away, home))
    top <- away[keep] != ""
    score <- strsplit(inning[[2]][keep], "-", fixed = TRUE)

    dplyr::tibble(team = ifelse(top, teams[1], teams[2]),
                  away_team_runs = vapply(score, `[`, character(1), 1),
                  opponent = ifelse(top, teams[2], teams[1]),
                  home_team_runs = vapply(score, `[`, character(1), 2),
                  inning = rep(i, sum(keep)),
                  top_bottom = ifelse(top, "top", "bottom"),
                  events = ifelse(top, away[keep], home[keep]),
                  row = ifelse(top, cumsum(top), cumsum(!top)))

  })

  pbp <- dplyr::bind_rows(plays)

  pbp$game_id <- rep(game_id, nrow(pbp))
  pbp$play_id <- paste(game_id, pbp$inning, as.numeric(pbp$top_bottom == "bottom"), pbp$row, sep = "_")
  pbp$row <- NULL

  pbp

}
