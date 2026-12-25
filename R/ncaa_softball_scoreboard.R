#' Get all NCAA softball scores for a given day
#'
#' @author Tyson King
#' @description Supports 2016-2025. Every team is named, including teams from
#'   outside the NCAA. Those have no id or logo on the page, so theirs are `NA`.
#'   A game whose team name can't be read is kept, with an `NA` name and a message.
#' @param date "YYYY-MM-DD"
#' @param division "D1", "D2", or "D3"
#'
#' @return data frame of date, team names and their scores
#' @importFrom lubridate month year day
#' @importFrom stringr str_remove_all
#' @importFrom dplyr case_when distinct filter mutate
#' @importFrom rvest read_html html_attr html_elements html_text
#' @importFrom glue glue
#' @export
#'
#' @examples
#' date = "2022-03-05"
#' try(ncaa_softball_scoreboard(date))
ncaa_softball_scoreboard <- function(date, division = "D1"){

  if(as.Date(date) >= Sys.Date()){
    stop("Invalid Date")
  }

  if(!(division %in% c("D1", "D2", "D3"))) stop("Invalid Division")

  if(!(is(date, "Date"))){

    year <- try(strsplit(date, "-")[[1]][1])
    month <- try(strsplit(date, "-")[[1]][2])
    day <- try(strsplit(date, "-")[[1]][3])

  } else{

    month <- lubridate::month(date)
    day <- lubridate::day(date)
    year <- lubridate::year(date)

  }

  division_id <- dplyr::case_when(division == "D1" & year == 2025 ~ 18503,
                                  division == "D1" & year == 2024 ~ 18261,
                                  division == "D1" & year == 2023 ~ 18101,
                                  division == "D1" & year == 2022 ~ 17840,
                                  division == "D1" & year == 2021 ~ 17540,
                                  division == "D1" & year == 2020 ~ 17103,
                                  division == "D1" & year == 2019 ~ 16820,
                                  division == "D1" & year == 2018 ~ 15196,
                                  division == "D1" & year == 2017 ~ 13300,
                                  division == "D1" & year == 2016 ~ 12981,
                                  division == "D2" & year == 2025 ~ 18504,
                                  division == "D2" & year == 2024 ~ 18264,
                                  division == "D2" & year == 2023 ~ 18102,
                                  division == "D2" & year == 2022 ~ 17841,
                                  division == "D2" & year == 2021 ~ 17541,
                                  division == "D2" & year == 2020 ~ 17104,
                                  division == "D2" & year == 2019 ~ 16821,
                                  division == "D2" & year == 2018 ~ 15197,
                                  division == "D2" & year == 2017 ~ 13301,
                                  division == "D2" & year == 2016 ~ 12980,
                                  division == "D3" & year == 2025 ~ 18505,
                                  division == "D3" & year == 2024 ~ 18265,
                                  division == "D3" & year == 2023 ~ 18103,
                                  division == "D3" & year == 2022 ~ 17842,
                                  division == "D3" & year == 2021 ~ 17542,
                                  division == "D3" & year == 2020 ~ 17105,
                                  division == "D3" & year == 2019 ~ 16822,
                                  division == "D3" & year == 2018 ~ 15198,
                                  division == "D3" & year == 2017 ~ 13302,
                                  division == "D3" & year == 2016 ~ 12982)


  games_df <- glue::glue("https://stats.ncaa.org/season_divisions/{division_id}/livestream_scoreboards?utf8=%E2%9C%93&season_division_id=&game_date={month}%2F{day}%2F{year}&conference_id=0&tournament_id=&commit=Submit") %>%
    rvest::read_html() %>%
    .parse_ncaa_softball_scoreboard()

  print(paste0(date, ": completed"))

  return(games_df)

}

# A game is every <tr id="contest_{game_id}">, one per team. A team from outside
# the NCAA has an empty logo cell and no link, only its name in the next cell, so
# each team is read from the cells in front of its own score.
.parse_ncaa_softball_scoreboard <- function(page){

  rows <- rvest::html_elements(page, "tr[id^='contest_']")

  if(length(rows) == 0) return(NULL)

  ids <- stringr::str_remove_all(rvest::html_attr(rows, "id"), "contest_")

  clean <- function(x) trimws(gsub("[[:space:]]+", " ", x))

  # The first text of a node, without what follows a line break in it
  first_text <- function(node) clean(rvest::html_text(rvest::html_element(node, xpath = "./text()[normalize-space()]")))

  read_team <- function(score, side, id){

    cells <- rvest::html_elements(score, xpath = "ancestor::td[1]/preceding-sibling::td[not(@rowspan)]")
    text <- clean(rvest::html_text(cells))
    link <- rvest::html_attr(rvest::html_element(cells, "a[target='TEAMS_WIN']"), "href")

    at <- which(!is.na(link) & text != "")[1]
    if(is.na(at)) at <- which(text[-1] != "" & text[-length(text)] == "")[1] + 1
    if(is.na(at)) message("No ", side, " team name found for game ", id)

    # The logo is in the cell before the name
    logo <- if(is.na(at) || at == 1) NA else rvest::html_attr(rvest::html_element(cells[at - 1], "img"), "src")

    # The name can carry a rank and a record: "#4 Piedmont (25-18)"
    team <- c(stringr::str_remove_all(text[at], "^#[0-9]+ | \\([0-9]+(-[0-9]+)+\\)$"),
              sub(".*/teams/", "", link[at]), logo, first_text(score))

    names(team) <- paste0(side, c("_team", "_team_id", "_team_logo", "_team_runs"))

    as.data.frame(as.list(team))

  }

  games <- lapply(unique(ids), function(id){

    game <- rows[ids == id]

    if(any(grepl("Canceled|Ppd", rvest::html_text(game)))) return(NULL)

    status <- first_text(rvest::html_elements(game, "div[class^='livestream']"))
    scores <- rvest::html_elements(game, "div[id^='score_']")

    if(!("Final" %in% status) || length(scores) < 2) return(NULL)

    game_date <- clean(rvest::html_text(rvest::html_elements(game, "td[rowspan='2']"))[1])

    cbind(read_team(scores[1], "away", id), read_team(scores[2], "home", id),
          data.frame(game_date, game_id = id, status = "Final"))

  })

  games <- do.call(rbind, games)

  if(is.null(games)) return(NULL)

  games %>%
    dplyr::filter(!is.na(away_team_runs)) %>%
    dplyr::mutate(home_team_runs = as.numeric(home_team_runs),
                  away_team_runs = as.numeric(away_team_runs),
                  game_date = stringr::str_remove_all(game_date, " \\([12]\\)| ?\\*If necessary")) %>%
    dplyr::distinct()

}
