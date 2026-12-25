# Season-range check shared by the release loaders. The floor is the first
# season the softballR-data release ships for that asset
# (rules/college_softball.yaml#college_softball-2016-softballr-player-box-release-floor).
# The ceiling defaults to the current calendar year, so a new season needs no code
# change and an unpublished season fails at the download, not here. A loader can
# pass its last published season as the ceiling instead; raise it when a new file
# is published.
.check_softball_season <- function(season, floor, ceiling = as.integer(format(Sys.Date(), "%Y"))) {
  if (!is.numeric(season) || length(season) == 0 || anyNA(season) ||
      any(season < floor | season > ceiling)) {
    stop(sprintf("Invalid season: %s. Valid seasons are %d-%d.",
                 paste(season, collapse = ", "), as.integer(floor), as.integer(ceiling)),
         call. = FALSE)
  }
  invisible(season)
}
