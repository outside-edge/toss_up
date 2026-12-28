# One record per match. Keep the archive's original filters for replication.
prepare_matches <- function(raw, grounds, ratings) {
  chosen <- nzchar(trimws(raw$bat_or_bowl)) & !is.na(raw$bat_or_bowl)
  played <- !grepl("No result", raw$outcome, fixed = TRUE)
  # Among otherwise eligible matches with no choice, team two always gets toss credit.
  # The recorded outcome can still help bound the effect of missing assignments.
  unknown <- raw[!chosen & !grepl("no result|abandon|cancel|walkover",
                                  raw$outcome, ignore.case = TRUE), ]
  stopifnot(all(unknown$win_toss == unknown$team2_id),
            all((unknown$win_game == 0) == grepl("^Match (drawn|tied)", unknown$outcome)))
  d <- raw[chosen & played, ]
  stopifnot(
    !anyNA(d[c("url", "match_id", "team1_id", "team2_id", "win_toss",
              "win_game", "outcome", "duckworth_lewis", "day_n_night")]),
    all(nzchar(d$url)), !anyDuplicated(d$url), !anyDuplicated(d$match_id),
    all(d$team1_id != d$team2_id),
    all(d$win_toss == d$team1_id | d$win_toss == d$team2_id),
    all(d$win_game == 0 | d$win_game == d$team1_id | d$win_game == d$team2_id),
    all(d$duckworth_lewis %in% 0:1),
    all(d$day_n_night %in% c("day match", "night match", "day/night match"))
  )
  d$score <- ifelse(d$win_game == 0, 0, ifelse(d$win_game == d$win_toss, 1, -1))
  d$documented <- d$win_game != 0 | grepl("drawn|tied", d$outcome)
  d$marked <- grepl("Women|Youth", d$type_of_match) |
    d$youth.women %in% c("women", "youth")
  d$night <- grepl("night", d$day_n_night)
  d$revised <- d$duckworth_lewis == 1
  d$format <- sub("^(Women's |Youth |Unofficial )", "", d$type_of_match)
  groups <- c("First-class" = "Multi-day", Test = "Multi-day",
              "List A" = "One-day", ODI = "One-day", Twenty20 = "Twenty20",
              T20 = "Twenty20", T20I = "Twenty20")
  d$group <- unname(groups[d$format])
  d$international <- d$format %in% c("Test", "ODI", "T20I")
  date <- as.Date(trimws(d$date), format = "%Y-%m-%d")
  d$month <- as.integer(format(date, "%m"))
  d$year <- as.integer(format(date, "%Y"))
  stopifnot(!anyNA(date), !anyNA(d$group), !anyDuplicated(trimws(grounds$ground)))
  d$country <- grounds$country[match(trimws(d$ground), trimws(grounds$ground))]

  # Use the preceding month so the result cannot enter its own rating.
  key <- function(kind, country, year, month) {
    paste(tolower(kind), tolower(country), year, month, sep = "|")
  }
  keys <- with(ratings, key(format, country, year, month))
  stopifnot(!anyDuplicated(keys))
  rating <- function(team) {
    k <- key(d$type_of_match, team, d$year - (d$month == 1),
             (d$month - 2) %% 12 + 1)
    value <- ratings$rating[match(k, keys)]
    value[d$marked | value <= 0 | !d$type_of_match %in% c("Test", "ODI")] <- NA
    value
  }
  d$rating_gap <- abs(rating(d$team1) - rating(d$team2))
  attr(d, "unassigned") <- c(total = nrow(unknown), decisive = sum(unknown$win_game != 0))
  attr(d, "flow") <- c(records = nrow(raw), missing_choice = sum(!chosen),
                        no_result = sum(chosen & !played), retained = nrow(d))
  d
}

read_matches <- function(path = "data") {
  read_table <- function(file) {
    read.csv(file.path(path, file), stringsAsFactors = FALSE)
  }
  prepare_matches(read_table("final_output.csv"), read_table("grounds.csv"),
                  rbind(read_table("rankings_test.csv"), read_table("rankings_odi.csv")))
}
