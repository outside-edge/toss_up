# Resampling n whole matches is equivalent to drawing n scores from their
# empirical distribution. The multinomial avoids storing an n by B matrix.
resample_means <- function(x, B) {
  if (any(x == .5)) {
    stopifnot(all(x %in% c(0, .5, 1)))
    return((resample_means(2 * x - 1, B) + 1) / 2)
  }
  stopifnot(length(x) >= 2L, all(x %in% -1:1))
  freq <- tabulate(x + 2L, nbins = 3L)
  draws <- rmultinom(B, length(x), freq)
  (draws[3, ] - draws[1, ]) / length(x)
}

# A single mean, or a difference of means for two disjoint groups.
gap <- function(x, y = NULL, B = 50000L) {
  point <- mean(x)
  variance <- var(x) / length(x)
  boot <- resample_means(x, B)
  if (!is.null(y)) {
    point <- point - mean(y)
    variance <- variance + var(y) / length(y)
    boot <- boot - resample_means(y, B)
  }
  se <- sqrt(variance)
  ci <- point + c(-1, 1) * qnorm(0.975) * se
  pct <- quantile(boot, c(0.025, 0.975), names = FALSE)
  data.frame(n = length(x), net = sum(x), other_n = length(y), other_net = sum(y),
             pp = 100 * point, se = 100 * se, low = 100 * ci[1], high = 100 * ci[2],
             p = if (se > 0) 2 * pnorm(-abs(point) / se) else NA_real_,
             boot_se = 100 * sd(boot), boot_low = 100 * pct[1], boot_high = 100 * pct[2])
}

format_names <- c("Multi-day" = "FC/TEST", "One-day" = "LISTA/ODI",
                  Twenty20 = "T20/T20I", Test = "TEST", ODI = "ODI")
group_names <- list(revised = c("D/L", "No D/L", "Difference"),
                    night = c("Day/Night", "Day", "Difference"),
                    wide = c("Over 15", "15 or fewer", "Difference"))

compare_groups <- function(d, flag) {
  stopifnot(is.logical(flag), !anyNA(flag), length(flag) == nrow(d),
            !anyDuplicated(d$match_id))
  a <- d$score[flag]
  b <- d$score[!flag]
  rbind(yes = gap(a), no = gap(b), difference = gap(a, b))
}

team_gap <- function(d, team) {
  # Each side's record includes the other side's result in the same match.
  rows <- subset(d, team1 == team | team2 == team)
  id <- ifelse(rows$team1 == team, rows$team1_id, rows$team2_id)
  won <- rows$win_toss == id
  # A draw earns half a win in the team summaries. The archive records
  # regulation ties with no win for either side.
  score <- as.integer(rows$win_game == id) + .5 * grepl("Match drawn", rows$outcome)
  gap(score[won], score[!won])
}

gap_table <- function(d, groups) {
  do.call(rbind, lapply(groups, function(take) {
    stopifnot(length(take) == nrow(d), !anyNA(take))
    gap(d$score[take])
  }))
}

by_format <- function(d, flag, kinds = c("One-day", "Twenty20"), key = "group") {
  do.call(rbind, lapply(kinds, function(kind) {
    x <- d[d[[key]] == kind, ]
    out <- compare_groups(x, x[[flag]])
    rownames(out) <- paste(format_names[kind], group_names[[flag]])
    out
  }))
}

analyze <- function(d) {
  stopifnot(!anyDuplicated(d$match_id))
  kinds <- c("Multi-day", "One-day", "Twenty20")
  teams <- c("Australia", "England", "India", "New Zealand", "Pakistan",
             "Sri Lanka", "West Indies")
  eng <- subset(d, country == "England")
  rated <- subset(d, !is.na(rating_gap))
  rated$wide <- rated$rating_gap > 15
  schedule <- by_format(d, "night")
  revision <- by_format(d, "revised")
  list(
    sample = gap_table(d, list(Archive = rep(TRUE, nrow(d)),
                               Documented = d$documented, Unmarked = !d$marked,
                               Both = d$documented & !d$marked)),
    format = gap_table(d, setNames(lapply(kinds, function(k) d$group == k), format_names[kinds])),
    revision = revision, schedule = schedule,
    rating = by_format(rated, "wide", c("Test", "ODI"), "type_of_match"),
    season = gap_table(eng, setNames(lapply(4:9, function(m) eng$month == m),
                                     month.name[4:9])),
    team = do.call(rbind, setNames(lapply(teams, function(k) team_gap(d, k)), teams)),
    documented_revision = by_format(subset(d, documented), "revised"),
    unmarked_revision = by_format(subset(d, documented & !marked), "revised")
  )
}
