source("scripts/04_merge_ranking_grounds_data.R")
source("scripts/match_statistics.R")

# For the month and format plots, each row describes one group. For the
# paired comparisons, put the estimated difference on the same axis.
interval_plot <- function(x, file, labels = rownames(x), headings = NULL,
                          axis = "Toss advantage (percentage points)") {
  n <- nrow(x)
  paired <- !is.null(headings)
  contrast <- if (paired) rep(c(FALSE, FALSE, TRUE), 2) else rep(FALSE, n)
  ticks <- pretty(range(x$low, x$high, 0), n = 5)
  pos <- rev(seq_len(n))
  if (paired) pos[1:3] <- pos[1:3] + 1.7
  colors <- ifelse(contrast, "#A34010", "#145B83")
  cairo_pdf(file, width = 7.35, height = 1.05 + .34 * n + .94 * paired,
            family = "Helvetica", pointsize = 10)
  on.exit(dev.off())
  par(mar = c(3.4, 12.5, 2, 9.8), mgp = c(1.9, .5, 0), tcl = -.2,
      fg = "#2F3A43", col.axis = "#2F3A43")
  plot(NA, xlim = range(ticks), ylim = c(.4, max(pos) + .6), axes = FALSE,
       xaxs = "i", yaxs = "i", xlab = axis, ylab = "")
  axis(1, at = ticks, labels = gsub("-", "−", ticks, fixed = TRUE))
  ends <- if (paired) list(1:3, 4:6) else list(seq_len(n))
  for (rows in ends) {
    segments(ticks, min(pos[rows]) - .48, ticks, max(pos[rows]) + .48,
             col = ifelse(ticks == 0, "#59636B", "#DFE6EC"))
  }
  segments(x$low, pos, x$high, pos, col = colors, lwd = 2)
  points(x$pp, pos, pch = ifelse(contrast, 18, 19), cex = 1.27, col = colors)
  par(xpd = NA)
  left <- min(ticks) - strwidth("At most 15 points      ")
  right <- max(ticks) + strwidth("   ")
  sizes <- ifelse(contrast, "", format(x$n + x$other_n, big.mark = ",", trim = TRUE))
  text(min(ticks) - strwidth("   "), pos, sizes, adj = 1, cex = .79, col = "#455D70")
  text(min(ticks) - strwidth("   "), max(pos) + 1.04, "n", adj = 1, cex = .85, font = 3)
  text(left, pos, adj = 0, labels = labels, cex = .91, col = "#273846",
       font = ifelse(contrast, 2, 1))
  interval <- sprintf("%+.2f  [%+.2f, %+.2f]", x$pp, x$low, x$high)
  text(right, pos, adj = 0, labels = gsub("-", "−", interval, fixed = TRUE),
       cex = .87, col = colors)
  if (paired) {
    text(left, pos[c(1, 4)] + 1.04, headings, adj = 0, font = 2, col = "#152E41")
  }
  text(right, max(pos) + 1.04, "Estimate [95% CI]", adj = 0, cex = .86, font = 2)
}

home_tests <- function(d) {
  x <- subset(d, team1 == country | team2 == country)
  team <- ifelse(x$team1 == x$country, x$team1_id, x$team2_id)
  won <- x$win_toss == team
  both <- x$umpire_1_country == x$country & x$umpire_2_country == x$country
  test <- function(v) {
    c(matches = length(v), wins = sum(v), p = binom.test(sum(v), length(v))$p.value)
  }
  rbind(venue = test(won), both_on_field = test(won[which(both)]))
}

# A result can be stated in wickets, runs, or an innings and runs.
# The margin comparison is conditional on both winning and the reporting unit.
margins <- function(d) {
  d <- subset(d, score != 0)
  extract <- function(pattern) {
    z <- regmatches(d$outcome, regexec(pattern, d$outcome))
    as.numeric(vapply(z, function(m) m[2], character(1)))
  }
  d$wickets <- extract(" by ([0-9]+) wickets?")
  d$runs <- extract(" by ([0-9]+) runs?")
  d$balls <- extract("with ([0-9]+) balls? remaining")
  d$innings <- as.numeric(grepl(" by an innings", d$outcome))
  rows <- lapply(c("wickets", "runs", "balls", "innings"), function(unit) {
    use <- if (unit == "innings") d$group == "Multi-day" else !is.na(d[[unit]])
    groups <- split(which(use), list(d$group[use], d$score[use]), drop = TRUE)
    do.call(rbind, lapply(groups, function(i) {
      values <- d[[unit]][i]
      data.frame(unit = unit, format = d$group[i[1]], won_toss = d$score[i[1]] == 1,
                 n = length(i), mean = mean(values), median = median(values))
    }))
  })
  do.call(rbind, rows)
}

umpires <- function(d) {
  x <- subset(d, type_of_match == "Test" & documented)
  period <- ifelse(x$date < "1994-01-01", "Before 1994",
                   ifelse(x$date < "2002-04-01", "1994 to March 2002", "April 2002 onward"))
  neutral <- function(z) ifelse(is.na(z) | z == "", NA, z != x$team1 & z != x$team2)
  count <- neutral(x$umpire_1_country) + neutral(x$umpire_2_country)
  home <- x$home_team_id == x$team1_id | x$home_team_id == x$team2_id
  do.call(rbind, lapply(split(seq_len(nrow(x)), factor(period, c("Before 1994", "1994 to March 2002", "April 2002 onward"))), function(i) {
    j <- i[which(home[i])]
    wins <- sum(x$home_team_id[j] == x$win_toss[j])
    ci <- binom.test(wins, length(j))$conf.int
    data.frame(matches = length(i), zero = sum(count[i] == 0, na.rm = TRUE),
               one = sum(count[i] == 1, na.rm = TRUE), two = sum(count[i] == 2, na.rm = TRUE),
               unknown = sum(is.na(count[i])), home = length(j), wins = wins,
               pct = 100 * wins / length(j), low = 100 * ci[1], high = 100 * ci[2])
  }))
}

main <- function() {
  set.seed(97689)
  d <- read_matches()
  a <- analyze(d)
  out <- do.call(rbind, a)
  dir.create("results", showWarnings = FALSE)
  write.csv(data.frame(group = rownames(out), out), "results/gaps.csv", row.names = FALSE)
  write.csv(margins(d), "results/margins.csv", row.names = FALSE)
  h <- home_tests(d)
  write.csv(data.frame(group = rownames(h), h), "results/home.csv", row.names = FALSE)
  u <- umpires(d)
  write.csv(data.frame(period = rownames(u), u), "results/umpires.csv", row.names = FALSE)
  unknown <- attr(d, "unassigned")
  limits <- 100 * (sum(d$score[d$documented]) + c(-1, 1) * unknown["decisive"]) /
    (sum(d$documented) + unknown["total"])
  compare <- function(row) {
    sprintf("$%.2f$ points (95\\%% interval $[%.2f, %.2f]$, $p=%.3f$)",
            row$pp, row$low, row$high, row$p)
  }
  values <- c(
    Pooled = sprintf("%.2f", a$sample$pp[1]),
    PooledLow = sprintf("%.2f", a$sample$low[1]),
    PooledHigh = sprintf("%.2f", a$sample$high[1]),
    DayDL = compare(a$revision[3, ]),
    ShortDL = compare(a$revision[6, ]),
    DayNight = compare(a$schedule[3, ]),
    ShortNight = compare(a$schedule[6, ]),
    HomeP = sprintf("%.3f", prop.test(u$wins, u$home, correct = FALSE)$p.value),
    Lower = sprintf("%.2f", limits[1]), Upper = sprintf("%.2f", limits[2])
  )
  writeLines(sprintf("\\newcommand{\\%s}{%s}", names(values), values), "write_up/estimates.tex")
  print(attr(d, "flow"))
  print(unknown)
  print(limits)
  print(prop.test(u$wins, u$home, correct = FALSE))
  print(round(a$revision, 3))
  interval_plot(a$format, "figs/winbyType.pdf")
  # Keep the order of the panels in the original figures.
  paired_plot <- function(tab, file, flag) {
    rows <- c(4:6, 1:3)
    headings <- sub(" .*", "", rownames(tab)[c(4, 1)])
    labels <- rep(group_names[[flag]], 2)
    stopifnot(identical(rownames(tab)[rows], paste(rep(headings, each = 3), labels)))
    interval_plot(tab[rows, ], file, labels, headings)
  }
  paired_plot(a$revision, "figs/winbyDL.pdf", "revised")
  paired_plot(a$schedule, "figs/winbyDayNight.pdf", "night")
  paired_plot(a$rating, "figs/winbyRank.pdf", "wide")
  interval_plot(a$season[6:1, ], "figs/winbyMonthEngland.pdf", month.abb[9:4])
  interval_plot(a$team[7:1, ], "figs/winbyCountry.pdf",
                axis = "Difference in winning percentages (percentage points)")
}

if (sys.nframe() == 0L) main()
