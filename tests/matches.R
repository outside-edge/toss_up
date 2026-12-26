source("scripts/05_cricket.R")

fails <- function(expr) inherits(try(force(expr), silent = TRUE), "try-error")
stopifnot(fails(resample_means(c(0, 2), 3)), fails(resample_means(c(0, NA), 3)))
# Four equally likely ordered resamples of a win and a loss.
set.seed(724)
draws <- resample_means(c(-1, 1), 50000)
stopifnot(max(abs(tabulate(draws + 2, 3) / length(draws) - c(.25, .5, .25))) < .01)
half <- resample_means(c(0, .5, 1), 50000)
stopifnot(abs(mean(half) - .5) < .005, abs(var(half) - 1/18) < .002)

d <- read_matches()
stopifnot(identical(unname(attr(d, "flow")), c(44224L, 2395L, 769L, 41060L)),
          all(attr(d, "unassigned") == c(total = 1354, decisive = 1104)),
          all(table(d$score) == c(16403, 7124, 17533)),
          sum(d$documented) == 41051, sum(d$documented & !d$marked) == 37334,
          fails(analyze(rbind(d, d[1, ]))),
          fails(compare_groups(d[1:4, ], c(TRUE, TRUE, FALSE, NA))))
set.seed(97689)
a <- analyze(d)
stopifnot(abs(a$sample$pp[1] - 100 * (17533 - 16403) / 41060) < 1e-10,
          all(rownames(a$format) == c("FC/TEST", "LISTA/ODI", "T20/T20I")),
          all(round(a$team$pp, 2) == c(1.33, 2.29, 3.09, -2.38, 1.01, 3.85, 1.50)),
          all(round(a$rating$pp[c(3, 6)], 2) == c(-6.84, 3.50)),
          all(round(a$schedule$pp[c(3, 6)], 2) == c(3.03, -.95)))

# From published score counts, sum of squares equals the number of decisions.
check_group <- function(row, wins, losses, neutral, expected_p) {
  n <- wins + losses + neutral
  net <- wins - losses
  v <- (wins + losses - net^2 / n) / (n * (n - 1))
  stopifnot(all(c(row$n, row$other_n) == n),
            all(c(row$net, row$other_net) == net),
            abs(row$pp - 100 * sum(c(1, -1) * net / n)) < 1e-10,
            abs(row$se - 100 * sqrt(sum(v))) < 1e-10,
            abs(row$boot_se / row$se - 1) < .02,
            row$boot_low < 0, row$boot_high > 0, round(row$p, 3) == expected_p)
}
check_group(a$revision["LISTA/ODI Difference", ], c(581, 8702), c(521, 8164),
            c(20, 114), .475)
check_group(a$revision["T20/T20I Difference", ], c(102, 2563), c(94, 2503),
            c(9, 81), .695)
z <- subset(d, group == "One-day")
swapped <- compare_groups(z[nrow(z):1, ], rev(!z$revised))
stopifnot(abs(swapped$pp[3] + a$revision$pp[3]) < 1e-10,
          abs(swapped$se[3] - a$revision$se[3]) < 1e-10)
u <- umpires(d)
stopifnot(all(u$wins == c(650, 177, 292)), all(u$home == c(1224, 352, 577)),
          all(rowSums(u[c("zero", "one", "two", "unknown")]) == u$matches),
          all(home_tests(d)[, "wins"] == c(2892, 1358)))
toy <- data.frame(score = c(1, -1), outcome = c("A won by 1 run", "B won by 2 runs"),
                  group = "One-day")
stopifnot(all(sort(margins(toy)$mean) == c(1, 2)), nrow(margins(toy)) == 2)
cat("Match counts, intervals, resampling, umpiring periods and margins passed.\n")
