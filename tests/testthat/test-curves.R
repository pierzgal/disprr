# Tests for 0.5.0: magnitude_curve(), threshold_curve() and their plots.
# All elections are SIMULATED DATA with fixed seeds.

all_methods <- c("dh", "sl", "msl", "danish", "hsl", "hh", "imperiali", "wb",
                 "jef", "ad", "hb", "hamilton")

# The same averages from a separate, complete simulate_E() run. simulate_E()
# rounds each index to 3 or 4 significant digits, hence the tolerance.
full_run <- function(...) {
  s <- simulate_E(seed = 3, dist = "dirichlet", ...)
  se <- s$Seat_Excess
  total <- tapply(se$Votes, se$ElectionID, sum)
  lost <- tapply(se$Votes * (se$Seats == 0), se$ElectionID, sum)
  c(colMeans(s$Disproportionality_per_elec[c("LHI", "GHI", "SLI")]),
    LostVotes = mean(lost / total))
}
measures <- c("LHI", "GHI", "SLI", "LostVotes")

test_that("every point of threshold_curve equals a separate full run", {
  for (level in c("country", "district")) for (nd in c(1, 5)) {
    d <- threshold_curve(3, np = 8, nd = nd, ne = 6, TS = 50, level = level,
                         thresholds = c(0, 0.04, 0.1),
                         methods = c("dh", "ad", "hamilton"))
    expect_equal(nrow(d), 9)
    for (r in seq_len(nrow(d))) {
      t <- d$Threshold[r]
      expected <- full_run(np = 8, nd = nd, ne = 6, TS = 50,
        formula = d$Method[r],
        threshold = if (level == "district") t else 0,
        threshold_country = if (level == "country") t else 0)
      expect_equal(unlist(d[r, measures]), expected, tolerance = 5e-3,
                   info = paste(level, nd, d$Method[r], t))
    }
  }
})

test_that("every point of magnitude_curve equals a separate full run", {
  limits <- list(c(0, 0), c(0.05, 0), c(0.02, 0.06))
  for (l in limits) {
    d <- magnitude_curve(3, np = 6, ne = 6, TS = 40, nd_values = c(1, 8),
                         methods = all_methods, threshold = l[1],
                         threshold_country = l[2])
    expect_equal(d$DM, rep(c(40, 5), each = 12))
    for (r in seq_len(nrow(d))) {
      expected <- full_run(np = 6, nd = d$Districts[r], ne = 6, TS = 40,
        formula = d$Method[r], threshold = l[1], threshold_country = l[2])
      expect_equal(unlist(d[r, measures]), expected, tolerance = 5e-3,
                   info = paste(l[1], l[2], d$Method[r], d$Districts[r]))
    }
  }
})

test_that("the two curves agree where their settings are the same", {
  a <- magnitude_curve(1, np = 7, ne = 10, TS = 60, nd_values = 6,
                       threshold_country = 0.05, phi = 40, ordered = FALSE)
  b <- threshold_curve(1, np = 7, nd = 6, ne = 10, TS = 60, thresholds = 0.05,
                       phi = 40, ordered = FALSE)
  expect_equal(a[measures], b[measures])
  c <- threshold_curve(1, np = 7, nd = 6, ne = 10, TS = 60, thresholds = 0.05)
  expect_false(isTRUE(all.equal(b[measures], c[measures])))
})

test_that("lost votes never fall when a country threshold rises", {
  d <- threshold_curve(1, np = 9, nd = 6, ne = 10, TS = 100)
  for (x in split(d, d$Method)) expect_true(all(diff(x$LostVotes) >= -1e-12))
  expect_gt(max(d$LostVotes), 0)
})

test_that("a district without seats is allowed", {
  d <- magnitude_curve(1, np = 4, ne = 10, TS = 12, nd_values = 12,
                       formula_dist = "hamilton", methods = "dh",
                       dist = "lnorm", mean = 8, sd = 1.5, max = 1e5)
  s <- sampleElectionData(1, "lnorm", np = 4, nd = 12, ne = 10, mean = 8,
                          sd = 1.5, max = 1e5, TS = 12,
                          formula_dist = "hamilton")
  expect_true(any(unlist(s$Seats_Dist) == 0))
  expect_false(anyNA(d$GHI))
})

test_that("a party exactly at the threshold is kept", {
  s <- list(Votes_Dist_Party = array(c(5, 95, 15, 85), c(2, 2, 1)))
  keep <- function(limit, level) !.excluded(s, limit, level)[1, , 1]
  expect_equal(keep(0.05, "district"), c(TRUE, TRUE))
  expect_equal(keep(0.06, "district"), c(FALSE, TRUE))
  expect_equal(keep(0.10, "country"), c(TRUE, TRUE))
  expect_equal(keep(0.11, "country"), c(FALSE, FALSE))
})

test_that("averages are NA where a district has no party left", {
  d <- threshold_curve(1, np = 6, nd = 3, ne = 5, TS = 30, methods = "dh",
                       thresholds = c(0, 0.9), level = "district")
  expect_equal(is.na(d$GHI), c(FALSE, TRUE))
  p <- plot_threshold_curve(d)
  expect_no_warning(ggplot2::ggplot_build(p))
  expect_match(p$labels$subtitle, "Points are missing")
  expect_error(plot_threshold_curve(d[2, ]), "Nothing to draw")
})

test_that("default numbers of districts leave 5 seats per district", {
  nd <- function(TS) magnitude_curve(1, np = 3, ne = 2, TS = TS,
                                     methods = "dh")$Districts
  expect_equal(nd(3), 1)
  expect_equal(nd(50), c(1, 2, 5, 10))
})

test_that("the curves leave the random number stream alone", {
  set.seed(9); a <- runif(1)
  set.seed(9)
  threshold_curve(1, np = 3, nd = 1, ne = 2, TS = 10, methods = "dh")
  expect_equal(runif(1), a)
})

test_that("wrong input gives readable messages", {
  expect_error(magnitude_curve(1, np = 3, ne = 2, TS = 10, nd_values = 11),
               "'nd_values'")
  expect_error(magnitude_curve(1, np = 3, ne = 2, TS = 10, methods = "x"),
               "Unknown method")
  expect_error(threshold_curve(1, np = 3, nd = 1, ne = 2, TS = 10,
                               thresholds = 5), "'thresholds'")
  expect_error(threshold_curve(1, np = 3, nd = 1, ne = 2, TS = 10,
                               methods = character(0)), "Unknown method")
  expect_error(plot_magnitude_curve(data.frame(a = 1)), "magnitude_curve()",
               fixed = TRUE)
  expect_error(plot_threshold_curve(1:3), "threshold_curve()", fixed = TRUE)
})

test_that("the plots draw one line per method, in every index", {
  m <- magnitude_curve(1, np = 5, ne = 3, TS = 40, methods = all_methods)
  t <- threshold_curve(1, np = 5, nd = 2, ne = 3, TS = 40)
  for (index in c("GHI", "LHI", "SLI")) {
    p <- plot_magnitude_curve(m, index)
    expect_no_warning(b <- ggplot2::ggplot_build(p))
    expect_equal(length(unique(b$data[[1]]$group)), 12)
    expect_equal(p$data$Value, m[[index]])
    q <- plot_threshold_curve(t, index)
    expect_no_warning(b <- ggplot2::ggplot_build(q))
    expect_equal(length(unique(b$data[[1]]$PANEL)), 2)
  }
  expect_equal(q$data$Value[q$data$Panel == "Lost votes (% of all votes)"],
               100 * t$LostVotes)
})
