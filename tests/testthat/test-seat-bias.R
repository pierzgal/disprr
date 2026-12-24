# Tests for 0.4.0: party labels, unsorted votes, seat bonus, seat staircase,
# theoretical seat bias. All elections are SIMULATED DATA with fixed seeds.

sim4 <- function(...) {
  args <- utils::modifyList(
    list(seed = 1, dist = "dirichlet", np = 4, nd = 1, ne = 20, TS = 20,
         formula = "dh"),
    list(...)
  )
  do.call(simulate_E, args)
}

# ---- Labels ----

test_that("labels keep their order as text, also with 100 or more parties", {
  expect_equal(if.parties.null(3), c("P01", "P02", "P03"))
  x <- if.parties.null(120)
  expect_equal(sort(x, method = "radix"), x)
  expect_equal(x[c(1, 120)], c("P001", "P120"))
})

test_that("P01 is the largest party, in simulations and without names", {
  se <- sim4(np = 12, nd = 3, TS = 60)$Seat_Excess
  for (d in split(se, se$ElectionID)) {
    expect_equal(d$PartyID, sprintf("P%02d", 1:12))
    expect_true(all(diff(d$Votes) <= 0))
  }
  for (f in list(divisorMethods, LR_Hamilton)) {
    res <- f(votes = c(10, 50, 30), seats = 9)
    expect_equal(res$Party, c("P01", "P02", "P03"))
    expect_equal(res$Votes, c(50, 30, 10))
  }
})

# ---- ordered = FALSE ----

test_that("ordered = FALSE keeps the draws and only skips the sorting", {
  draw <- function(ordered) {
    sampleElectionData(seed = 5, dist = "dirichlet", np = 4, nd = 3, ne = 10,
                       TS = 30, formula_dist = "hh", ordered = ordered)
  }
  a <- draw(TRUE); b <- draw(FALSE)
  expect_equal(apply(b$Votes_Dist_Party, c(2, 3), sort), a$Votes_Dist_Party)
  expect_false(identical(a$Votes_Dist_Party, b$Votes_Dist_Party))
  expect_equal(a$Seats_Dist, b$Seats_Dist)
  expect_equal(b$Party_Labels, rev(a$Party_Labels))
  expect_error(draw(NA), "'ordered'")
})

test_that("average shares follow the Taagepera-Allik rule only without sorting", {
  mean_shares <- function(ordered) {
    s <- sampleElectionData(seed = 5, dist = "dirichlet", np = 4, nd = 1,
                            ne = 4000, TS = 20, formula_dist = "hh",
                            ordered = ordered)
    v <- s$Votes_Dist_Party[, 1, ]
    rowMeans(sweep(v, 2, colSums(v), "/"))[order(s$Party_Labels)]
  }
  mu <- taagepera_allik(4)
  expect_lt(max(abs(mean_shares(FALSE) - mu)), 0.01)
  expect_gt(mean_shares(TRUE)[1], mu[1] + 0.005)
  expect_lt(mean_shares(TRUE)[4], mu[4] - 0.005)
})

test_that("ordered reaches simulate_Disp and Disp2", {
  d <- function(o) simulate_Disp(seed = 1, dist = "dirichlet", np = 4, nd = 2,
    ne = 5, formula = "dh", minTS = 10, maxTS = 10, jump = 1, ordered = o)
  expect_false(identical(d(TRUE)$ese$SB1_i, d(FALSE)$ese$SB1_i))
  g <- function(o) Disp2(seed = 1, dist = "dirichlet", np = 4, nd = 2, ne = 40,
    minTS = 10, maxTS = 10, methods = "dh", model = FALSE, ordered = o)
  expect_false(identical(g(TRUE)$summary$LHI, g(FALSE)$summary$LHI))
})

# ---- Seat bonus ----

test_that("seat_bonus summarises SE2_i by party", {
  s <- sim4()
  b <- seat_bonus(s)
  x <- s$Seat_Excess$SE2_i[s$Seat_Excess$PartyID == "P02"]
  expect_equal(b$Party, sprintf("P%02d", 1:4))
  expect_equal(b$Mean[2], mean(x))
  expect_equal(c(b$Q10[2], b$Q90[2]), stats::quantile(x, c(.1, .9), names = FALSE))
  expect_equal(b$N, rep(20L, 4))
  # What some parties gain, others lose (up to rounding of SE2_i)
  expect_lt(abs(sum(b$Mean)), 1e-3)
  expect_error(seat_bonus(1:3), "simulate_E")
})

test_that("plot_seat_bonus accepts one or several named simulations", {
  a <- sim4(); b <- sim4(formula = "sl")
  expect_no_warning(ggplot2::ggplot_build(plot_seat_bonus(a)))
  p <- plot_seat_bonus("D'Hondt" = a, SL = b)
  expect_no_warning(ggplot2::ggplot_build(p))
  expect_equal(levels(p$data$Method), c("D'Hondt", "SL"))
  expect_error(plot_seat_bonus(a, b), "own name")
  expect_error(plot_seat_bonus(), "one to four")
})

# ---- Seat staircase ----

test_that("the staircase starts at 0, ends at all seats and never goes down", {
  votes <- c(A = 48000, B = 31000, C = 21000)
  codes <- c("dh", "sl", "msl", "danish", "hsl", "hh", "imperiali", "ad",
             "hamilton")
  d <- seat_staircase(votes, 7, names(votes), "B", method = codes, step = 0.02)
  for (x in split(d, d$Method)) {
    expect_equal(range(x$Seats), c(0, 7))
    expect_true(all(diff(x$Seats) >= 0), info = x$Method[1])
  }
  # At the party's own share it gives the same seats as a direct call
  own <- d[d$Method == "dh" & abs(d$VoteShare - 0.31) < 0.011, "Seats"]
  direct <- divisorMethods(names(votes), votes, 7, "dh")$Seats[2]
  expect_true(direct %in% own)
})

test_that("the staircase applies the threshold and checks its input", {
  v <- c(50, 30, 20)
  d <- seat_staircase(v, 10, party = "P03", threshold = 0.1, step = 0.01)
  expect_true(all(d$Seats[d$VoteShare < 0.0999] == 0))
  expect_gt(d$Seats[which.min(abs(d$VoteShare - 0.15))], 0)
  # Nobody reaches 60% when the shares are 40 / 37.5 / 22.5
  d <- seat_staircase(v, 10, threshold = 0.6, step = 0.1)
  expect_true(is.na(d$Seats[5]))
  expect_error(seat_staircase(v, 10, party = "X"), "'party'")
  expect_error(seat_staircase(v, 10, method = "nope"), "Unknown method")
  expect_error(seat_staircase(v, 10, step = 0), "'step'")
  expect_error(seat_staircase(5, 10), "two parties")
})

test_that("plot_seat_staircase builds without warnings", {
  v <- c(A = 48, B = 31, C = 21)
  expect_no_warning(ggplot2::ggplot_build(plot_seat_staircase(v, 5)))
  expect_no_warning(ggplot2::ggplot_build(
    plot_seat_staircase(v, 5, names(v), "C", c("dh", "sl", "hamilton"))))
  expect_error(plot_seat_staircase(v, 5, method = c("dh", "sl", "ad", "hh", "msl")),
               "four")
})

# ---- Theoretical seat bias ----

test_that("seat_bias_theory gives the published three-party values", {
  # Schuster et al. (2003): 5/12, -1/12, -4/12 (p. 661); leading terms
  # 37/144M, 7/144M, -44/144M (p. 657) and 1/6M, 1/6M, -2/6M (pp. 655-656)
  expect_equal(seat_bias_theory(3)$Bias, c(5, -1, -4) / 12)
  expect_equal(seat_bias_theory(3, 10, "sl")$Bias, c(37, 7, -44) / 1440)
  expect_equal(seat_bias_theory(3, 10, "hamilton")$Bias, c(1, 1, -2) / 60)
  expect_equal(seat_bias_theory(6, method = "jef"), seat_bias_theory(6))
  for (m in c("dh", "sl", "hamilton"))
    expect_equal(sum(seat_bias_theory(7, 20, m)$Bias), 0)
  expect_error(seat_bias_theory(2), "at least 3")
  expect_error(seat_bias_theory(4, method = "sl"), "'seats'")
})

# ---- Large vote totals and reference lines ----

test_that("vote totals above the integer limit are kept", {
  expect_no_warning(
    s <- sim4(np = 3, nd = 60, ne = 1, TS = 300, votes_per_district = 1e8)
  )
  v <- s$Seat_Excess$Votes
  expect_gt(max(v), .Machine$integer.max)
  expect_false(anyNA(s$Apportionment$VotesTotalParty))
  # floor() loses at most one vote per party and district
  expect_lte(6e9 - sum(v), 3 * 60)
  expect_equal(v, round(v))
})

test_that("plot_Disp2 draws no fixed reference lines for GHI", {
  r <- Disp2(seed = 1, dist = "dirichlet", np = 3, ne = 5, minTS = 3, maxTS = 4,
             methods = "dh", model = FALSE)
  geoms <- vapply(plot_Disp2(r)$plot_GHI$layers, \(l) class(l$geom)[1], "")
  expect_false("GeomHline" %in% geoms)
})

test_that("plot_Disp draws only the zero line in every plot by default", {
  d <- simulate_Disp(seed = 1, dist = "dirichlet", np = 3, ne = 5,
                     formula = "dh", minTS = 3, maxTS = 5, jump = 2)
  for (p in plot_Disp(d)) {
    lines <- Filter(\(l) inherits(l$geom, "GeomHline"), p$layers)
    drawn <- unlist(lapply(lines, \(l) l$data$yintercept), use.names = FALSE)
    expect_equal(drawn, 0)
  }
})

# ---- Fewer dependencies ----

test_that("log-normal and exponential draws respect the upper bound", {
  for (d in c("lnorm", "exp")) {
    s <- sampleElectionData(seed = 1, dist = d, np = 5, nd = 1, ne = 200,
                            mean = 10, sd = 1.2, rate = 1 / 25000, max = 30000,
                            TS = 10, formula_dist = "hh")
    expect_lte(max(s$Votes_Dist_Party), 30000)
    expect_gt(max(s$Votes_Dist_Party), 25000)
  }
})

test_that("Summary holds the usual statistics", {
  s <- sim4()
  x <- s$Disproportionality_per_elec$GHI
  expect_equal(rownames(s$Summary), c("meanRSE2", "LHI", "GHI", "SLI"))
  expect_equal(s$Summary["GHI", "mean"], mean(x))
  expect_equal(s$Summary["GHI", "se"], stats::sd(x) / sqrt(20))
  expect_equal(s$Summary["GHI", "Q0.9"], stats::quantile(x, 0.9, names = FALSE))
})
