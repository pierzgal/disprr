# Regression tests for the fixes in 0.3.2.
# All elections below are SIMULATED DATA with fixed seeds.

sim <- function(...) {
  args <- utils::modifyList(
    list(seed = 1000, dist = "dirichlet", np = 6, nd = 1, ne = 20, TS = 20,
         formula = "dh"),
    list(...)
  )
  do.call(simulate_E, args)
}

# ---- Seat bias with a country-level threshold ----

test_that("simulate_Disp bias equals mean seat excess under a country threshold", {
  d <- simulate_Disp(seed = 1, dist = "dirichlet", np = 6, nd = 1, ne = 100,
                     formula = "dh", threshold_country = 0.05,
                     minTS = 20, maxTS = 20, jump = 1)
  se <- d$sim[[1]]$Seat_Excess
  excess <- tapply(se$Seats - 20 * se$Votes / tapply(se$Votes, se$ElectionID, sum)[se$ElectionID],
                   se$PartyID, mean)
  expect_equal(d$ese$SB1_i, as.numeric(excess[d$ese$Party]))
  # The case must contain excluded parties, and they must keep their votes
  excluded <- d$sb_bw[d$sb_bw$VoteShareTotalParty < 0.05 &
                        d$sb_bw$VoteShareTotalParty > 0, ]
  expect_gt(nrow(excluded), 0)
  expect_true(all(excluded$Seats == 0))
  expect_true(all(excluded$Votes > 0))
})

# ---- Both thresholds ----

test_that("a country-level threshold replaces the district-level one", {
  seats <- function(...) sim(np = 8, nd = 4, TS = 100, ...)$Seat_Excess$Seats
  both     <- seats(threshold = 0.02, threshold_country = 0.05)
  country  <- seats(threshold_country = 0.05)
  district <- seats(threshold = 0.02)
  expect_identical(both, country)
  expect_false(identical(both, district))
})

# ---- District magnitude ----

test_that("Disp2 reports seats per district as DM and total seats as TS", {
  r <- Disp2(seed = 1, dist = "dirichlet", np = 4, nd = 5, ne = 3,
             minTS = 25, maxTS = 50, jump = 25, methods = "dh", model = FALSE)
  expect_equal(sort(unique(r$summary$DM)), c(5, 10))
  expect_equal(sort(unique(r$summary$TS)), c(25, 50))
})

# ---- Hamilton ties ----

test_that("equal remainders go to the party with more votes, in any order", {
  a <- LR_Hamilton(c("Small", "Big"), c(1, 3), 2, order_name = FALSE)
  b <- LR_Hamilton(c("Big", "Small"), c(3, 1), 2, order_name = FALSE)
  expect_equal(a$Seats, c(0, 2))
  expect_equal(b$Seats, c(2, 0))
  # Remainders of 1/3 that differ only by floating-point noise
  # quotas: 1/3, 4/3, 7/3 (total 4 seats): one seat left, goes to 7 votes
  expect_equal(LR_Hamilton(c("A", "B", "C"), c(1, 4, 7), 4)$Seats, c(0, 1, 3))
  expect_equal(LR_Hamilton(c("C", "B", "A"), c(7, 4, 1), 4)$Seats, c(0, 1, 3))
})

# ---- Input checks ----

test_that("apportionment functions reject unusable input with clear messages", {
  for (f in list(divisorMethods, LR_Hamilton)) {
    expect_error(f(c("A", "B"), c(3, NA), 2), "missing")
    expect_error(f(c("A", "B"), c(0, 0), 2), "at least one vote")
    expect_error(f(c("A", "B"), c(3, 2), 2.7), "whole number")
    expect_error(f(c("A", "B"), c(3, 2), 2, threshold = "0.05"), "single number")
  }
})

test_that("simulations report missing or impossible settings clearly", {
  expect_error(sim(dist = "lnorm", max = 1e5), "'mean' must be supplied")
  expect_error(sim(dist = "exp", max = 1e5), "'rate' must be supplied")
  expect_error(sim(np = 1), "'np'")
  expect_error(sim(nd = 5, TS = 3), "'TS'")
  expect_error(sim(threshold_country = "0.05"), "threshold_country")
  expect_error(sim(np = 4, ne = 50, dist = "lnorm", mean = 1, sd = 1.5, max = 5e5),
               "received no votes")
  expect_error(sim(threshold_country = 0.99), "threshold_country")
})

test_that("a district without seats does not stop the simulation", {
  s <- sim(seed = 1, dist = "lnorm", mean = 12, sd = 1.5, max = 5e5,
           np = 8, nd = 10, ne = 5, TS = 10, formula_dist = "hamilton")
  empty <- s$Apportionment[s$Apportionment$distTS == 0, ]
  expect_gt(nrow(empty), 0)
  expect_true(all(empty$Seats == 0) && all(is.na(empty$SeatShare)))
  expect_true(all(tapply(s$Seat_Excess$Seats, s$Seat_Excess$ElectionID, sum) == 10))
  expect_true(all(table(s$Seat_Excess$ElectionID) == 8))
  expect_false(anyNA(s$Disproportionality_per_elec))
})

# ---- Smaller points ----

test_that("SE2_i_pp is gone and the user's random stream is left alone", {
  set.seed(99); expected <- stats::runif(3)
  set.seed(99)
  s <- sim(ne = 2)
  expect_identical(stats::runif(3), expected)
  expect_false("SE2_i_pp" %in% names(s$Seat_Excess))
})

test_that("Taagepera-Allik: each party takes a growing fraction of the rest", {
  mu <- taagepera_allik(5)
  left <- rev(cumsum(rev(mu)))
  expect_equal(mu / left, 1 / sqrt(5:1))
})

# ---- Known result: d'Hondt seat bias with three parties ----

test_that("d'Hondt seat biases match Schuster et al. (2003) for three parties", {
  # 5/12, -1/12, -4/12 (pp. 659, 661), vote shares uniform on the simplex
  s <- sim(dist = "uniform_simplex", np = 3, ne = 1500, TS = 60,
           votes_per_district = 1e6)$Apportionment
  s <- s[order(s$elec, -s$Votes), ]
  excess <- matrix(s$Seats - s$VoteShare * 60, nrow = 3)
  expect_lt(max(abs(rowMeans(excess) - c(5, -1, -4) / 12)), 0.05)
})

# ---- Plots ----

test_that("plot_Disp builds its five plots without warnings", {
  d <- simulate_Disp(seed = 1, dist = "dirichlet", np = 4, nd = 2, ne = 5,
                     formula = "sl", minTS = 10, maxTS = 20, jump = 10)
  p <- plot_Disp(d)
  expect_length(p, 5)
  expect_no_warning(lapply(p, ggplot2::ggplot_build))
  expect_equal(levels(p[[1]]$data$DM), c("5", "10"))
  # Only the line of exact proportionality is drawn by default
  lines <- Filter(function(l) inherits(l$geom, "GeomHline"), p[[3]]$layers)
  expect_equal(lines[[1]]$data$yintercept, 0)
})

test_that("plot_Disp2 draws every method unless told otherwise", {
  r <- Disp2(seed = 42, dist = "dirichlet", np = 4, ne = 5, minTS = 3,
             maxTS = 6, methods = c("dh", "sl", "hamilton", "hh"), model = FALSE)
  drawn <- function(p) sort(unique(p$plot_GHI$data$method))
  expect_equal(drawn(plot_Disp2(r)), c("DH", "H", "HH", "SL"))
  expect_warning(p <- plot_Disp2(r, methods = c("DH", "Imperiali")), "Imperiali")
  expect_equal(drawn(p), "DH")
  expect_error(plot_Disp2(r, methods = "dh"), "Available labels")
  expect_no_warning(lapply(plot_Disp2(r), ggplot2::ggplot_build))
})
