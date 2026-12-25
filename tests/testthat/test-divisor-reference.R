# divisorMethods() is written for speed. Here it is compared with a slow, plain
# version that hands out the seats one at a time. All votes are invented
# (SIMULATED DATA).

one_seat_at_a_time <- function(votes, seats, divisors, threshold) {
  votes <- ifelse(votes / sum(votes) < threshold, 0, votes)
  won <- integer(length(votes))
  for (s in seq_len(seats)) {
    quotient <- votes / divisors[won + 1]
    quotient[votes == 0] <- 0
    best <- which(quotient == max(quotient))
    best <- best[votes[best] == max(votes[best])][1]   # tie: more votes, then first
    won[best] <- won[best] + 1L
  }
  won
}

divisors <- list(
  dh = 1:41, jef = 1:41, hb = 1:41, sl = 2 * (1:41) - 1, wb = 1:41 - 0.5,
  msl = c(1.4, 2 * (2:41) - 1), hsl = c(1.5, 2 * (2:41) - 1),
  danish = 3 * (1:41) - 2, imperiali = (1:41 + 1) / 2, ad = 0:40,
  hh = sqrt(1:41 * (0:40))
)

test_that("every divisor method gives the seats of the one-by-one version", {
  set.seed(410)
  for (m in names(divisors)) for (i in 1:40) {
    np <- sample(2:9, 1)
    votes <- if (i %% 2) sample(0:12, np, replace = TRUE) else sample(1e6, np)
    if (sum(votes) == 0) votes[1] <- 1
    threshold <- if (max(votes) / sum(votes) >= 0.1) sample(c(0, 0.1), 1) else 0
    seats <- sample(1:40, 1)
    res <- divisorMethods(paste0("p", seq_len(np)), votes, seats, m, threshold)
    expect_identical(res$Seats,
                     one_seat_at_a_time(votes, seats, divisors[[m]], threshold),
                     info = paste(m, "|", toString(votes), "| seats", seats,
                                  "| threshold", threshold))
  }
})

test_that("the result is an ordinary data frame without leftover names", {
  votes <- c(x = 30, y = 50, z = 20)
  res <- divisorMethods(c("C", "A", "B"), votes, 5)
  expect_identical(res, data.frame(
    Party = c("A", "B", "C"), Seats = c(3L, 1L, 1L), SeatShare = c(3, 1, 1) / 5,
    Votes = c(50, 20, 30), VoteShare = c(0.5, 0.2, 0.3)
  ))
  expect_identical(rownames(res), c("1", "2", "3"))
  res <- divisorMethods(c("C", "A", "B"), votes, 5, order_name = FALSE)
  expect_identical(res$Party, c("C", "A", "B"))
  expect_null(names(res$Votes))
})
