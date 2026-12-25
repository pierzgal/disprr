#' Divisor Methods for Seat Apportionment
#'
#' Allocate seats to parties using a variety of divisor methods.
#'
#' @param parties A character vector of party labels, same length as \code{votes}.
#'   If \code{NULL}, the parties are called \code{P01}, \code{P02}, \ldots from
#'   the largest to the smallest.
#' @param votes A numeric vector of non-negative votes received by each party.
#' @param seats A positive integer: the number of seats to apportion.
#' @param method A character string selecting the divisor method. Available methods:
#'   \describe{
#'     \item{\code{"dh"}}{D'Hondt (divisors: 1, 2, 3, \ldots). Equivalent to
#'       Jefferson (\code{"jef"}) and Hagenbach-Bischoff (\code{"hb"}).}
#'     \item{\code{"sl"}}{Sainte-Laguë (divisors: 1, 3, 5, \ldots).
#'       Mathematically equivalent to Webster (\code{"wb"}), which uses
#'       divisors 0.5, 1.5, 2.5, \ldots (a constant rescaling that does not
#'       affect the ranking of quotients).}
#'     \item{\code{"msl"}}{Modified Sainte-Laguë (first divisor 1.4,
#'       then 3, 5, 7, \ldots). A party needs more votes for its first seat
#'       than under \code{"sl"}.}
#'     \item{\code{"danish"}}{Danish modified Sainte-Laguë (divisors:
#'       1, 4, 7, 10, \ldots).}
#'     \item{\code{"hsl"}}{Modified Sainte-Laguë with first divisor 1.5
#'       (then 3, 5, 7, \ldots).}
#'     \item{\code{"imperiali"}}{Imperiali divisor method (divisors: 1, 1.5, 2,
#'       2.5, \ldots). Not to be confused with the Imperiali quota (a largest
#'       remainder method).}
#'     \item{\code{"hh"}}{Huntington-Hill / Equal Proportions (divisors:
#'       \eqn{\sqrt{n(n-1)}} for \eqn{n = 1, 2, \ldots}). Used for U.S. House
#'       apportionment (U.S. Census Bureau, 2021). The first divisor is 0, so
#'       every party with votes gets at least 1 seat when there are at least
#'       as many seats as such parties.}
#'     \item{\code{"wb"}}{Webster / Major Fractions (divisors: 0.5, 1.5, 2.5,
#'       \ldots). Produces identical results to Sainte-Laguë (\code{"sl"}).}
#'     \item{\code{"jef"}}{Jefferson / Greatest Divisors (divisors: 1, 2, 3,
#'       \ldots). Identical to D'Hondt (\code{"dh"}).}
#'     \item{\code{"ad"}}{Adams / Smallest Divisors (divisors: 0, 1, 2, 3,
#'       \ldots). The first divisor is 0, so every party with votes gets at
#'       least 1 seat when there are at least as many seats as such parties.}
#'     \item{\code{"hb"}}{Hagenbach-Bischoff (divisors: 1, 2, 3, \ldots).
#'       Identical to D'Hondt (\code{"dh"}).}
#'   }
#' @param threshold A numeric value in \code{[0, 1]}. Parties whose vote share
#'   is strictly below \code{threshold} are excluded. Default is 0 (no threshold).
#' @param order_name Logical. If \code{TRUE} (default), output rows are sorted
#'   alphabetically by party name; if \code{FALSE}, by original input order.
#'
#' @details
#' When two or more quotients are exactly equal (a tie for the last seat),
#' the seat is awarded to the party with the larger vote total. This matters
#' chiefly for Huntington-Hill (\code{"hh"}) and Adams (\code{"ad"}), whose
#' first divisor is 0: every party with positive votes then has an infinite
#' first quotient, and the vote-based tie-break ensures that, when seats are
#' scarcer than parties, they go to the largest parties rather than to
#' whichever party happened to appear first in the input.
#'
#' @return A \code{data.frame} with columns:
#'   \code{Party}, \code{Seats}, \code{SeatShare}, \code{Votes}, \code{VoteShare}.
#'
#' @references
#' U.S. Census Bureau (2021). Computing Apportionment.
#' \url{https://www.census.gov/topics/public-sector/congressional-apportionment/about/computing.html}
#'
#' @examples
#' divisorMethods(
#'   parties = c("A", "B", "C"),
#'   votes = c(100000, 80000, 30000),
#'   seats = 8,
#'   method = "dh"
#' )
#'
#' @export
divisorMethods <- function(parties = NULL,
                           votes = NULL,
                           seats = NULL,
                           method = c("dh", "sl", "msl", "danish", "hsl",
                                      "hh", "imperiali", "wb", "jef", "ad", "hb"),
                           threshold = 0,
                           order_name = TRUE) {
  ## This function runs once per district and election, so it works with plain
  ## vectors: building data frames took most of the time before 0.4.1.
  if (!(is.character(method) && length(method) == 1L &&
          method %in% .divisor_codes))
    method <- match.arg(method)

  ## --- Input validation ---
  .check_votes(votes)
  .check_threshold(threshold)
  if (!.is_whole(seats) || seats < 1)
    stop("'seats' must be a positive integer (a single whole number).")
  seats <- as.integer(seats)

  if (is.null(parties)) {
    ## P01 = largest number of votes
    parties <- if.parties.null(length(votes))[rank(-votes, ties.method = "first")]
  }
  if (length(parties) != length(votes))
    stop("'parties' and 'votes' must have the same length.")

  ## --- Apply threshold ---
  np <- length(votes)
  vote_shares <- votes / sum(votes)
  working_votes <- unname(votes)
  if (threshold > 0) {
    working_votes[vote_shares < threshold] <- 0
    if (sum(working_votes) == 0)
      stop("All parties are below the electoral threshold; no allocation possible.")
  }

  ## --- Compute quotients and allocate ---
  ## One quotient per party and divisor: all parties for the first divisor,
  ## then all parties for the second one, and so on.
  tie_break <- rep.int(working_votes, seats)
  quotients <- tie_break / rep(.build_divisors(method, seats), each = np)

  ## Rank quotients; ties (notably the infinite first quotients of "hh"/"ad")
  ## are broken in favour of the party with more votes.
  top <- order(quotients, tie_break, decreasing = TRUE,
               method = "radix")[seq_len(seats)]
  seat_counts <- tabulate((top - 1L) %% np + 1L, nbins = np)
  seat_shares <- seat_counts / seats

  ## --- Assemble output ---
  if (order_name) {
    o <- order(parties)
    parties <- parties[o]
    seat_counts <- seat_counts[o]
    seat_shares <- seat_shares[o]
    votes <- votes[o]
    vote_shares <- vote_shares[o]
  }

  .new_df(Party = parties, Seats = seat_counts, SeatShare = seat_shares,
          Votes = votes, VoteShare = vote_shares)
}


#' Hamilton-Hare Largest Remainder Method
#'
#' Allocate seats to parties using the Hamilton-Hare largest remainder method.
#'
#' @inheritParams divisorMethods
#'
#' @details
#' When two or more remainders are equal and there are not enough seats left
#' for all of them, the seat goes to the party with more votes. This is the
#' same rule as in \code{\link{divisorMethods}}. If the votes are equal as
#' well, the party that comes first in the input gets the seat.
#'
#' @return A \code{data.frame} with columns:
#'   \code{Party}, \code{Seats}, \code{SeatShare}, \code{Votes}, \code{VoteShare}.
#'
#' @examples
#' LR_Hamilton(
#'   parties = c("A", "B", "C"),
#'   votes = c(100000, 80000, 30000),
#'   seats = 8
#' )
#'
#' @export
LR_Hamilton <- function(parties = NULL,
                        votes = NULL,
                        seats = NULL,
                        threshold = 0,
                        order_name = TRUE) {
  ## --- Input validation ---
  .check_votes(votes)
  .check_threshold(threshold)
  if (!.is_whole(seats) || seats < 1)
    stop("'seats' must be a positive integer (a single whole number).")
  seats <- as.integer(seats)

  if (is.null(parties)) {
    ## P01 = largest number of votes
    parties <- if.parties.null(length(votes))[rank(-votes, ties.method = "first")]
  }
  if (length(parties) != length(votes))
    stop("'parties' and 'votes' must have the same length.")

  ## --- Apply threshold ---
  vote_shares <- votes / sum(votes)
  eligible <- vote_shares >= threshold
  working_votes <- ifelse(eligible, votes, 0)
  total_working <- sum(working_votes)

  if (total_working == 0)
    stop("All parties are below the electoral threshold; no allocation possible.")

  ## --- Hamilton allocation ---
  quotas <- working_votes / total_working * seats
  integer_parts <- as.integer(floor(quotas))
  remainders <- quotas - integer_parts
  seats_remaining <- seats - sum(integer_parts)

  if (seats_remaining > 0L) {
    ## Equal remainders go to the party with more votes, as in
    ## divisorMethods(). Rounding to 10 decimals removes floating-point noise,
    ## so that remainders that are equal on paper are treated as equal here.
    extra <- order(round(remainders, 10), working_votes,
                   decreasing = TRUE)[seq_len(seats_remaining)]
    integer_parts[extra] <- integer_parts[extra] + 1L
  }

  if (sum(integer_parts) != seats)
    stop("Allocation error: total seats assigned does not equal requested seats.")

  ## --- Assemble output ---
  total_seats <- sum(integer_parts)
  output <- data.frame(
    Party = parties,
    Seats = integer_parts,
    SeatShare = if (total_seats > 0) integer_parts / total_seats else 0,
    Votes = votes,
    VoteShare = vote_shares,
    stringsAsFactors = FALSE
  )

  if (order_name) {
    output <- output[order(output$Party), ]
  }

  rownames(output) <- NULL
  output
}


# ---- Internal helpers for input checks ----

## TRUE for a single, non-missing whole number
.is_whole <- function(x) {
  is.numeric(x) && length(x) == 1L && is.finite(x) && x == round(x)
}

## Stop with a readable message if 'votes' cannot be apportioned
.check_votes <- function(votes) {
  if (is.null(votes) || length(votes) == 0L || !is.numeric(votes))
    stop("'votes' must be a non-empty numeric vector.", call. = FALSE)
  if (anyNA(votes) || any(is.infinite(votes)))
    stop("'votes' must not contain missing or infinite values.", call. = FALSE)
  if (any(votes < 0))
    stop("'votes' must not contain negative values.", call. = FALSE)
  if (sum(votes) == 0)
    stop("'votes' must contain at least one vote.", call. = FALSE)
}

## Stop with a readable message if a threshold is not a share
.check_threshold <- function(x, name = "threshold") {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < 0 || x > 1)
    stop("'", name, "' must be a single number between 0 and 1.", call. = FALSE)
}


# ---- Internal helper for results ----

## The same data frame as data.frame(...) gives for vectors of equal length,
## without its checks, which are slow when repeated thousands of times. Names
## of the vector elements are dropped, as data.frame() with new row names does.
.new_df <- function(...) {
  x <- lapply(list(...), unname)
  attr(x, "row.names") <- .set_row_names(length(x[[1L]]))
  class(x) <- "data.frame"
  x
}


# ---- Internal helpers for divisor construction ----

.divisor_codes <- c("dh", "sl", "msl", "danish", "hsl", "hh", "imperiali",
                    "wb", "jef", "ad", "hb")

#' Build the divisor vector for a given method
#' @keywords internal
.build_divisors <- function(method, seats) {
  switch(
    method,
    dh = , jef = , hb = {
      seq(from = 1, by = 1, length.out = seats)
    },
    sl = {
      seq(from = 1, by = 2, length.out = seats)
    },
    wb = {
      seq(from = 0.5, by = 1, length.out = seats)
    },
    msl = {
      c(1.4, seq(from = 3, by = 2, length.out = seats - 1L))
    },
    danish = {
      c(1, seq(from = 4, by = 3, length.out = seats - 1L))
    },
    hsl = {
      c(1.5, seq(from = 3, by = 2, length.out = seats - 1L))
    },
    imperiali = {
      c(1, seq(from = 1.5, by = 0.5, length.out = seats - 1L))
    },
    hh = {
      n <- seq_len(seats)
      sqrt(n * (n - 1))
    },
    ad = {
      c(0, seq(from = 1, by = 1, length.out = seats - 1L))
    }
  )
}
