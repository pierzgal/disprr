#' Average Seat Bonus of Each Party
#'
#' Summarises simulated elections by party. The seat bonus is the seat share
#' minus the vote share (column \code{SE2_i} of \code{simulate_E()$Seat_Excess}).
#' A positive value means that the party holds a larger share of seats than of
#' votes.
#'
#' @param sim A list returned by \code{\link{simulate_E}}.
#'
#' @return A data frame with one row per party: \code{Party}; \code{Mean}, the
#'   average seat bonus over the simulated elections; \code{Q10} and
#'   \code{Q90}, the 10th and 90th percentiles; and \code{N}, the number of
#'   elections. In 8 of 10 simulated elections the bonus lies between
#'   \code{Q10} and \code{Q90}.
#'
#' @examples
#' sim <- simulate_E(seed = 1, dist = "dirichlet", np = 4, nd = 1, ne = 50,
#'                   TS = 20, formula = "dh")
#' seat_bonus(sim)
#'
#' @export
seat_bonus <- function(sim) {
  se <- if (is.list(sim)) sim[["Seat_Excess"]]
  if (is.null(se))
    stop("'sim' must be a list returned by simulate_E().")

  rows <- lapply(split(se$SE2_i, se$PartyID), function(x) {
    q <- stats::quantile(x, c(0.10, 0.90), names = FALSE)
    data.frame(Mean = mean(x), Q10 = q[1], Q90 = q[2], N = length(x))
  })
  out <- data.frame(Party = names(rows), do.call(rbind, rows))
  rownames(out) <- NULL
  out
}


#' Plot the Average Seat Bonus of Each Party
#'
#' Draws one point per party, its average seat bonus, and a bar from the 10th
#' to the 90th percentile. Several simulations, for example one per
#' apportionment method, are drawn side by side.
#'
#' @param ... One to four lists returned by \code{\link{simulate_E}}. With more
#'   than one, name each of them; the names appear in the legend.
#'
#' @return A \code{ggplot} object.
#'
#' @seealso \code{\link{seat_bonus}} for the numbers behind the plot.
#'
#' @examples
#' run <- function(formula) {
#'   simulate_E(seed = 1, dist = "dirichlet", np = 4, nd = 1, ne = 50,
#'              TS = 20, formula = formula)
#' }
#' plot_seat_bonus(run("dh"))
#' plot_seat_bonus("D'Hondt" = run("dh"), "Sainte-Lague" = run("sl"))
#'
#' @export
plot_seat_bonus <- function(...) {
  sims <- list(...)
  n <- length(sims)
  if (n == 0L || n > 4L)
    stop("Give one to four results of simulate_E().")
  labels <- names(sims)
  if (n > 1L && (is.null(labels) || any(labels == "") || anyDuplicated(labels)))
    stop("Give each simulation its own name, e.g. ",
         "plot_seat_bonus(\"D'Hondt\" = a, \"Adams\" = b).")
  if (is.null(labels)) labels <- ""

  d <- do.call(rbind, Map(function(s, label) {
    data.frame(seat_bonus(s), Method = label)
  }, sims, labels))
  d$Method <- factor(d$Method, levels = labels)
  dodge <- ggplot2::position_dodge(width = if (n > 1L) 0.6 else 0)

  ggplot2::ggplot(d, ggplot2::aes(x = Party, y = Mean, colour = Method,
                                  shape = Method)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey40") +
    ggplot2::geom_linerange(ggplot2::aes(ymin = Q10, ymax = Q90),
                            linewidth = 0.9, position = dodge) +
    ggplot2::geom_point(size = 3, position = dodge) +
    .method_scales(show = n > 1L) +
    ggplot2::labs(title = "Seat bonus by party",
                  subtitle = "Point: mean. Bar: 10th to 90th percentile.",
                  x = "Party", y = "Seat share - vote share") +
    .plot_theme()
}


#' Seats Won as One Party's Vote Share Moves from 0 to 1
#'
#' One district. The chosen party's vote share takes every value from 0 to 1 in
#' equal steps. The other parties share the remaining votes in the same
#' proportions as in \code{votes}. For each value the seats are allocated again.
#'
#' @param votes Numeric vector: votes of each party in the district.
#' @param seats Integer: number of seats in the district.
#' @param parties Character vector of party labels. If \code{NULL}, the parties
#'   are called \code{P01}, \code{P02}, \ldots from the largest to the smallest.
#' @param party The label of the party whose vote share moves. Default: the
#'   party with most votes.
#' @param method Character: one or more method codes, as in
#'   \code{\link{divisorMethods}}, or \code{"hamilton"}.
#' @param threshold Numeric: vote-share threshold in the district.
#' @param step Numeric: distance between two vote shares, at most 0.5.
#'
#' @return A data frame with the columns \code{Method}, \code{VoteShare},
#'   \code{Seats} (seats won) and \code{Ideal} (vote share times \code{seats}).
#'   \code{Seats} is \code{NA} where no party reaches the threshold.
#'
#' @examples
#' votes <- c(A = 48000, B = 31000, C = 21000)
#' head(seat_staircase(votes, seats = 5, parties = names(votes), step = 0.1))
#'
#' @export
seat_staircase <- function(votes, seats, parties = NULL, party = NULL,
                           method = "dh", threshold = 0, step = 0.005) {
  .check_votes(votes)
  .check_threshold(threshold)
  votes <- unname(votes)
  if (length(votes) < 2L)
    stop("'votes' must hold at least two parties.")
  if (is.null(parties))
    parties <- if.parties.null(length(votes))[rank(-votes, ties.method = "first")]
  if (length(parties) != length(votes))
    stop("'parties' and 'votes' must have the same length.")
  if (is.null(party)) party <- parties[which.max(votes)]
  k <- match(party, parties)
  if (length(k) != 1L || is.na(k))
    stop("'party' must be one of: ", paste(parties, collapse = ", "), ".")
  unknown <- setdiff(method, names(.method_names))
  if (length(unknown) > 0L || length(method) == 0L)
    stop("Unknown method(s): ", paste(unknown, collapse = ", "),
         ". Valid codes: ", paste(names(.method_names), collapse = ", "), ".")
  if (!is.numeric(step) || length(step) != 1L || is.na(step) ||
      step <= 0 || step > 0.5)
    stop("'step' must be a single number above 0 and at most 0.5.")

  total <- sum(votes)
  others <- votes[-k]
  others <- if (sum(others) > 0) others / sum(others) else
    rep(1 / length(others), length(others))
  shares <- seq(0, 1, by = step)

  seats_won <- function(share, code) {
    v <- numeric(length(votes))
    v[k] <- share * total
    v[-k] <- (1 - share) * total * others
    if (all(v / sum(v) < threshold)) return(NA_integer_)
    res <- if (code == "hamilton") {
      LR_Hamilton(parties, v, seats, threshold = threshold, order_name = FALSE)
    } else {
      divisorMethods(parties, v, seats, method = code, threshold = threshold,
                     order_name = FALSE)
    }
    res$Seats[k]
  }

  do.call(rbind, lapply(unique(method), function(code) {
    data.frame(Method = code, VoteShare = shares,
               Seats = vapply(shares, seats_won, integer(1), code = code),
               Ideal = shares * seats)
  }))
}


#' Plot the Seats Won as One Party's Vote Share Moves from 0 to 1
#'
#' Draws the result of \code{\link{seat_staircase}} as a step line, one per
#' method. The grey dashed line shows exact proportionality, the grey dotted line the
#' party's vote share in \code{votes}.
#'
#' @inheritParams seat_staircase
#' @param method Character: one to four method codes, as in
#'   \code{\link{divisorMethods}}, or \code{"hamilton"}.
#'
#' @return A \code{ggplot} object.
#'
#' @examples
#' votes <- c(A = 48000, B = 31000, C = 21000)
#' plot_seat_staircase(votes, seats = 5, parties = names(votes),
#'                     method = c("dh", "sl"))
#'
#' @export
plot_seat_staircase <- function(votes, seats, parties = NULL, party = NULL,
                                method = "dh", threshold = 0, step = 0.005) {
  method <- unique(method)
  if (length(method) > 4L)
    stop("Choose at most four methods for one plot.")
  d <- seat_staircase(votes, seats, parties, party, method, threshold, step)
  if (is.null(parties))
    parties <- if.parties.null(length(votes))[rank(-votes, ties.method = "first")]
  if (is.null(party)) party <- parties[which.max(votes)]
  actual <- unname(votes[match(party, parties)]) / sum(votes)
  names_used <- unname(.method_names[method])
  d$Method <- factor(.method_names[d$Method], levels = names_used)

  subtitle <- paste0(
    if (length(method) == 1L) paste0(names_used, ". "),
    if (threshold > 0) paste0("Threshold ", 100 * threshold, "%. "),
    "Grey dashed line: exact proportionality.\n",
    "Grey dotted line: vote share in the data."
  )

  ggplot2::ggplot(d, ggplot2::aes(x = VoteShare, colour = Method,
                                  linetype = Method)) +
    ggplot2::geom_line(ggplot2::aes(y = Ideal, group = 1), colour = "grey40",
                       linetype = "dashed", linewidth = 0.5) +
    ggplot2::geom_vline(xintercept = actual, colour = "grey40",
                        linetype = "dotted", linewidth = 0.6) +
    ggplot2::geom_step(ggplot2::aes(y = Seats), linewidth = 0.8, na.rm = TRUE) +
    .method_scales(show = length(method) > 1L) +
    ggplot2::scale_y_continuous(
      breaks = function(x) unique(round(pretty(x))), limits = c(0, seats)
    ) +
    ggplot2::labs(title = paste0("Seats won by ", party, " out of ", seats),
                  subtitle = subtitle, x = paste("Vote share of", party),
                  y = "Seats won") +
    .plot_theme()
}


#' Theoretical Seat Biases
#'
#' The expected difference between the seats a party wins and its exact
#' proportional share of seats, by the formulas of Schuster et al. (2003).
#'
#' @param np Integer: number of parties, at least 3.
#' @param seats Integer: number of seats in the district. Not needed for
#'   d'Hondt, because the formula does not contain it.
#' @param method Character: \code{"dh"} (or its equivalents \code{"jef"},
#'   \code{"hb"}), \code{"sl"} (or \code{"wb"}), or \code{"hamilton"}.
#'
#' @details
#' The formulas assume one district, no threshold, and that every combination of
#' vote shares is equally likely. This is \code{dist = "uniform_simplex"} in
#' \code{\link{simulate_E}}. Parties are ranked by votes: \code{P01} is the
#' largest.
#'
#' For the \eqn{k}-th largest of \eqn{l} parties and \eqn{M} seats the biases,
#' in seats, are:
#' \describe{
#'   \item{D'Hondt}{\eqn{\frac{1}{2}(\sum_{j=k}^{l} 1/j - 1)}{(sum(1/j, j = k..l) - 1) / 2}}
#'   \item{Sainte-Lague}{\eqn{\frac{l + 2/l}{24M} + \frac{l + 2}{24M}(\sum_{j=k}^{l-1} 1/j - 1)}{(l + 2/l)/(24M) + (l + 2)/(24M) (sum(1/j, j = k..l-1) - 1)}
#'     for \eqn{k < l}, and \eqn{-(l - 1)(l + 2/l)/(24M)} for the smallest party}
#'   \item{Hamilton/Hare}{\eqn{(l + 1)/(24M)} for \eqn{k < l}, and
#'     \eqn{-(l - 1)(l + 1)/(24M)} for the smallest party}
#' }
#' These are approximations. Terms of order \eqn{1/M} (d'Hondt) or
#' \eqn{1/M^2} (the other two) are left out, so the values fit better when there
#' are many seats per party. For four or more parties the authors obtained the
#' formulas by computer calculation, not by proof.
#'
#' @return A data frame with the columns \code{Party} and \code{Bias} (in
#'   seats). The biases add up to zero.
#'
#' @references
#' Schuster, K., Pukelsheim, F., Drton, M. & Draper, N. R. (2003).
#' Seat biases of apportionment methods for proportional representation.
#' \emph{Electoral Studies}, 22(4), 651--676.
#'
#' @examples
#' seat_bias_theory(3)
#' seat_bias_theory(5, seats = 20, method = "sl")
#'
#' @export
seat_bias_theory <- function(np, seats = NULL,
                             method = c("dh", "jef", "hb", "sl", "wb",
                                        "hamilton")) {
  method <- match.arg(method)
  if (!.is_whole(np) || np < 3)
    stop("'np' must be a whole number, at least 3.")
  k <- seq_len(np)

  if (method %in% c("dh", "jef", "hb")) {
    bias <- (rev(cumsum(rev(1 / k))) - 1) / 2
  } else {
    if (!.is_whole(seats) || seats < 1)
      stop("'seats' must be a positive whole number for method \"", method, "\".")
    larger <- k[-np]
    if (method == "hamilton") {
      first <- (np + 1) / (24 * seats)
      bias <- c(rep(first, np - 1), -(np - 1) * first)
    } else {
      first <- (np + 2 / np) / (24 * seats)
      tails <- rev(cumsum(rev(1 / larger))) - 1
      bias <- c(first + (np + 2) / (24 * seats) * tails, -(np - 1) * first)
    }
  }
  data.frame(Party = if.parties.null(np), Bias = bias)
}


# ---- Internal: method names and plot style ----

.method_names <- c(
  dh = "D'Hondt", sl = "Sainte-Lagu\u00eb",
  msl = "Modified Sainte-Lagu\u00eb (1.4)", danish = "Danish",
  hsl = "Modified Sainte-Lagu\u00eb (1.5)", hh = "Huntington-Hill",
  imperiali = "Imperiali", wb = "Webster", jef = "Jefferson", ad = "Adams",
  hb = "Hagenbach-Bischoff", hamilton = "Hamilton/Hare"
)

## Okabe-Ito colours, with a second cue (shape or line type) for readers who
## cannot tell the colours apart
.method_scales <- function(show) {
  guide <- if (show) "legend" else "none"
  list(
    ggplot2::scale_colour_manual(
      name = NULL, guide = guide,
      values = c("#0072B2", "#D55E00", "#009E73", "#CC79A7")
    ),
    ggplot2::scale_shape_manual(name = NULL, guide = guide,
                                values = c(16, 17, 15, 18)),
    ggplot2::scale_linetype_manual(
      name = NULL, guide = guide,
      values = c("solid", "42", "12", "4212")
    )
  )
}

.plot_theme <- function() {
  ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                   legend.position = "top",
                   plot.title.position = "plot")
}
