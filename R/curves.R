#' Average Disproportionality for Different District Magnitudes
#'
#' The total number of seats stays the same and is divided among 1, 2, 5,
#' \ldots districts. More districts mean fewer seats per district, that is, a
#' lower district magnitude. For each number of districts the votes are drawn
#' once and every method is applied to the same votes.
#'
#' @param seed Integer: random seed.
#' @param dist Character: probability distribution of the votes, as in
#'   \code{\link{sampleElectionData}}. The default, \code{"dirichlet"}, needs
#'   no further arguments.
#' @param np Integer: number of parties.
#' @param ne Integer: number of simulated elections.
#' @param TS Integer: total number of seats.
#' @param nd_values Whole numbers: the numbers of districts to compare, each at
#'   most \code{TS}. \code{NULL} (default) takes those of 1, 2, 5, 10, 20, 40
#'   and 60 that leave at least 5 seats per district on average.
#' @param methods Character: one or more method codes, as in
#'   \code{\link{divisorMethods}}, or \code{"hamilton"}.
#' @param threshold Numeric: vote-share threshold in each district.
#' @param threshold_country Numeric: vote-share threshold in the whole country.
#'   When it is above 0, it replaces \code{threshold}.
#' @param formula_dist Character: method used to divide the seats among the
#'   districts, as in \code{\link{sampleElectionData}}.
#' @param ... Further arguments of \code{\link{sampleElectionData}}:
#'   \code{mean}, \code{sd}, \code{rate}, \code{max}, \code{phi},
#'   \code{votes_per_district} and \code{ordered}.
#'
#' @details
#' \code{\link{Disp2}} also varies district magnitude, but in another way: there
#' the number of districts stays the same and the total number of seats changes.
#'
#' The indexes are calculated from exact shares and are not rounded.
#' \code{\link{simulate_E}} rounds the indexes of each election, so averages
#' taken from its results can differ slightly.
#'
#' @return A data frame with one row per number of districts and method:
#'   \code{Method}; \code{Districts}; \code{DM}, the average number of seats per
#'   district; \code{LHI}, \code{GHI} and \code{SLI}, the average indexes;
#'   \code{LostVotes}, the average share of votes for parties that win no seat
#'   in the whole country; and \code{N}, the number of elections. The averages
#'   are \code{NA} if some district has no party that reaches the threshold.
#'
#' @seealso \code{\link{plot_magnitude_curve}} draws the result.
#'   \code{\link{threshold_curve}} varies the electoral threshold instead.
#'
#' @examples
#' magnitude_curve(seed = 1, np = 5, ne = 20, TS = 60,
#'                 nd_values = c(1, 4, 12), methods = c("dh", "sl"))
#'
#' @export
magnitude_curve <- function(seed, dist = "dirichlet", np, ne, TS,
                            nd_values = NULL,
                            methods = c("dh", "sl", "ad", "hamilton"),
                            threshold = 0, threshold_country = 0,
                            formula_dist = "hh", ...) {
  methods <- .check_methods(methods)
  .check_threshold(threshold)
  .check_threshold(threshold_country, "threshold_country")
  if (!.is_whole(TS) || TS < 1)
    stop("'TS' must be a positive whole number.")
  if (is.null(nd_values)) {
    nd_values <- c(1, 2, 5, 10, 20, 40, 60)
    nd_values <- nd_values[nd_values == 1 | TS >= 5 * nd_values]
  }
  if (length(nd_values) == 0L ||
      !all(vapply(nd_values, .is_whole, logical(1))) ||
      any(nd_values < 1) || any(nd_values > TS))
    stop("'nd_values' must be whole numbers between 1 and 'TS'.")

  level <- if (threshold_country > 0) "country" else "district"
  limit <- if (threshold_country > 0) threshold_country else threshold

  rows <- lapply(sort(unique(nd_values)), function(nd) {
    sample <- sampleElectionData(seed = seed, dist = dist, np = np, nd = nd,
                                 ne = ne, TS = TS, formula_dist = formula_dist,
                                 ...)
    seats <- .curve_seats(sample, methods, .excluded(sample, limit, level))
    data.frame(Method = methods, Districts = nd, DM = TS / nd,
               .curve_means(sample, seats, methods))
  })
  do.call(rbind, rows)
}


#' Average Disproportionality and Lost Votes for Different Thresholds
#'
#' The votes are drawn once. Every threshold and every method is then applied
#' to the same votes, so the results differ only because of the rules.
#'
#' @inheritParams magnitude_curve
#' @param nd Integer: number of districts.
#' @param TS Integer: total number of seats, at least \code{nd}.
#' @param thresholds Numeric: the vote-share thresholds to compare, between 0
#'   and 1. Default: 0, 0.01, \ldots, 0.10.
#' @param level Character: where a party must reach the threshold, in the whole
#'   \code{"country"} (default) or in each \code{"district"}.
#'
#' @details
#' Lost votes are the votes for parties that win no seat in the whole country.
#' They include votes for small parties that reach the threshold but win no
#' seat. This is why there can be lost votes without a threshold.
#'
#' If a threshold leaves some district without any party, its averages are
#' \code{NA}.
#'
#' The indexes use the votes of all parties, including those below the
#' threshold. They are calculated from exact shares and are not rounded.
#'
#' @return A data frame with one row per threshold and method: \code{Method};
#'   \code{Level}; \code{Threshold}; \code{LHI}, \code{GHI} and \code{SLI}, the
#'   average indexes; \code{LostVotes}, the average share of lost votes; and
#'   \code{N}, the number of elections.
#'
#' @seealso \code{\link{plot_threshold_curve}} draws the result.
#'   \code{\link{magnitude_curve}} varies the number of districts instead.
#'
#' @examples
#' threshold_curve(seed = 1, np = 8, nd = 5, ne = 20, TS = 50,
#'                 thresholds = c(0, 0.05, 0.10), methods = c("dh", "sl"))
#'
#' @export
threshold_curve <- function(seed, dist = "dirichlet", np, nd, ne, TS,
                            thresholds = (0:10) / 100,
                            level = c("country", "district"),
                            methods = c("dh", "sl", "ad", "hamilton"),
                            formula_dist = "hh", ...) {
  level <- match.arg(level)
  methods <- .check_methods(methods)
  if (!is.numeric(thresholds) || length(thresholds) == 0L ||
      anyNA(thresholds) || any(thresholds < 0 | thresholds > 1))
    stop("'thresholds' must be numbers between 0 and 1.")

  sample <- sampleElectionData(seed = seed, dist = dist, np = np, nd = nd,
                               ne = ne, TS = TS, formula_dist = formula_dist,
                               ...)
  rows <- lapply(sort(unique(thresholds)), function(limit) {
    seats <- .curve_seats(sample, methods, .excluded(sample, limit, level))
    data.frame(Method = methods, Level = level, Threshold = limit,
               .curve_means(sample, seats, methods))
  })
  do.call(rbind, rows)
}


#' Plot Average Disproportionality against District Magnitude
#'
#' Draws the result of \code{\link{magnitude_curve}}: one line per method. The
#' horizontal axis has a logarithmic scale.
#'
#' @param curve A data frame returned by \code{\link{magnitude_curve}}.
#' @param index Character: the index to draw, \code{"GHI"} (Gallagher, default),
#'   \code{"LHI"} (Loosemore-Hanby) or \code{"SLI"} (Sainte-Lague).
#'
#' @return A \code{ggplot} object.
#'
#' @examples
#' curve <- magnitude_curve(seed = 1, np = 5, ne = 20, TS = 60,
#'                          nd_values = c(1, 4, 12), methods = c("dh", "sl"))
#' plot_magnitude_curve(curve)
#'
#' @export
plot_magnitude_curve <- function(curve, index = c("GHI", "LHI", "SLI")) {
  index <- match.arg(index)
  .check_curve(curve, c("Districts", "DM"), "magnitude_curve")
  curve$Value <- curve[[index]]
  breaks <- sort(unique(curve$DM))

  .curve_plot(curve, "DM") +
    ggplot2::scale_x_log10(
      breaks = breaks, labels = format(round(breaks, 1), trim = TRUE,
                                       drop0trailing = TRUE),
      guide = ggplot2::guide_axis(check.overlap = TRUE)
    ) +
    ggplot2::labs(title = "Disproportionality and district magnitude",
                  subtitle = .curve_subtitle(curve),
                  x = "Seats per district (average)", y = paste("Mean", index))
}


#' Plot Average Disproportionality and Lost Votes against the Threshold
#'
#' Draws the result of \code{\link{threshold_curve}}: one line per method. The
#' upper panel shows an index of disproportionality, the lower panel the votes
#' for parties that win no seat.
#'
#' @param curve A data frame returned by \code{\link{threshold_curve}}.
#' @inheritParams plot_magnitude_curve
#'
#' @return A \code{ggplot} object.
#'
#' @examples
#' curve <- threshold_curve(seed = 1, np = 8, nd = 5, ne = 20, TS = 50,
#'                          methods = c("dh", "sl"))
#' plot_threshold_curve(curve)
#'
#' @export
plot_threshold_curve <- function(curve, index = c("GHI", "LHI", "SLI")) {
  index <- match.arg(index)
  .check_curve(curve, c("Level", "Threshold"), "threshold_curve")
  panels <- c(paste("Mean", index), "Lost votes (% of all votes)")
  long <- rbind(
    data.frame(curve, Value = curve[[index]], Panel = panels[1]),
    data.frame(curve, Value = 100 * curve$LostVotes, Panel = panels[2])
  )
  long$Panel <- factor(long$Panel, levels = panels)
  long$Percent <- 100 * long$Threshold

  .curve_plot(long, "Percent") +
    ggplot2::scale_x_continuous(
      breaks = sort(unique(long$Percent)),
      guide = ggplot2::guide_axis(check.overlap = TRUE)
    ) +
    ggplot2::facet_wrap(ggplot2::vars(Panel), ncol = 1, scales = "free_y") +
    ggplot2::labs(title = "Disproportionality, lost votes and the threshold",
                  subtitle = .curve_subtitle(curve),
                  x = paste0("Threshold (% of votes in the ",
                             curve$Level[1], ")"),
                  y = NULL)
}


# ---- Internal: seats and averages ----

.check_methods <- function(methods) {
  unknown <- setdiff(methods, names(.method_names))
  if (length(unknown) > 0L || length(methods) == 0L)
    stop("Unknown method(s): ", paste(unknown, collapse = ", "),
         ". Valid codes: ", paste(names(.method_names), collapse = ", "), ".",
         call. = FALSE)
  unique(methods)
}

## TRUE for each party, district and election in which the party is below the
## threshold. Same shape as sample$Votes_Dist_Party.
.excluded <- function(sample, limit, level) {
  votes <- sample$Votes_Dist_Party
  if (level == "district")
    return(sweep(votes, c(2, 3), apply(votes, c(2, 3), sum), "/") < limit)
  total <- apply(votes, c(1, 3), sum)                # parties x elections
  below <- sweep(total, 2, colSums(total), "/") < limit
  aperm(array(below, dim(votes)[c(1, 3, 2)]), c(1, 3, 2))
}

## Seats in the whole country: one matrix (parties x elections) per method.
## NULL if a district with seats has no party left.
.curve_seats <- function(sample, methods, excluded) {
  votes <- sample$Votes_Dist_Party
  votes[excluded] <- 0
  size <- dim(votes)
  magnitude <- matrix(unlist(sample$Seats_Dist), nrow = size[2])
  if (any(apply(votes, c(2, 3), sum) == 0 & magnitude > 0)) return(NULL)

  lapply(methods, function(code) {
    seats <- matrix(0, size[1], size[3])
    for (j in seq_len(size[3])) for (i in which(magnitude[, j] > 0)) {
      res <- if (code == "hamilton") {
        LR_Hamilton(sample$Party_Labels, votes[, i, j], magnitude[i, j],
                    order_name = FALSE)
      } else {
        divisorMethods(sample$Party_Labels, votes[, i, j], magnitude[i, j],
                       method = code, order_name = FALSE)
      }
      seats[, j] <- seats[, j] + res$Seats
    }
    seats
  })
}

## One row per method: means over the elections
.curve_means <- function(sample, seats, methods) {
  shares <- do.call(cbind, sample$Votes_Share_Party)  # parties x elections
  ne <- ncol(shares)
  if (is.null(seats))
    return(data.frame(LHI = NA_real_, GHI = NA_real_, SLI = NA_real_,
                      LostVotes = NA_real_, N = rep(ne, length(methods))))
  do.call(rbind, lapply(seats, function(s) {
    dev <- s / sample$Params[4] - shares
    data.frame(
      LHI = mean(colSums(abs(dev)) / 2),
      GHI = mean(sqrt(colSums(dev^2) / 2)),
      SLI = mean(colSums(ifelse(shares > 0, dev^2 / shares, 0))),
      LostVotes = mean(colSums(shares * (s == 0))),
      N = ne
    )
  }))
}


# ---- Internal: plots ----

.check_curve <- function(curve, columns, source) {
  needed <- c("Method", columns, "LHI", "GHI", "SLI", "LostVotes", "N")
  if (!is.data.frame(curve) || !all(needed %in% names(curve)))
    stop("'curve' must be a data frame returned by ", source, "().",
         call. = FALSE)
  if (all(is.na(curve$GHI)))
    stop("Nothing to draw: some district has no party that reaches the ",
         "threshold.", call. = FALSE)
}

.curve_subtitle <- function(curve) {
  n <- curve$N[1]
  paste0("Average of ", n, " simulated election", if (n != 1) "s", ".",
         if (anyNA(curve$GHI)) paste0(
           "\nPoints are missing where some district has no party that ",
           "reaches the threshold."))
}

## One colour and one shape per method, so that a method looks the same in
## every plot. Equivalent methods share them: their lines are identical.
.method_colours <- c(
  dh = "#0072B2", jef = "#0072B2", hb = "#0072B2", sl = "#D55E00",
  wb = "#D55E00", msl = "#A04000", hsl = "#7B241C", danish = "#8C6D1F",
  hh = "#007A5E", ad = "#A0446F", imperiali = "#000000", hamilton = "#6C6C6C"
)
.method_shapes <- c(
  dh = 16, jef = 16, hb = 16, sl = 17, wb = 17, msl = 2, hsl = 6, danish = 15,
  hh = 18, ad = 1, imperiali = 4, hamilton = 0
)

.curve_plot <- function(d, x) {
  codes <- unique(d$Method)
  labels <- unname(.method_names[codes])
  d$Method <- factor(.method_names[d$Method], levels = labels)
  guide <- if (length(codes) > 1L)
    ggplot2::guide_legend(nrow = ceiling(length(codes) / 4)) else "none"

  ggplot2::ggplot(d, ggplot2::aes(x = .data[[x]], y = Value, colour = Method,
                                  shape = Method)) +
    ggplot2::geom_line(linewidth = 0.8, na.rm = TRUE) +
    ggplot2::geom_point(size = 2.6, stroke = 1, na.rm = TRUE) +
    ggplot2::scale_y_continuous(limits = c(0, NA)) +
    ggplot2::scale_colour_manual(
      name = NULL, guide = guide,
      values = stats::setNames(.method_colours[codes], labels)) +
    ggplot2::scale_shape_manual(
      name = NULL, guide = guide,
      values = stats::setNames(.method_shapes[codes], labels)) +
    .plot_theme()
}
