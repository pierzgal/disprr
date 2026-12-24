#' Sample Election Data
#'
#' Generate pseudo-random election results from a specified probability
#' distribution.
#'
#' @param seed Integer: random seed for reproducibility.
#' @param dist Character: probability distribution for vote sampling. One of
#'   \code{"uniform"} (default), \code{"lnorm"}, \code{"exp"},
#'   \code{"dirichlet"}, or \code{"uniform_simplex"}. See Details.
#' @param np Integer: number of parties.
#' @param nd Integer: number of electoral districts.
#' @param ne Integer: number of elections.
#' @param mean Numeric: location parameter (\code{meanlog}) for the log-normal
#'   distribution.
#' @param sd Numeric: scale parameter (\code{sdlog}) for the log-normal
#'   distribution.
#' @param rate Numeric: rate parameter for the exponential distribution.
#' @param max Numeric: upper bound for the count-based distributions
#'   (\code{"uniform"}, \code{"lnorm"}, \code{"exp"}). Ignored for the
#'   simplex-based distributions.
#' @param phi Numeric: Dirichlet precision (concentration sum) for
#'   \code{dist = "dirichlet"}. Higher values yield less election-to-election
#'   variability. Default 20.
#' @param votes_per_district Numeric: total electorate per district. Used to
#'   convert Dirichlet vote shares into integer vote counts. Required for
#'   \code{dist = "dirichlet"} or \code{"uniform_simplex"}; ignored otherwise.
#' @param TS Integer: total number of seats to apportion among districts. At
#'   least \code{nd}.
#' @param formula_dist Character: method used to divide \code{TS} seats among
#'   districts. One of \code{"hamilton"}, \code{"ad"}, \code{"dh"}, or
#'   \code{"hh"}.
#' @param ordered Logical. If \code{TRUE} (default), votes are sorted by size
#'   in every district, so the same party is the largest one everywhere. If
#'   \code{FALSE}, votes stay as drawn and the ranking of parties can differ
#'   between districts.
#'
#' @details
#' The five distributions fall into two families.
#'
#' \strong{Independent count distributions} (\code{"uniform"}, \code{"lnorm"},
#' \code{"exp"}): each party's vote count is drawn independently and then
#' sorted within the district (see \code{ordered}), so that party labels
#' correspond to rank.
#'
#' \strong{Compositional (Dirichlet) distributions:}
#' \describe{
#'   \item{\code{"uniform_simplex"}}{Symmetric Dirichlet with all concentration
#'     parameters equal to 1 -- every vector of vote shares on the simplex is
#'     equally likely. Schuster, Pukelsheim, Drton & Draper (2003) make this
#'     assumption in their study of seat biases.}
#'   \item{\code{"dirichlet"}}{Asymmetric Dirichlet with concentration
#'     \eqn{\alpha = \phi\,\mu}, where \eqn{\mu} is the Taagepera-Allik
#'     expected-share vector (see \code{\link{taagepera_allik}}) and \eqn{\phi}
#'     is a precision parameter. Cohen & Hanretty (2024) use the same mean
#'     vector for their Dirichlet distributions.}
#' }
#'
#' For both Dirichlet variants, integer counts are obtained by multiplying the
#' simulated shares by \code{votes_per_district} and applying \code{floor()};
#' the result is then sorted within each district unless \code{ordered = FALSE}.
#' Sorting changes the averages:
#' for \code{"dirichlet"}, the largest party's mean share is above its
#' Taagepera-Allik value and the smallest party's is below it, more so when
#' \code{phi} is low.
#'
#' \strong{Party labels.} \code{P01} is the largest party when
#' \code{ordered = TRUE}. With \code{ordered = FALSE} and
#' \code{dist = "dirichlet"} it is the party with the largest expected share,
#' which need not be the largest in a given district. For the other
#' distributions with \code{ordered = FALSE} all parties have the same expected
#' share, so the labels say nothing about size.
#'
#' The seed is used only inside the function. The user's own random number
#' stream is restored afterwards.
#'
#' @return A list with components:
#'   \describe{
#'     \item{Votes_Dist_Party}{3D array \code{[party, district, election]}.}
#'     \item{Seats_Dist}{List of per-election seat allocations to districts.}
#'     \item{Votes_Share_Party}{List of per-election party vote shares.}
#'     \item{Votes_Total_Dist}{List of per-election district vote totals.}
#'     \item{Votes_Total_Party}{List of per-election party vote totals.}
#'     \item{Votes_Total}{List of per-election grand totals.}
#'     \item{Params}{Vector: \code{c(ne, nd, np, TS)}.}
#'     \item{Party_Labels}{Party labels, in the order of the rows of
#'       \code{Votes_Dist_Party}.}
#'   }
#'
#' @references
#' Cohen, D. & Hanretty, C. (2024). Simulating Party Shares.
#' \emph{Political Analysis}, 32(1), 140--147.
#'
#' Schuster, K., Pukelsheim, F., Drton, M. & Draper, N. R. (2003).
#' Seat biases of apportionment methods for proportional representation.
#' \emph{Electoral Studies}, 22(4), 651--676.
#'
#' Taagepera, R. & Allik, M. (2006). Seat Share Distribution of Parties:
#' Models and Empirical Patterns. \emph{Electoral Studies}, 25(4), 696--713.
#'
#' @export
sampleElectionData <- function(seed = 0,
                               dist = "uniform",
                               np,
                               nd,
                               ne,
                               mean = NULL,
                               sd = NULL,
                               rate = NULL,
                               max = NULL,
                               phi = 20,
                               votes_per_district = 1e5,
                               TS,
                               formula_dist,
                               ordered = TRUE) {
  rng <- .rng_state()
  on.exit(.restore_rng(rng))
  set.seed(seed)
  dist <- match.arg(dist, c("uniform", "lnorm", "exp",
                            "dirichlet", "uniform_simplex"))

  ## --- Input validation ---
  if (!.is_whole(np) || np < 2)
    stop("'np' must be a whole number, at least 2.")
  if (!.is_whole(nd) || nd < 1)
    stop("'nd' must be a whole number, at least 1.")
  if (!.is_whole(ne) || ne < 1)
    stop("'ne' must be a whole number, at least 1.")
  if (!.is_whole(TS) || TS < nd)
    stop("'TS' must be a whole number, at least as large as 'nd' ",
         "(one seat per district).")

  ## --- Distribution-specific input validation ---
  needed <- switch(dist,
    uniform = list(max = max),
    lnorm   = list(max = max, mean = mean, sd = sd),
    exp     = list(max = max, rate = rate)
  )
  for (arg in names(needed)) {
    if (!is.numeric(needed[[arg]]))
      stop("'", arg, "' must be supplied for dist = '", dist, "'.")
  }
  if (dist %in% c("dirichlet", "uniform_simplex")) {
    if (is.null(votes_per_district) || votes_per_district <= 0)
      stop("'votes_per_district' must be a positive number for dist = '",
           dist, "'.")
  }
  if (dist == "dirichlet" && (is.null(phi) || phi <= 0))
    stop("'phi' must be a positive number for dist = 'dirichlet'.")

  if (!isTRUE(ordered) && !isFALSE(ordered))
    stop("'ordered' must be TRUE or FALSE.")

  x <- array(dim = c(np, nd, ne))
  arrange <- if (ordered) sort else identity    # smallest party first

  if (dist %in% c("dirichlet", "uniform_simplex")) {
    ## Compositional path: draw shares on the simplex, scale to counts.
    alpha <- if (dist == "dirichlet") phi * taagepera_allik(np) else rep(1, np)
    for (j in seq_len(ne)) {
      shares <- gtools::rdirichlet(nd, alpha)   # nd x np matrix
      for (i in seq_len(nd)) {
        x[, i, j] <- arrange(floor(shares[i, ] * votes_per_district))
      }
    }
  } else {
    ## Independent-count path (legacy distributions).
    for (j in seq_len(ne)) {
      for (i in seq_len(nd)) {
        ## Truncated log-normal and exponential draws: a uniform number
        ## between 0 and P(X <= max), put through the quantile function.
        u <- stats::runif(np)
        x[, i, j] <- arrange(floor(switch(
          dist,
          uniform = u * max,
          lnorm   = pmin(stats::qlnorm(u * stats::plnorm(max, mean, sd),
                                       mean, sd), max),
          exp     = pmin(stats::qexp(u * stats::pexp(max, rate), rate), max)
        )))
      }
    }
  }

  ## A district without votes has no vote shares. This happens when most
  ## draws are below 1, because votes are rounded down to whole numbers.
  if (any(apply(x, c(2, 3), sum) == 0))
    stop("At least one simulated district received no votes. ",
         switch(dist,
           lnorm = "Raise 'mean' or lower 'sd'.",
           exp   = "Lower 'rate' or raise 'max'.",
           uniform = "Raise 'max'.",
           "Raise 'votes_per_district'."))

  csum <- vector("list", ne)
  rsum <- vector("list", ne)
  tsum <- vector("list", ne)

  for (i in seq_len(ne)) {
    if (nd > 1L) {
      csum[[i]] <- apply(x[, , i], 2, sum)
      rsum[[i]] <- apply(x[, , i], 1, sum)
    } else {
      csum[[i]] <- sum(x[, , i])
      rsum[[i]] <- x[, , i]
    }
    tsum[[i]] <- sum(x[, , i])
  }

  district_labels <- paste0("D", seq_len(nd))
  seats_dist <- vector("list", ne)

  for (i in seq_len(ne)) {
    if (formula_dist == "hamilton") {
      seats_dist[[i]] <- LR_Hamilton(
        parties = district_labels,
        votes = csum[[i]],
        seats = TS,
        order_name = FALSE
      )$Seats
    } else {
      seats_dist[[i]] <- divisorMethods(
        parties = district_labels,
        votes = csum[[i]],
        seats = TS,
        method = formula_dist,
        order_name = FALSE
      )$Seats
    }
  }

  votes_share <- lapply(seq_len(ne), \(i) rsum[[i]] / tsum[[i]])

  list(
    Votes_Dist_Party  = x,
    Seats_Dist        = seats_dist,
    Votes_Share_Party = votes_share,
    Votes_Total_Dist  = csum,
    Votes_Total_Party = rsum,
    Votes_Total       = tsum,
    Params            = c(ne, nd, np, TS),
    ## Sorted votes run from the smallest to the largest party. Unsorted ones
    ## follow the Dirichlet means, which start with the largest party.
    Party_Labels      = if (ordered) rev(if.parties.null(np)) else
      if.parties.null(np)
  )
}


# ----


#' Simulate Elections under Proportional Representation
#'
#' Simulates election results and computes per-party and aggregate
#' disproportionality measures.
#'
#' @param seed Integer: random seed.
#' @param dist Character: probability distribution. One of \code{"uniform"},
#'   \code{"lnorm"}, \code{"exp"}, \code{"dirichlet"}, or
#'   \code{"uniform_simplex"}; see \code{\link{sampleElectionData}}.
#' @param np,nd,ne Integer: number of parties, districts, elections.
#' @param mean,sd Numeric: log-normal parameters.
#' @param rate Numeric: exponential rate parameter.
#' @param max Numeric: upper bound for the count-based distributions.
#' @param phi Numeric: Dirichlet precision (concentration) for
#'   \code{dist = "dirichlet"}. Default 20.
#' @param votes_per_district Numeric: total electorate per district, used to
#'   convert Dirichlet shares to integer vote counts. Required for
#'   \code{dist = "dirichlet"} or \code{"uniform_simplex"}.
#' @param TS Integer: total seats.
#' @param formula Character: apportionment method (e.g., \code{"dh"}, \code{"sl"},
#'   \code{"hamilton"}).
#' @param formula_dist Character: method for distributing seats among districts.
#' @param threshold Numeric: district-level threshold, a share in
#'   \code{[0, 1]}. Ignored when \code{threshold_country} is above 0.
#' @param threshold_country Numeric: country-level threshold, a share in
#'   \code{[0, 1]}. When above 0 it replaces the district-level threshold.
#' @param ordered Logical: should the same party be the largest one in every
#'   district? See \code{\link{sampleElectionData}}.
#'
#' @return A list with components:
#'   \describe{
#'     \item{Seat_Excess}{Per-party, per-election seat excess measures.}
#'     \item{Apportionment}{Full district-level apportionment data.}
#'     \item{Disproportionality_per_elec}{Aggregate indexes per election.}
#'     \item{Summary}{Data frame of descriptive statistics, one row per index:
#'       number of elections (\code{n}), \code{mean}, \code{sd}, \code{median},
#'       \code{min}, \code{max}, \code{range}, standard error of the mean
#'       (\code{se}), \code{IQR}, and the 10th, 25th, 75th and 90th
#'       percentiles.}
#'   }
#'
#' @export
simulate_E <- function(seed,
                       dist = "lnorm",
                       np, nd, ne,
                       mean = NULL, sd = NULL, rate = NULL, max = NULL,
                       phi = 20,
                       votes_per_district = 1e5,
                       TS,
                       formula,
                       formula_dist = "hh",
                       threshold = 0,
                       threshold_country = 0,
                       ordered = TRUE) {
  .check_threshold(threshold)
  .check_threshold(threshold_country, "threshold_country")

  sample <- sampleElectionData(
    seed = seed, dist = dist, np = np, nd = nd, ne = ne,
    mean = mean, sd = sd, rate = rate, max = max,
    phi = phi, votes_per_district = votes_per_district,
    TS = TS, formula_dist = formula_dist, ordered = ordered
  )

  apportionment <- .ProportionalRepresentation(
    sample = sample, formula = formula,
    threshold = threshold, threshold_country = threshold_country
  )
  apportionment$Party <- as.character(apportionment$Party)

  ## Vote shares at country level. Kept at full precision: this column feeds
  ## the disproportionality indexes below, so rounding here would propagate
  ## into LHI / GHI / SLI. Display columns are rounded in seat_excess instead.
  vote_share_list <- vector("list", ne)
  for (i in seq_len(ne)) {
    vote_share_list[[i]] <- data.frame(
      VoteShareTotalParty = sample$Votes_Share_Party[[i]],
      ## Not as.integer(): R integers end at about 2.1 billion
      VotesTotalParty = sample$Votes_Total_Party[[i]],
      elec = paste0("e", i),
      Party = sample$Party_Labels,
      stringsAsFactors = FALSE
    )
    vote_share_list[[i]] <- vote_share_list[[i]][
      order(-vote_share_list[[i]]$VoteShareTotalParty), ]
  }
  vote_share <- do.call(rbind, vote_share_list)

  apportionment <- merge(apportionment, vote_share, by = c("Party", "elec"),
                         all.x = TRUE)

  ## Aggregate seats across districts within each election
  agg <- stats::aggregate(
    Seats ~ elec + Party,
    data = apportionment,
    FUN = sum
  )
  names(agg)[3] <- "seats"
  agg$seat_perc <- agg$seats / TS
  agg$TS <- TS
  agg <- merge(agg, vote_share, by = c("Party", "elec"), all.x = TRUE)

  ## Ideal seat shares
  seats_ideal <- .seatsIdeal(ne, nd, np, sample)
  merged <- merge(agg, seats_ideal, by = c("Party", "elec"), all.x = TRUE)

  ## Seat excesses
  seat_excess <- data.frame(
    PartyID    = merged$Party,
    ElectionID = merged$elec,
    Seats      = as.integer(merged$seats),
    SeatShare  = signif(merged$seat_perc, 3),
    Votes      = merged$VotesTotalParty,
    VoteShare  = signif(merged$VoteShareTotalParty, 3),
    SQ         = signif(merged$SeatShareIdeal * TS, 3),
    SE1_i      = signif(merged$seats - merged$VoteShareTotalParty * TS, 3),
    SE2_i      = signif(merged$seat_perc - merged$VoteShareTotalParty, 3),
    RSE2_i     = signif(
      ifelse(merged$SeatShareIdeal > 0,
             (merged$seat_perc - merged$SeatShareIdeal) / merged$SeatShareIdeal,
             NA_real_),
      3
    ),
    stringsAsFactors = FALSE
  )

  ## Aggregate disproportionality indexes per election.
  ## Computed from full-precision shares (seat_perc, VoteShareTotalParty,
  ## SeatShareIdeal) rather than the display-rounded columns of seat_excess,
  ## so rounding error is not propagated into the indexes.
  disp_metrics <- lapply(split(merged, merged$elec), \(df) {
    s  <- df$seat_perc
    v  <- df$VoteShareTotalParty
    si <- df$SeatShareIdeal
    rse2 <- ifelse(si > 0, (s - si) / si, NA_real_)
    sl_terms <- ifelse(v > 0, (s - v)^2 / v, 0)
    data.frame(
      ElectionID = df$elec[1],
      meanRSE2 = signif(sum(abs(rse2), na.rm = TRUE) / np, 3),
      LHI  = signif(0.5 * sum(abs(s - v)), 4),
      GHI  = signif(sqrt(0.5 * sum((s - v)^2)), 3),
      SLI  = signif(sum(sl_terms), 4),
      ENPP = signif(1 / sum(s^2), 3),
      NPP  = sum(s > 0),
      stringsAsFactors = FALSE
    )
  })
  disp <- do.call(rbind, disp_metrics)
  rownames(disp) <- NULL

  summary_stats <- .describe_indexes(disp[, c("meanRSE2", "LHI", "GHI", "SLI")])

  ## Restore natural election order (e1, e2, ..., e10, ..., e50). aggregate /
  ## merge / split sort by string keys and produce a lex order
  ## (e1, e10, ..., e5, e50, e6, ..., e9), which is confusing when the user
  ## prints or iterates over these tables. Cosmetic only; the per-election
  ## index values themselves are unchanged. Matches Disp2()$summary, which
  ## already applies the same fix.
  disp        <- disp[gtools::mixedorder(disp$ElectionID), ]
  seat_excess <- seat_excess[gtools::mixedorder(seat_excess$ElectionID), ]
  rownames(disp) <- NULL
  rownames(seat_excess) <- NULL

  list(
    Seat_Excess              = seat_excess,
    Apportionment            = apportionment,
    Disproportionality_per_elec = disp,
    Summary                  = summary_stats
  )
}


# ----


#' Per-party Disproportionality across District Sizes
#'
#' Computes per-party disproportionality measures using simulated election data
#' across a range of total seat counts.
#'
#' @param seed,dist,np,nd,ne,rate,mean,sd,max,phi,votes_per_district,ordered
#'   Parameters passed to \code{simulate_E}.
#' @param formula Character: apportionment method.
#' @param formula_dist Character: method for inter-district seat allocation.
#' @param threshold,threshold_country Numeric: electoral thresholds. A
#'   country-level threshold above 0 replaces the district-level one.
#' @param minTS,maxTS,jump Integer: range and step for total seats.
#'
#' @return A list with components:
#'   \describe{
#'     \item{sb_bw}{Full per-district data across all seat sizes.}
#'     \item{ese}{Mean seat bias SB1 by party and seat size.}
#'     \item{ese2}{Mean seat bias SB2 by party and seat size.}
#'     \item{ese_mean}{Grand mean bias ESB1 by party.}
#'     \item{sim}{List of simulation results per seat size.}
#'   }
#'
#' @export
simulate_Disp <- function(seed = 0,
                          dist = "lnorm",
                          np,
                          nd = 1,
                          ne,
                          rate = 1 / 25000,
                          mean = 10,
                          sd = 1.2,
                          max = 100000,
                          phi = 20,
                          votes_per_district = 1e5,
                          formula,
                          formula_dist = "hh",
                          threshold = 0,
                          threshold_country = 0,
                          minTS = 3,
                          maxTS = 20,
                          jump = 2,
                          ordered = TRUE) {
  if (nd >= minTS)
    stop("'nd' must be less than 'minTS'.")

  ts_seq <- seq(from = minTS, to = maxTS, by = jump)
  sb_bw_list <- vector("list", length(ts_seq))
  sim_list <- vector("list", length(ts_seq))

  for (k in seq_along(ts_seq)) {
    i <- ts_seq[k]
    sim_list[[k]] <- simulate_E(
      seed = seed, dist = dist, np = np, nd = nd, ne = ne,
      mean = mean, sd = sd, rate = rate, max = max,
      phi = phi, votes_per_district = votes_per_district,
      TS = i, formula = formula, formula_dist = formula_dist,
      threshold = threshold, threshold_country = threshold_country,
      ordered = ordered
    )

    apport <- sim_list[[k]]$Apportionment
    apport$method <- formula
    apport$TS <- i
    apport$SE1_i <- apport$Seats - apport$VoteShare * apport$distTS
    apport$SE2_i <- apport$SeatShare - apport$VoteShare
    sb_bw_list[[k]] <- apport
  }

  sb_bw <- do.call(rbind, sb_bw_list)

  ## Aggregate seat totals per election-party-TS
  sb_bw_agg <- stats::aggregate(
    Seats ~ TS + elec + Party,
    data = sb_bw,
    FUN = sum
  )
  names(sb_bw_agg)[4] <- "SeatTotal"

  sb_bw_agg <- merge(sb_bw_agg,
    unique(sb_bw[, c("TS", "elec", "Party", "VoteShareTotalParty")]),
    by = c("TS", "elec", "Party"), all.x = TRUE
  )
  sb_bw_agg$SeatShareTotal <- sb_bw_agg$SeatTotal / sb_bw_agg$TS
  sb_bw_agg$SE2T_i <- sb_bw_agg$SeatShareTotal - sb_bw_agg$VoteShareTotalParty

  ## Drop VoteShareTotalParty before the merge: sb_bw already carries it, and
  ## keeping it on both sides would yield .x / .y suffixed duplicate columns.
  sb_bw_agg$VoteShareTotalParty <- NULL

  sb_bw <- merge(sb_bw, sb_bw_agg, by = c("Party", "elec", "TS"), all.x = TRUE)

  ## Expected seat biases
  sb_bw$SB1_i_raw <- sb_bw$Seats - sb_bw$VoteShare * sb_bw$distTS
  sb_bw$SB2_i_raw <- sb_bw$SeatShare - sb_bw$VoteShare

  ese_agg <- do.call(rbind, lapply(
    split(sb_bw, interaction(sb_bw$TS, sb_bw$Party, drop = TRUE)),
    \(df) data.frame(
      TS = df$TS[1], Party = df$Party[1],
      SB1_i = mean(df$SB1_i_raw), V = mean(df$Votes),
      stringsAsFactors = FALSE
    )
  ))
  rownames(ese_agg) <- NULL

  ese2_agg <- do.call(rbind, lapply(
    split(sb_bw, interaction(sb_bw$TS, sb_bw$Party, drop = TRUE)),
    \(df) data.frame(
      TS = df$TS[1], Party = df$Party[1],
      SB2_i = mean(df$SB2_i_raw, na.rm = TRUE), V = mean(df$Votes),
      stringsAsFactors = FALSE
    )
  ))
  rownames(ese2_agg) <- NULL

  ese_mean_grand <- do.call(rbind, lapply(
    split(ese_agg, ese_agg$Party),
    \(df) data.frame(
      Party = df$Party[1],
      ESB1 = mean(df$SB1_i), TV = sum(df$V),
      stringsAsFactors = FALSE
    )
  ))
  rownames(ese_mean_grand) <- NULL

  list(
    sb_bw    = sb_bw,
    ese      = ese_agg,
    ese2     = ese2_agg,
    ese_mean = ese_mean_grand,
    sim      = sim_list
  )
}


# ----


## District magnitude as an ordered set of axis / legend labels
.dm_factor <- function(dm) factor(round(dm, 2))

## Box plot with thin lines. ggplot2 4.0.0 replaced the 'fatten' argument
## with 'median.linewidth' (fatten times the line width of the box).
.thin_boxplot <- function(mapping, outlier.size) {
  args <- list(mapping = mapping, linewidth = 0.25, outlier.size = outlier.size)
  if (utils::packageVersion("ggplot2") >= "4.0.0") {
    args$median.linewidth <- 0.1
  } else {
    args$fatten <- 0.4
  }
  do.call(ggplot2::geom_boxplot, args)
}


#' Plot Per-party Disproportionality Measures
#'
#' Produces diagnostic plots for per-party disproportionality across district
#' sizes.
#'
#' @param bias_data A list returned by \code{simulate_Disp}.
#' @param tse Numeric vector: horizontal reference lines for the plots of seat
#'   excess in seats. Default 0 (exact proportionality). For d'Hondt with
#'   three parties, all vote shares equally likely, the theoretical seat biases
#'   are \code{c(5/12, -1/12, -4/12)} from the largest to the smallest party
#'   (Schuster et al., 2003). \code{\link{seat_bias_theory}} gives the values
#'   for other numbers of parties and two other methods.
#'
#' @details
#' \code{DM} in the plots is district magnitude: total seats divided by the
#' number of districts.
#'
#' @return A list of \code{ggplot} objects.
#'
#' @references
#' Schuster, K., Pukelsheim, F., Drton, M. & Draper, N. R. (2003).
#' Seat biases of apportionment methods for proportional representation.
#' \emph{Electoral Studies}, 22(4), 651--676.
#'
#' @export
plot_Disp <- function(bias_data, tse = 0) {
  sb <- bias_data$sb_bw

  ## District magnitude = total seats / number of districts
  nd <- length(unique(sb$dist))
  sb$DM <- .dm_factor(sb$TS / nd)
  ese <- bias_data$ese
  ese$DM <- .dm_factor(ese$TS / nd)
  ese2 <- bias_data$ese2
  ese2$DM <- .dm_factor(ese2$TS / nd)

  base_theme <- ggplot2::theme_classic() +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_line(linewidth = 0.3, color = "red"),
      axis.line  = ggplot2::element_line(linewidth = 0.3, color = "black"),
      axis.ticks = ggplot2::element_line(linewidth = 0.3, color = "black"),
      text = ggplot2::element_text(size = 12)
    )

  viridis_fill <- ggplot2::scale_fill_viridis_d(
    name = "DM", option = "D", begin = 0.5
  )

  ## Plot 1: SE1_i by raw Seats
  p1 <- ggplot2::ggplot(sb) +
    .thin_boxplot(
      ggplot2::aes(x = Party, y = Seats - VoteShare * distTS, fill = DM),
      outlier.size = 0.3
    ) +
    ggplot2::ylab("SE1_i(DM)") +
    viridis_fill +
    ggplot2::geom_hline(yintercept = tse) +
    base_theme

  ## Plot 2: SE2_i faceted by party
  viridis_fill2 <- ggplot2::scale_fill_viridis_d(
    name = "DM", option = "D", begin = 0.6
  )

  p2 <- ggplot2::ggplot(sb) +
    .thin_boxplot(
      ggplot2::aes(x = "", y = SeatShare - VoteShare, fill = DM),
      outlier.size = 0.3
    ) +
    ggplot2::facet_wrap(~Party) +
    ggplot2::ylab("SE2_i(DM)") +
    viridis_fill2 +
    ggplot2::geom_hline(yintercept = 0, colour = "blue") +
    base_theme +
    ggplot2::stat_summary(
      ggplot2::aes(x = "", y = SeatShare - VoteShare, fill = DM),
      fun = "mean", shape = 3, geom = "point", size = 2,
      position = ggplot2::position_dodge(width = 0.75), color = "black"
    )

  ## Plot 3: SB1_i bias
  p3 <- ggplot2::ggplot(ese) +
    ggplot2::geom_point(
      ggplot2::aes(x = Party, y = SB1_i, colour = DM),
      size = 4, alpha = 0.5
    ) +
    ggplot2::ylab("B_i1(DM)") +
    ggplot2::facet_grid(~V) +
    ggplot2::scale_colour_viridis_d(name = "DM") +
    ggplot2::theme_classic() +
    ggplot2::geom_hline(yintercept = tse)

  ## Plot 4: SB2_i bias
  p4 <- ggplot2::ggplot(ese2) +
    ggplot2::geom_point(
      ggplot2::aes(x = Party, y = SB2_i, colour = DM),
      size = 4, alpha = 0.5
    ) +
    ggplot2::ylab("B_i2(DM)") +
    ggplot2::facet_grid(~V) +
    ggplot2::scale_colour_viridis_d(name = "DM") +
    ggplot2::theme_classic() +
    ggplot2::geom_hline(yintercept = 0)

  ## Plot 5: ESB1 grand mean
  p5 <- ggplot2::ggplot(bias_data$ese_mean) +
    ggplot2::geom_point(
      ggplot2::aes(x = Party, y = ESB1, colour = factor(TV)),
      size = 4, alpha = 0.5
    ) +
    ggplot2::ylab("B_i1(DM)") +
    ggplot2::theme_classic() +
    ggplot2::geom_hline(yintercept = tse) +
    ggplot2::scale_colour_viridis_d(name = "TV")

  list(p1, p2, p3, p4, p5)
}


# ----


#' Aggregate-Level Disproportionality Measures
#'
#' Runs simulations across multiple apportionment methods and seat counts,
#' computing aggregate disproportionality indexes (GHI, LHI, SLI, ENPP, NPP).
#' Optionally fits \eqn{GHI \sim C \cdot e^{\alpha \cdot DM}} models.
#'
#' @param seed,np,nd,ne,dist,rate,mean,sd,max,phi,votes_per_district,ordered
#'   Parameters passed to \code{simulate_E}.
#' @param minTS,maxTS,jump Integer: range and step for total seats.
#' @param threshold,threshold_country Numeric: electoral thresholds. A
#'   country-level threshold above 0 replaces the district-level one.
#' @param start_C,start_alpha Numeric: NLS starting values.
#' @param model Logical: if \code{TRUE}, fit exponential decay models.
#' @param methods Character vector: method codes to simulate. Defaults to
#'   \code{c("dh", "sl", "msl", "hamilton", "hh", "ad", "imperiali", "danish")}.
#'   Any divisor-method code accepted by \code{divisorMethods} (\code{"dh"},
#'   \code{"sl"}, \code{"msl"}, \code{"danish"}, \code{"hsl"}, \code{"imperiali"},
#'   \code{"hh"}, \code{"wb"}, \code{"jef"}, \code{"ad"}, \code{"hb"}) or
#'   \code{"hamilton"} may be supplied; an unknown code raises an error.
#' @param formula_dist Character: method for inter-district seat allocation.
#'
#' @return A list with \code{summary} (combined disproportionality data; the
#'   column \code{TS} holds total seats and \code{DM} the average district
#'   magnitude, i.e. \code{TS / nd}), per-method model objects (if \code{model = TRUE}), and per-method
#'   raw simulation results.
#'
#' @export
Disp2 <- function(seed = 0,
                  np = 3,
                  nd = 1,
                  ne = 100,
                  dist = "lnorm",
                  rate = 1 / 25000,
                  mean = 10,
                  sd = 1.2,
                  max = 100000,
                  phi = 20,
                  votes_per_district = 1e5,
                  minTS = 3,
                  maxTS = 20,
                  jump = 1,
                  threshold = 0,
                  threshold_country = 0,
                  start_C = 0.2,
                  start_alpha = -0.2,
                  model = TRUE,
                  methods = c("dh", "sl", "msl", "hamilton",
                              "hh", "ad", "imperiali", "danish"),
                  formula_dist = "hh",
                  ordered = TRUE) {

  method_labels <- c(
    dh = "DH", sl = "SL", msl = "MSL", danish = "Danish", hsl = "HSL",
    imperiali = "Imperiali", hh = "HH", wb = "WB", jef = "Jef",
    ad = "A", hb = "HB", hamilton = "H"
  )

  unknown <- setdiff(methods, names(method_labels))
  if (length(unknown) > 0L)
    stop("Unknown method(s): ", paste(unknown, collapse = ", "),
         ". Valid codes: ", paste(names(method_labels), collapse = ", "), ".")

  ts_seq <- seq(from = minTS, to = maxTS, by = jump)

  all_disp   <- vector("list", length(methods))
  all_raw    <- vector("list", length(methods))
  all_models <- list()

  for (m_idx in seq_along(methods)) {
    meth <- methods[m_idx]
    label <- method_labels[[meth]]

    raw_list  <- vector("list", length(ts_seq))
    disp_list <- vector("list", length(ts_seq))

    for (k in seq_along(ts_seq)) {
      i <- ts_seq[k]
      raw_list[[k]] <- simulate_E(
        seed = seed, np = np, nd = nd, ne = ne,
        dist = dist, rate = rate, mean = mean, sd = sd, max = max,
        phi = phi, votes_per_district = votes_per_district,
        TS = i, formula = meth, formula_dist = formula_dist,
        threshold = threshold, threshold_country = threshold_country,
        ordered = ordered
      )

      disp_df <- raw_list[[k]]$Disproportionality_per_elec
      disp_df$method <- label
      disp_df$DM <- i / nd    # district magnitude: seats per district
      disp_df$TS <- i
      disp_df$NP <- np
      disp_list[[k]] <- disp_df
    }

    lghi <- do.call(rbind, disp_list)

    if (model) {
      nls_fit <- tryCatch(
        stats::nls(
          GHI ~ C * exp(alpha * DM),
          start = list(C = start_C, alpha = start_alpha),
          data = lghi
        ),
        error = \(e) {
          warning(sprintf("NLS fit failed for method '%s': %s", label, e$message))
          NULL
        }
      )

      if (!is.null(nls_fit)) {
        lghi$GHI_predicted <- stats::predict(nls_fit)
        all_models[[paste0("Model_", label)]] <- nls_fit
      } else {
        ## Keep the column present (filled with NA) so the per-method data
        ## frames stay rbind-compatible when some fits fail and others succeed.
        lghi$GHI_predicted <- NA_real_
      }
    }

    all_disp[[m_idx]] <- lghi
    all_raw[[m_idx]] <- raw_list
    names(all_raw)[m_idx] <- label
  }

  lghi_all <- do.call(rbind, all_disp)
  lghi_all <- lghi_all[gtools::mixedorder(lghi_all$ElectionID), ]
  rownames(lghi_all) <- NULL

  out <- c(list(summary = lghi_all), all_models, all_raw)
  out
}


# ----


#' Plot Aggregate-Level Disproportionality Measures
#'
#' Produces faceted plots of GHI, NPP, and ENPP across district magnitudes
#' and apportionment methods.
#'
#' @param data A list returned by \code{Disp2}.
#' @param methods Character vector: labels of the methods to draw, as in the
#'   \code{method} column of \code{data$summary} (e.g. \code{"DH"}).
#'   \code{NULL} (default) draws every method in the data. Labels that are not
#'   in the data give a warning, or an error if none of them is.
#' @param vlines Numeric vector: x-axis positions for vertical reference lines.
#'   Default is \code{NULL} (no vertical lines). Values refer to factor levels
#'   on the DM axis.
#'
#' @return A list of \code{ggplot} objects: \code{plot_GHI}, \code{plot_NPP},
#'   \code{plot_ENPP}.
#'
#' @export
plot_Disp2 <- function(data = NULL,
                       methods = NULL,
                       vlines = NULL) {
  lghi_all <- data[["summary"]]
  available <- unique(lghi_all$method)
  if (is.null(methods)) methods <- available
  absent <- setdiff(methods, available)
  if (length(absent) > 0L) {
    msg <- paste0("Not in the data: ", paste(absent, collapse = ", "),
                  ". Available labels: ", paste(available, collapse = ", "), ".")
    if (length(absent) == length(unique(methods))) stop(msg) else warning(msg)
  }
  lghi_all <- lghi_all[lghi_all$method %in% methods, ]

  base_theme <- ggplot2::theme_classic() +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_line(linewidth = 0.1, color = "red"),
      axis.line  = ggplot2::element_line(linewidth = 0.35, color = "black"),
      axis.ticks = ggplot2::element_line(linewidth = 0.35, color = "black"),
      text = ggplot2::element_text(size = 12)
    )

  vlines_layer <- if (!is.null(vlines)) {
    ggplot2::geom_vline(
      xintercept = vlines,
      linewidth = 0.45, linetype = "longdash", colour = "green"
    )
  }

  ## GHI plot
  has_predicted <- "GHI_predicted" %in% names(lghi_all)

  plot_GHI <- ggplot2::ggplot(lghi_all) +
    .thin_boxplot(
      ggplot2::aes(x = .dm_factor(DM), y = GHI),
      outlier.size = 0.6
    ) +
    ggplot2::facet_wrap(~method) +
    ggplot2::xlab("DM") +
    ggplot2::ylab("GHI") +
    base_theme

  if (has_predicted) {
    plot_GHI <- plot_GHI +
      ggplot2::geom_line(
        ggplot2::aes(x = .dm_factor(DM), y = GHI_predicted, group = 1),
        linewidth = 0.35, colour = "blue"
      )
  }

  if (!is.null(vlines_layer)) {
    plot_GHI <- plot_GHI + vlines_layer
  }

  ## NPP plot
  plot_NPP <- ggplot2::ggplot(lghi_all) +
    ggplot2::geom_count(
      ggplot2::aes(x = DM, y = NPP),
      colour = "red", alpha = 0.7
    ) +
    ggplot2::facet_wrap(~method) +
    ggplot2::xlab("DM") + ggplot2::ylab("NPP") +
    base_theme

  ## ENPP plot
  plot_ENPP <- ggplot2::ggplot(lghi_all) +
    ggplot2::geom_count(
      ggplot2::aes(x = DM, y = ENPP),
      colour = "red", alpha = 0.8, shape = 1
    ) +
    ggplot2::facet_wrap(~method) +
    ggplot2::xlab("DM") + ggplot2::ylab("ENPP") +
    base_theme

  list(plot_GHI = plot_GHI, plot_NPP = plot_NPP, plot_ENPP = plot_ENPP)
}
