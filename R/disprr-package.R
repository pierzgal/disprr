#' disprr: Simulate Proportional Representation Elections
#'
#' Apportion seats, simulate elections under proportional representation, and
#' measure how far seat shares depart from vote shares.
#'
#' @section Main functions:
#' \describe{
#'   \item{Apportionment}{\code{\link{divisorMethods}},
#'     \code{\link{LR_Hamilton}}}
#'   \item{Simulation}{\code{\link{sampleElectionData}},
#'     \code{\link{simulate_E}}, \code{\link{simulate_Disp}},
#'     \code{\link{Disp2}}}
#'   \item{Seat bias}{\code{\link{seat_bonus}}, \code{\link{seat_staircase}},
#'     \code{\link{seat_bias_theory}}}
#'   \item{Electoral rules}{\code{\link{magnitude_curve}},
#'     \code{\link{threshold_curve}}}
#'   \item{Plots}{\code{\link{plot_seat_bonus}},
#'     \code{\link{plot_seat_staircase}}, \code{\link{plot_Disp}},
#'     \code{\link{plot_Disp2}}, \code{\link{plot_magnitude_curve}},
#'     \code{\link{plot_threshold_curve}}}
#' }
#'
#' The user guide opens with \code{vignette("disprr")} if the package was
#' installed with its vignette.
#'
#' @keywords internal
"_PACKAGE"
