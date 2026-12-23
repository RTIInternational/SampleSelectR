#' Systematic Sampling Without Replacement
#'
#' Draws a systematic sample of size `n` from a data frame. Each unit has an
#' equal probability of being selected.
#'
#' The selection is the same as [sys_pps()] with every unit given the same
#' measure of size: the sampling interval is k = N / n, and the rows selected
#' are floor(r), floor(r + k), ..., floor(r + (n - 1)k), where r is a random
#' start in \[1, k + 1).
#'
#' @param frame a `data.frame`, `tibble`, or `data.table` containing the
#'   sampling frame. Must have at least one row.
#' @param n Integer. The desired sample size. Must be less than or equal to the
#'   number of rows in `frame`.
#' @param curstrat Character or NULL. Optional stratum name for printing
#'   messages.
#' @param outall logical indicator for whether full frame is returned or just
#'   the sample
#'
#' @return An object of the same class as `frame` (`data.frame`, `tibble`, or
#'   `data.table`) with the original columns plus:
#' \describe{
#'   \item{SelectionIndicator}{TRUE if selected, FALSE otherwise. Only included
#'     if \code{outall = TRUE}.}
#'   \item{SelectionProbability}{Equal to n / N for all units.}
#'   \item{SamplingWeight}{Equal to N / n for selected units, NA otherwise.}
#' }
#'
#'
#' @references Kalton, G. (1983). *Introduction to Survey Sampling*. SAGE
#'   Publications. https://doi.org/10.4135/9781412984683
#' @examples
#'
#' # Sort by Region, Division, and Pop_Tot, then take a sample
#' puma_sorted <- puma_2023[
#'   order(puma_2023$Region, puma_2023$Division, puma_2023$Pop_Tot),
#' ]
#' sys(puma_sorted, n = 50, outall = FALSE)
#'
#' # Return full dataset with selection indicators
#' sys(puma_sorted, n = 50, outall = TRUE)
#'

#'
#' @export

sys <- function(frame, n, curstrat = NULL, outall = FALSE) {
  check_frame_type(frame)
  check_n(n, frame, curstrat, n_le_N = TRUE)
  check_outall(outall)

  N <- nrow(frame)

  # Systematic PPS selection with every unit the same size is equal-probability
  # systematic selection: interval k = N / n, and since n <= N, no unit is hit
  # more than once
  sel <- sys_pps_select(rep(1, N), n)
  selected <- sel$hits > 0

  out <- as_plain_df(frame)
  out$SelectionIndicator <- selected
  out$SelectionProbability <- n / N
  out$SamplingWeight <- weight_if_selected(selected, N / n)

  # Output to screen. The random start is printed in [1, k + 1) so that the
  # first selected row is floor(r); sys_pps_select() draws it in [0, k).
  Sampling_Output(n, N, k = sel$k, r = sel$r + 1, curstrat = curstrat)

  # Return only the sample or the frame with selection indicator based on value of outall
  if (!outall) {
    out <- keep_selected(out, selected)
  }
  restore_class(out, frame)
}
