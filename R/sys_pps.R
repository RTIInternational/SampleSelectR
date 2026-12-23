#' Select a systematic PPS sample
#'
#' Draws a systematic sample of size n. Each unit's probability of selection is
#' proportional to its size measure.
#'
#' @param frame The input data frame for the function to work on.
#'
#' @param n The sample size, the parameter expects an integer of length 1.  The
#'   function will check if n is less than or equal to the number of rows in the
#'   input frame.
#'
#' @param mos The measure of size, the parameter expects a character string to
#'   indicate the variable to be use as the measure of size.  The variable must
#'   exists on the frame and be a non-missing numeric variable with all values
#'   greater than 0.
#'
#' @param outall Output all records or selected records.  If outall is TRUE,
#'   then all records are return and the following variables are created:
#'   SelectionIndicator, SamplingWeight, NumberHits, and ExpectedHits.  If
#'   outall is FALSE, then the selected records are return and the following
#'   variables are created:  SamplingWeight, NumberHits, ExpectedHits.
#'
#' @param curstrat A character variable that specifies the current strata, only
#'   used as an assertion for the n == N test.
#'
#' @return Returns an object of the same class as `frame` (`data.frame`,
#'   `tibble`, or `data.table`) that contains the weight, selection probability,
#'   number of hits, etc plus all original variables.
#'
#' @examples
#'
#' # PPS sample of 75 counties using Pop_Tot as the measure of size
#' # Return only the sampled counties
#' sys_pps(county_2023, mos = "Pop_Tot", n = 75, outall = FALSE)
#'
#' # Return the full dataset with selection indicators
#' sys_pps(county_2023, mos = "Pop_Tot", n = 75, outall = TRUE)
#'
#' @export

sys_pps <- function(frame, n, mos, outall = FALSE, curstrat = NULL) {
  check_frame_type(frame)
  check_n(n, frame, curstrat, n_le_N = TRUE)
  check_outall(outall)
  check_string_mos(mos, frame)

  N <- nrow(frame)
  out <- as_plain_df(frame)
  sel <- sys_pps_select(out[[mos]], n)

  # Sampling-related columns
  expectedHits <- n * (out[[mos]] / sel$total_size)
  selected <- sel$hits > 0

  out$SelectionIndicator <- selected
  out$SamplingWeight <- weight_if_selected(selected, expectedHits^-1)
  out$NumberHits <- sel$hits
  out$ExpectedHits <- expectedHits

  if (!outall) {
    out <- keep_selected(out, selected)
  }

  # Output to screen
  Sampling_Output(n, N, k = sel$k, r = sel$r, curstrat = curstrat)

  restore_class(out, frame)
}

# Systematic PPS selection
#
# Lays the units end to end on a line, each taking a length equal to its
# size, and selects the units containing the points r, r + k, ...,
# r + (n - 1)k, where k is the total size divided by n and r is a random
# start in [0, k). Used by `sys_pps()`, and by `sys()` with every size equal
# to 1.
#
# @param size A numeric vector of sizes, all greater than 0.
# @param n The sample size.
# @return A list with `hits` (the number of times each unit is selected),
#   the sampling interval `k`, the random start `r`, and `total_size`.
sys_pps_select <- function(size, n) {
  cumulative_size <- cumsum(size)
  total_size <- cumulative_size[length(size)]

  # Sampling interval and random start
  k <- total_size / n
  r <- stats::runif(1, 0, k)

  # The unit whose interval of the cumulative size contains each point
  points <- r + k * (0:(n - 1))
  selected <- findInterval(points, c(0, cumulative_size))

  list(
    hits = tabulate(selected, nbins = length(size)),
    k = k,
    r = r,
    total_size = total_size
  )
}
