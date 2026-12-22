#' Select a systematic PPS sample
#'
#' Draws a systematic sample of size n. Each unit's probability of selection is proportional to its size measure.
#'
#' @param frame The input data frame for the function to work on.
#'
#' @param n The sample size, the parameter expects an integer of length 1.  The function will check if n is less than or equal to the number of rows in the input frame.
#'
#' @param mos The measure of size, the parameter expects a character string to indicate the variable to be use as the measure of size.  The variable must exists on the frame and be a non-missing numeric variable with all values greater than 0.
#'
#' @param outall Output all records or selected records.  If outall is TRUE, then all records are return and the following variables are created: SelectionIndicator, SamplingWeight, NumberHits, and ExpectedHits.  If outall is FALSE, then the selected records are return and the following variables are created:  SamplingWeight, NumberHits, ExpectedHits.
#'
#' @param curstrat A character variable that specifies the current strata, only used as an assertion for the n == N test.
#'
#' @return Returns an object of the same class as `frame` (`data.frame`, `tibble`, or `data.table`) that contains the weight, selection probability, number of hits, etc plus all original variables.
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

  cumulativeSize <- cumsum(out[[mos]])
  totalSize <- cumulativeSize[N]

  # Create the sampling intervals
  k <- totalSize / n

  # Draw a random number
  r <- stats::runif(1, 0, k)

  selectedSizePoints <- r + k * (0:(n - 1))
  sizeIntervals <- c(0, cumulativeSize)
  selectedVector <- findInterval(selectedSizePoints, sizeIntervals)

  # Number of times each unit was hit, and the sampling-related columns
  expectedHits <- n * (out[[mos]] / totalSize)
  numberHits <- tabulate(selectedVector, nbins = N)
  selected <- numberHits > 0

  out$SelectionIndicator <- selected
  out$SamplingWeight <- ifelse(selected, expectedHits^-1, NA_real_)
  out$NumberHits <- numberHits
  out$ExpectedHits <- expectedHits

  if (!outall) {
    out <- out[selected, , drop = FALSE]
    out$SelectionIndicator <- NULL
  }

  # Output to screen
  Sampling_Output(n, N, k = k, r = r, curstrat = curstrat)

  restore_class(out, frame)
}
