#' Systematic Sampling Without Replacement
#'
#' Draws a systematic sample of size `n` from a data frame. Each unit has an equal probability of being selected.
#'
#' @param frame a `data.frame`, `tibble`, or `data.table` containing the sampling frame. Must have at least one row.
#' @param n Integer. The desired sample size. Must be less than or equal to the number of rows in `frame`.
#' @param curstrat Character or NULL. Optional stratum name for printing messages.
#' @param outall logical indicator for whether full frame is returned or just the sample
#'
#' @return An object of the same class as `frame` (`data.frame`, `tibble`, or `data.table`) with the original columns plus:
#' \describe{
#'   \item{SelectionIndicator}{TRUE if selected, FALSE otherwise. Only included if \code{outall = TRUE}.}
#'   \item{SelectionProbability}{Equal to n / N for all units.}
#'   \item{SamplingWeight}{Equal to N / n for selected units, NA otherwise.}
#' }
#'
#'
#' @references Kalton, G. (1983). *Introduction to Survey Sampling*. SAGE Publications. https://doi.org/10.4135/9781412984683
#' @examples
#'
#' # Sort by Region, Division, and Pop_Tot, then take a sample
#' puma_sorted <- puma_2023[order(puma_2023$Region, puma_2023$Division, puma_2023$Pop_Tot), ]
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

  # Sampling method
  k <- N / n # Sampling interval

  # Random start in [1, k + 1) so that floor() gives each of the first k
  # rows an equal chance of being the starting row
  r <- runif(1, 1, k + 1)

  selectedVector <- floor(r + k * (0:(n - 1))) # Selected row indices

  # Make sure selected indices are within frame range
  selectedVector <- selectedVector[selectedVector <= N]

  # Create variables
  selected <- seq_len(N) %in% selectedVector

  out <- as_plain_df(frame)
  out$SelectionIndicator <- selected
  out$SelectionProbability <- n / N
  out$SamplingWeight <- ifelse(selected, N / n, NA_real_)

  # Output to screen
  Sampling_Output(n, N, k = k, r = r, curstrat = curstrat)

  # Return only the sample or the frame with selection indicator based on value of outall
  if (!outall) {
    out <- out[selected, , drop = FALSE]
    out$SelectionIndicator <- NULL
  }
  restore_class(out, frame)
}
