#' Select a sequential PPS sample
#'
#' Draws a sequential sample of size n.
#' Each unit's probability of selection is proportional to its size measure.
#' This is a minimum replacement method as discussed in Chromy (1979).
#'
#' @param frame The input data frame for the function to work on.
#'
#' @param n The sample size, the parameter expects an integer of length 1.  The
#'   function will check if n is less than or equal to the number of rows in the
#'   input frame.
#'
#' @param mos The measure of size, the parameter expects a character string to
#'   indicate the variable to be used as the measure of size. The variable must
#'   exist on the frame and be a non-missing numeric variable with all values
#'   greater than 0.
#'
#' @param outall Output all records or selected records.  If outall is TRUE,
#'   then all records are returned and the following variables are created:
#'   SelectionIndicator, SamplingWeight, NumberHits, and ExpectedHits.  If
#'   outall is FALSE, then the selected records are returned and the following
#'   variables are created:  SamplingWeight, NumberHits, ExpectedHits.
#'
#' @param curstrat A character variable that specifies the current strata, only
#'   used as an assertion for the n == N test.
#'
#' @aliases seq_pps
#'
#' @examples
#' # PPS sample of counties using population size as MOS
#' # LA county will be selected two or three times based on expected hits
#' # Cook, Harris, and Maricopa will be selected one or two times based on
#' # expected hits
#'
#' counties <- county_2023[c("GEOID", "Name", "Pop_Tot")]
#'
#' samp <- chromy_pps(counties, n = 75, mos = "Pop_Tot")
#' samp[order(samp$ExpectedHits, decreasing = TRUE), ]
#'
#' samp_all <- chromy_pps(counties, n = 75, mos = "Pop_Tot", outall = TRUE)
#' samp_all[order(samp_all$ExpectedHits, decreasing = TRUE), ]
#'
#' @return Returns an object of the same class as `frame` (`data.frame`,
#'   `tibble`, or `data.table`) that contains the weight, expected hits
#'   (selection probability for nonreplacement designs), and number of hits plus
#'   all original variables. Include a SelectionIndicator variable if
#'   outall=TRUE
#'
#' @references Chromy, J. R. (1979). “Sequential Sample Selection Methods.”
#'   In \emph{Proceedings of the Survey Research Methods Section}, 401–406.
#'   Washington, DC: American Statistical Association.
#' \url{http://www.asasrms.org/Proceedings/papers/1979_081.pdf}
#' @export
chromy_pps <- function(frame, n, mos, outall = FALSE, curstrat = NULL) {
  check_frame_type(frame)
  check_n(n, frame, curstrat, n_le_N = FALSE)
  check_outall(outall)
  check_string_mos(mos, frame)

  N <- nrow(frame)
  out <- as_plain_df(frame)
  exphits <- n * out[[mos]] / sum(out[[mos]])

  out$ExpectedHits <- exphits
  out$NumberHits <- chromy_inner(exphits)
  out$SelectionIndicator <- out$NumberHits > 0
  out$SamplingWeight <- weight_if_selected(
    out$SelectionIndicator,
    1 / out$ExpectedHits
  )

  # Output to screen
  Sampling_Output(n, N, curstrat = curstrat)

  if (!outall) {
    out <- keep_selected(out, out$SelectionIndicator)
  }
  restore_class(out, frame)
}

# Select a sequential PPS sample given expected number of hits
#
# @param exphits A vector of non-negative values
#
# @return Returns a vector the same length of exphits with the number of random
#   hits for each unit
# @references Chromy, J. R. (1979). “Sequential Sample Selection Methods.”
#   In \emph{Proceedings of the Survey Research Methods Section}, 401–406.
#   Washington, DC: American Statistical Association.
# \url{http://www.asasrms.org/Proceedings/papers/1979_081.pdf}
chromy_inner <- function(exphits) {
  # exphits is computed by chromy_pps() from validated inputs, so these checks
  # failing means a bug, not a user error
  exphits_ok <- checkmate::check_numeric(
    exphits,
    lower = 0,
    any.missing = FALSE
  )
  if (!isTRUE(exphits_ok)) {
    rlang::abort(
      c(
        "The expected hits (exphits) must be non-negative numbers.",
        x = exphits_ok
      ),
      .internal = TRUE
    )
  }
  # The sum of exphits is the sample size, so it must be a whole number
  if (!checkmate::test_int(sum(exphits))) {
    rlang::abort(
      paste0(
        "The expected hits (exphits) must add up to a whole number, the sample size, ",
        "but they add up to ",
        format(sum(exphits), digits = 10),
        "."
      ),
      .internal = TRUE
    )
  }

  # Randomly move starting point
  N <- length(exphits)
  exphits_og <- exphits
  randstart <- sample(N, 1)
  if (!randstart %in% c(1, N)) {
    reord <- c(seq(randstart, N), seq(1, randstart - 1))
  } else if (randstart == 1) {
    reord <- seq(1, N)
  } else if (randstart == N) {
    reord <- c(N, seq(1, N - 1))
  }
  unreord <- order(reord)
  exphits <- exphits[reord]

  # Set-up vectors of I, F, lower bound of hits, and a uniform random number
  exphitscum <- cumsum(exphits)
  exphitscum[N] <- round(sum(exphits))
  I <- floor(exphitscum)
  F <- exphitscum - I
  hits <- rep(0, N)
  r <- stats::runif(N)

  # See Table 1 and 2 in http://www.asasrms.org/Proceedings/papers/1979_081.pdf
  # Use Table 1 if any exphits > 1 (PMR) - minimum replacement
  # Use Table 2 if all exphits < 1 (PNR) - non replacement

  # The conditional probabilities of Tables 1 and 2, by row (rowsel) and
  # column (colsel):
  #
  #   rowsel                 Table 1 (PMR)                   Table 2 (PNR)
  #                          colsel 1          colsel 2      colsel 1          colsel 2
  #   1: F(i) = 0            0                 0             1                 0
  #   2: F(i) > F(i-1)       (F(i)-F(i-1))/    1             (F(i)-F(i-1))/    0
  #                          (1-F(i-1))                      (1-F(i-1))
  #   3: F(i-1) >= F(i) > 0  0                 F(i)/F(i-1)   1                 F(i)/F(i-1)
  #
  # The loop computes only the entry it needs. A unit is hit when its uniform
  # random number is below that probability. In Table 1 the hits are the new
  # running total (I(i), or I(i) + 1 if hit) minus the prior total; in Table 2
  # they are 1 if hit and 0 otherwise.
  pmr <- any(exphits > 1)

  PriorSum <- 0

  for (idx in seq_len(N)) {
    if (idx == 1L) {
      Fprev <- 0.0
      Iprev <- 0.0
    } else {
      Fprev <- F[idx - 1]
      Iprev <- I[idx - 1]
    }

    Fcur <- F[idx]

    if (PriorSum == Iprev) {
      colsel <- 1
    } else if (PriorSum == (Iprev + 1)) {
      colsel <- 2
    } else {
      rlang::abort(
        "Chromy selection reached an impossible column state (running total of hits does not match the expected bounds).",
        .internal = TRUE
      )
    }

    if (Fcur > Fprev & Fcur > 0) {
      # F(i)>F(i-1)>0
      rowsel <- 2
    } else if (Fprev >= Fcur & Fcur > 0) {
      # F(i-1)>F(i)>0
      rowsel <- 3
    } else if (Fcur == 0) {
      # F(i) = 0
      rowsel <- 1
    } else {
      rlang::abort(
        "Chromy selection reached an impossible row state (fractional parts of cumulative expected hits are inconsistent).",
        .internal = TRUE
      )
    }

    condprob <- if (rowsel == 1) {
      if (colsel == 1 && !pmr) 1 else 0
    } else if (rowsel == 2) {
      if (colsel == 1) {
        (Fcur - Fprev) / (1 - Fprev)
      } else if (pmr) {
        1
      } else {
        0
      }
    } else {
      if (colsel == 2) {
        Fcur / Fprev
      } else if (pmr) {
        0
      } else {
        1
      }
    }

    hit <- r[idx] < condprob
    hits[idx] <- if (pmr) I[idx] + hit - PriorSum else as.numeric(hit)
    PriorSum <- PriorSum + hits[idx]

    if (PriorSum == I[N]) {
      break
    }
  }

  return(hits[unreord])
}
