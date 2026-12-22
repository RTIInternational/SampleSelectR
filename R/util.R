
#' Check if the frame is a valid data structure
#'
#' Ensures that the input frame is a data.frame, data.table, or tibble
#' (data.tables and tibbles both inherit from data.frame).
#'
#' @param frame An object to be validated as a sampling frame.
#' @return Stops execution if validation fails. Invisibly returns TRUE.
#' @noRd
check_frame_type <- function(frame) {
  checkmate::assert_data_frame(frame)
  invisible(TRUE)
}



#' Validate the sample size `n`
#'
#' Performs a set of checks on the sample size, including numeric type, bounds, and optional strata.
#' @param n Desired sample size.
#' @param frame Data frame or data table of the sampling frame.
#' @param curstrat Optional character vector indicating the stratum.
#' @param n_le_N Logical. Should `n` be forced to be less than or equal to `N`?
#' @return Stops execution if validation fails or outputs a message if `n == N`. Invisibly returns TRUE.
#' @noRd
check_n <- function(n, frame, curstrat, n_le_N = FALSE) {
  checkmate::assert_data_frame(frame, min.rows = 1)
  N <- nrow(frame)

  checkmate::assert_int(n, upper = if (n_le_N) N else Inf)
  checkmate::assert_character(curstrat, min.len = 1, null.ok = TRUE)

  # Get a message if it is a  full sample

  if (n == N) {
    msg <- sprintf("You are sampling %d observations from a frame with %d rows", n, N)
    if (!is.null(curstrat)) {
      msg <- paste0(msg, " in stratum ", curstrat)
    }
    message(msg)
  }

  invisible(TRUE)
}

#' Validate the 'outall' argument
#'
#' Checks that the outall argument is a single, non-missing logical value.
#' @param outall A logical value indicating whether to return the full frame or only selected rows.
#' @return Stops execution if validation fails. Invisibly returns TRUE.
#' @noRd
check_outall <- function(outall) {
  checkmate::assert_flag(outall)
  invisible(TRUE)
}

#' Validate the measure of size (MOS) variable
#'
#' Ensures that the MOS variable exists in the frame, is numeric, and contains no missing or non-positive values.
#' @param mos A string giving the column name of the measure of size.
#' @param frame The sampling frame as a data.frame or similar object.
#' @return Stops execution if validation fails. Invisibly returns TRUE.
#' @noRd
check_string_mos <- function(mos, frame) {
  checkmate::assert_string(mos, min.chars = 1)
  checkmate::assert_names(colnames(frame), must.include = mos, .var.name = "colnames(frame)")

  mos_vector <- frame[[mos]]
  checkmate::assert_numeric(mos_vector, any.missing = FALSE, .var.name = paste0("frame$", mos))

  # checkmate's `lower` bound is inclusive, so strict positivity is checked by hand.
  if (any(mos_vector <= 0)) {
    stop(paste0("The vector '", mos, "' must have all positive values (greater than 0)."))
  }

  invisible(TRUE)
}




#' Stop with a plain-language message if a checkmate check failed
#'
#' Pairs a checkmate `check_*()` result with a message written for users.
#' The error leads with `msg` and lists checkmate's description of the
#' problem underneath, e.g.
#'
#' ```
#' Error in `select_sample()`:
#' ! Since strata is NULL, n must be a positive integer of length 1.
#' x Must be of type 'single integerish value', not 'double'.
#' ```
#'
#' @param res Result of a checkmate `check_*()` function: `TRUE`, or a string
#'   describing the problem.
#' @param msg Plain-language statement of what the argument must be.
#' @param call The call to name in the error; defaults to the function that
#'   called `stop_if_invalid()`.
#' @return Stops execution if `res` is not `TRUE`. Invisibly returns TRUE.
#' @noRd
stop_if_invalid <- function(res, msg, call = rlang::caller_env()) {
  if (!isTRUE(res)) {
    rlang::abort(c(msg, x = res), call = call)
  }
  invisible(TRUE)
}

#' Validate the strata variable names
#'
#' Checks that `strata` is a non-empty character vector of columns on the frame.
#' @param strata Character vector of strata variable names.
#' @param frame The sampling frame.
#' @param call The call to name in the error.
#' @return Stops execution if validation fails. Invisibly returns TRUE.
#' @noRd
check_strata_vars <- function(strata, frame, call = rlang::caller_env()) {
  stop_if_invalid(
    checkmate::check_character(strata, min.len = 1, any.missing = FALSE),
    "If strata is not NULL, it must be a vector of character strings of variable names.",
    call = call
  )
  stop_if_invalid(
    checkmate::check_names(names(frame), must.include = strata),
    "If strata is not NULL, all strata variables must be present on the frame.",
    call = call
  )
  invisible(TRUE)
}

#' Validate the stratified sample size table
#'
#' Checks that `n` is a data frame with every strata variable and a
#' `sample_size` column of positive whole numbers, with one row per stratum.
#' Whether its strata match the frame's is left to the caller.
#' @param n The sample size table.
#' @param strata Character vector of strata variable names.
#' @param call The call to name in the error.
#' @return Stops execution if validation fails. Invisibly returns TRUE.
#' @noRd
check_n_table <- function(n, strata, call = rlang::caller_env()) {
  stop_if_invalid(
    checkmate::check_data_frame(n),
    "Since strata is not NULL, n must be a data frame, data.table, or tibble.",
    call = call
  )
  stop_if_invalid(
    checkmate::check_names(names(n), must.include = c(strata, "sample_size")),
    "Since strata is not NULL, the sample size table, n, must have all strata variables and a column named 'sample_size'.",
    call = call
  )
  stop_if_invalid(
    checkmate::check_integerish(n[["sample_size"]], lower = 1, any.missing = FALSE),
    "Since strata is not NULL, each value of sample_size must be a positive, non-missing integer.",
    call = call
  )
  if (anyDuplicated(as.data.frame(n)[strata])) {
    rlang::abort(
      "There are repeated strata values on the sample size table. Must be unique and no repeats.",
      call = call
    )
  }
  invisible(TRUE)
}




#' Output sampling summary to the console
#'
#' Displays sample size, frame size, and optionally the sampling interval and random start.
#'
#' @param n Sample size.
#' @param N Frame size.
#' @param k Optional sampling interval.
#' @param r Optional random start.
#' @param curstrat Optional stratum label.
#' @return Emits the summary as a message, so it can be silenced with
#'  `suppressMessages()`. Invisibly returns NULL
#' @noRd
Sampling_Output <- function(n, N, k = NULL, r = NULL, curstrat = NULL) {
  if (!is.null(curstrat)) {
    prefix <- "--"
    message("Stratum: ", curstrat)
  } else {
    prefix <- ""
  }

  message(prefix, "Frame size: ", N)
  message(prefix, "Sample size: ", n)

  if (!is.null(k)) {
    message(prefix, "Sampling interval (k): ", k)
  }
  if (!is.null(r)) {
    message(prefix, "Random start (r): ", r)
  }

  invisible(NULL)
}
