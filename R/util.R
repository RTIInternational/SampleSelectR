
#' Check if the frame is a valid data structure
#'
#' Ensures that the input frame is a data.frame, data.table, or tibble
#' (data.tables and tibbles both inherit from data.frame).
#'
#' @param frame An object to be validated as a sampling frame.
#' @param call The call to name in the error.
#' @return Stops execution if validation fails. Invisibly returns TRUE.
#' @noRd
check_frame_type <- function(frame, call = rlang::caller_env()) {
  stop_if_invalid(
    checkmate::check_data_frame(frame),
    "The frame must be a data frame, data.table, or tibble.",
    call = call
  )
  invisible(TRUE)
}



#' Validate the sample size `n`
#'
#' Performs a set of checks on the sample size, including numeric type, bounds, and optional strata.
#' @param n Desired sample size.
#' @param frame Data frame or data table of the sampling frame.
#' @param curstrat Optional character vector indicating the stratum.
#' @param n_le_N Logical. Should `n` be forced to be less than or equal to `N`?
#' @param call The call to name in the error.
#' @return Stops execution if validation fails or outputs a message if `n == N`. Invisibly returns TRUE.
#' @noRd
check_n <- function(n, frame, curstrat, n_le_N = FALSE, call = rlang::caller_env()) {
  stop_if_invalid(
    checkmate::check_character(curstrat, min.len = 1, null.ok = TRUE),
    "`curstrat` must be NULL or a character string labeling the stratum.",
    call = call
  )
  in_stratum <- if (is.null(curstrat)) "" else paste0(" in stratum ", paste(curstrat, collapse = ", "))

  stop_if_invalid(
    checkmate::check_data_frame(frame, min.rows = 1),
    paste0("The sampling frame must have at least one row", in_stratum, "."),
    call = call
  )
  N <- nrow(frame)

  if (n_le_N) {
    n_msg <- sprintf(
      "`n` must be a single whole number, at least 1 and no larger than the number of units on the frame%s (%d).",
      in_stratum, N
    )
  } else {
    n_msg <- "`n` must be a single whole number, at least 1."
  }
  stop_if_invalid(
    checkmate::check_int(n, lower = 1, upper = if (n_le_N) N else Inf),
    n_msg,
    call = call
  )

  # Get a message if it is a  full sample

  if (n == N) {
    message(sprintf("You are sampling %d observations from a frame with %d rows", n, N), in_stratum)
  }

  invisible(TRUE)
}

#' Validate the 'outall' argument
#'
#' Checks that the outall argument is a single, non-missing logical value.
#' @param outall A logical value indicating whether to return the full frame or only selected rows.
#' @param call The call to name in the error.
#' @return Stops execution if validation fails. Invisibly returns TRUE.
#' @noRd
check_outall <- function(outall, call = rlang::caller_env()) {
  stop_if_invalid(
    checkmate::check_flag(outall),
    "`outall` must be either TRUE or FALSE.",
    call = call
  )
  invisible(TRUE)
}

#' Validate the measure of size (MOS) variable
#'
#' Ensures that the MOS variable exists in the frame, is numeric, and contains no missing or non-positive values.
#' @param mos A string giving the column name of the measure of size.
#' @param frame The sampling frame as a data.frame or similar object.
#' @param call The call to name in the error.
#' @return Stops execution if validation fails. Invisibly returns TRUE.
#' @noRd
check_string_mos <- function(mos, frame, call = rlang::caller_env()) {
  stop_if_invalid(
    checkmate::check_string(mos, min.chars = 1),
    "`mos` must be the name of one column on the frame, given as a character string.",
    call = call
  )
  stop_if_invalid(
    checkmate::check_names(colnames(frame), must.include = mos),
    paste0("There is no column on the frame named '", mos, "' to use as the measure of size (`mos`)."),
    call = call
  )
  stop_if_invalid(
    check_positive_numeric(frame[[mos]]),
    paste0("The measure of size column '", mos, "' must be numeric, with no missing values, and greater than 0 for every unit."),
    call = call
  )
  invisible(TRUE)
}

#' Check that a value is numeric and strictly positive
#'
#' Like `checkmate::check_numeric()`, which this calls with
#' `any.missing = FALSE`, but also requires every value to be greater than 0.
#' (checkmate's `lower` bound is inclusive, so it cannot express this.)
#' If checkmate adds exclusive bounds (https://github.com/mllg/checkmate/issues/215),
#' this can be replaced with that option.
#' @param x The object to check.
#' @param ... Further arguments to `checkmate::check_numeric()`, e.g. `len`.
#' @return `TRUE` if valid, otherwise a string describing the problem.
#' @noRd
check_positive_numeric <- function(x, ...) {
  res <- checkmate::check_numeric(x, any.missing = FALSE, ...)
  if (isTRUE(res) && any(x <= 0)) {
    res <- sprintf("Element %d is not > 0", which(x <= 0)[1])
  }
  res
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

#' Convert a data frame, tibble, or data.table to a plain data.frame
#'
#' The package works on plain data.frames internally, so base R subsetting
#' behaves the same whatever the user passed in.
#' @param x A data.frame, tibble, or data.table.
#' @return A data.frame with default row names.
#' @noRd
as_plain_df <- function(x) {
  x <- as.data.frame(x)
  rownames(x) <- NULL
  x
}

#' Return a result in the same class as the user's input
#'
#' A data.table (or tidytable) input gives a data.table (or tidytable), a
#' tibble gives a tibble, and anything else gives a plain data.frame. Grouped
#' tibbles come back ungrouped.
#' @param out A plain data.frame.
#' @param template The user's input, whose class to match.
#' @return `out`, with the class of `template`.
#' @noRd
restore_class <- function(out, template) {
  rownames(out) <- NULL
  if (inherits(template, "data.table")) {
    # data.table is in Suggests: a data.table input means it is installed
    out <- data.table::as.data.table(out)
    if (inherits(template, "tidytable")) {
      data.table::setattr(out, "class", c("tidytable", "tbl", "data.table", "data.frame"))
    }
    return(out)
  }
  if (inherits(template, "tbl_df")) {
    return(tibble::as_tibble(out))
  }
  out
}

#' Build one key per row from the strata variables
#'
#' Rows with the same values on every strata variable get the same key. Numbers
#' are written with 17 significant digits so distinct values never share a
#' key, and NA gets its own marker.
#' @param df A data.frame.
#' @param strata Character vector of strata variable names.
#' @return A character vector with one key per row of `df`.
#' @noRd
strata_key <- function(df, strata) {
  parts <- lapply(strata, function(v) {
    x <- df[[v]]
    key <- if (is.double(x)) sprintf("%.17g", x) else as.character(x)
    key[is.na(x)] <- "\001NA"
    key
  })
  do.call(paste, c(parts, sep = "\r"))
}

#' Describe strata as text, one entry per row: "var1=value1, var2=value2"
#' @param df A data.frame of strata values.
#' @param sep Separator between a variable name and its value.
#' @return A character vector with one entry per row of `df`.
#' @noRd
strata_text <- function(df, sep = "=") {
  parts <- lapply(names(df), function(v) paste(v, df[[v]], sep = sep))
  do.call(paste, c(parts, sep = ", "))
}

# Sampling weight for selected units and NA for the rest. Faster than ifelse()
# on large frames. weight is one value or one value per unit.
weight_if_selected <- function(selected, weight) {
  w <- rep(NA_real_, length(selected))
  w[selected] <- if (length(weight) == 1L) weight else weight[selected]
  w
}

# Keep only the selected rows and drop the SelectionIndicator column. Indexing
# by position (which()) is much faster than by a logical vector on large frames.
keep_selected <- function(out, selected) {
  out <- out[which(selected), , drop = FALSE]
  out$SelectionIndicator <- NULL
  out
}
