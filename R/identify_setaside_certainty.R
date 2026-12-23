#' Identify certainty units to set aside before PPS sampling
#'
#' In probability proportional to size (PPS) sampling, a unit whose measure of
#' size (MOS) is large relative to the rest of its stratum can have an expected
#' number of hits of 1 or more. A common practice is to set these units aside
#' and select them with certainty, then select the rest of the sample from the
#' remaining units. Because removing a unit changes the expected hits of the
#' units left behind, the process is iterative: within each stratum, the
#' expected hits are recomputed among the remaining units with the remaining
#' sample size, any unit at or above `threshold` is set aside, and this repeats
#' until no new units are set aside.
#'
#' Certainty units are placed in a single new stratum, labeled
#' `certainty_label`, so the output can be passed directly to [select_sample()]
#' using `strata_var` as the strata and `mos_var` as the measure of size. In
#' the certainty stratum, every unit has a `mos_var` value of 1 and the sample
#' size equals the number of units, so every certainty unit is selected exactly
#' once with a sampling weight of 1.
#'
#' @param frame A `data.frame`, `tibble`, or `data.table` containing the
#'   sampling frame.
#' @param n The sample size. If `strata` is NULL, a single positive integer. If
#'   `strata` is not NULL, a data frame with one row per stratum, the `strata`
#'   variables, and a column named `sample_size`, as in [select_sample()].
#' @param mos A character string naming the measure of size variable on the
#'   frame. Must be numeric, non-missing, and greater than 0.
#' @param strata A vector of character strings naming the strata variables on
#'   the frame. Default is NULL (no stratification).
#' @param threshold A single positive number. Units with expected hits at or
#'   above `threshold` are set aside as certainty units. Default is 1.
#' @param certainty_label A character string: the value of `strata_var` for
#'   certainty units. Must not match any existing stratum. Default is
#'   `"Certainty"`.
#' @param flag_var,mos_var,strata_var Character strings: the names of the new
#'   columns for the certainty flag, the measure of size to use for sampling,
#'   and the new strata. Must not already be on the frame. Defaults are
#'   `"Certainty"`, `"CertaintyMOS"`, and `"CertaintyStratum"`.
#'
#' @return A list with two elements:
#' \describe{
#'   \item{frame}{The frame, in the same class as the input (`data.frame`,
#'     `tibble`, or `data.table`), with the original columns plus three new
#'     columns (names shown are the defaults):
#'     \describe{
#'       \item{Certainty}{TRUE if the unit is set aside as a certainty unit,
#'         FALSE otherwise.}
#'       \item{CertaintyMOS}{The measure of size to use for sampling: the
#'         original `mos` for non-certainty units and 1 for certainty units.}
#'       \item{CertaintyStratum}{The new stratum: `certainty_label` for
#'         certainty units. For non-certainty units, the original stratum
#'         values (joined with `"_"` if there are several strata variables),
#'         or `"Noncertainty"` if `strata` is NULL. A character variable,
#'         unless every strata variable is a factor: then it is a factor with
#'         `certainty_label` as the first level, followed by the original
#'         levels (one strata variable) or by the combinations of levels on
#'         the frame in level order (several strata variables).}
#'     }}
#'   \item{n}{A sample size table, in the same class as `frame`, with columns
#'     `strata_var` and `sample_size`. Non-certainty strata have their sample
#'     size reduced by the number of certainty units set aside from them, and
#'     the certainty stratum's sample size is the number of certainty units.
#'     Strata with no units left are dropped, and the certainty stratum is
#'     included only if there are certainty units. If the new strata variable is
#'     a factor, this column is a factor with the same levels, and the rows are
#'     in level order.}
#' }
#'
#' @examples
#' # Stratified: set aside large counties in each region
#' sizes <- data.frame(
#'   Region = c("Northeast", "Midwest", "South", "West"),
#'   sample_size = 50
#' )
#' setaside <- identify_setaside_certainty(
#'   county_2023,
#'   n = sizes,
#'   mos = "Pop_Tot",
#'   strata = "Region"
#' )
#' setaside$n
#'
#' # Select the sample using the new strata and measure of size
#' samp <- select_sample(
#'   setaside$frame,
#'   method = "sys_pps",
#'   n = setaside$n,
#'   strata = "CertaintyStratum",
#'   mos = "CertaintyMOS"
#' )
#'
#' @export
identify_setaside_certainty <- function(
  frame,
  n,
  mos,
  strata = NULL,
  threshold = 1,
  certainty_label = "Certainty",
  flag_var = "Certainty",
  mos_var = "CertaintyMOS",
  strata_var = "CertaintyStratum"
) {
  #### Assertion checks ####
  checkmate::assert_data_frame(frame, min.rows = 1)
  check_string_mos(mos, frame)

  stop_if_invalid(
    check_positive_numeric(threshold, len = 1, finite = TRUE),
    "`threshold` must be a single positive number."
  )

  for (arg in c("certainty_label", "flag_var", "mos_var", "strata_var")) {
    stop_if_invalid(
      checkmate::check_string(get(arg), min.chars = 1),
      paste0("`", arg, "` must be a single non-empty character string.")
    )
  }
  new_vars <- c(flag_var, mos_var, strata_var)
  if (anyDuplicated(new_vars)) {
    rlang::abort(
      "`flag_var`, `mos_var`, and `strata_var` must all be different."
    )
  }
  if (any(new_vars %in% names(frame))) {
    rlang::abort(paste0(
      "The frame already has a column named ",
      paste0("'", intersect(new_vars, names(frame)), "'", collapse = ", "),
      ". Rename or remove it, or choose other names with `flag_var`, `mos_var`, or `strata_var`."
    ))
  }

  if (is.null(strata)) {
    stop_if_invalid(
      checkmate::check_int(n, lower = 1),
      "Since strata is NULL, n must be a positive integer of length 1."
    )
    stratum_label <- rep("Noncertainty", nrow(frame))
    n_by_label <- c(Noncertainty = n)
  } else {
    check_strata_vars(strata, frame)
    check_n_table(n, strata)
    ss <- n[["sample_size"]]

    strata_values <- function(dat) {
      as.data.frame(lapply(strata, \(v) as.character(dat[[v]])))
    }
    make_label <- function(vals) do.call(paste, c(vals, sep = "_"))
    frame_vals <- strata_values(frame)
    n_vals <- strata_values(n)
    stratum_label <- make_label(frame_vals)
    n_label <- make_label(n_vals)

    # Different strata can give the same label when values contain "_",
    # e.g. "A_B" + "C" and "A" + "B_C" both give "A_B_C"
    if (
      anyDuplicated(n_label) ||
        nrow(unique(frame_vals)) != length(unique(stratum_label))
    ) {
      rlang::abort(paste0(
        "Joining the strata values with \"_\" gives the same label for different strata. ",
        "Combine the strata into one variable before calling this function."
      ))
    }
    if (!setequal(unique(stratum_label), n_label)) {
      mismatches <- c()
      not_n <- setdiff(unique(stratum_label), n_label)
      not_frame <- setdiff(n_label, stratum_label)
      if (length(not_n) > 0) {
        mismatches <- c(
          mismatches,
          x = paste0(
            "On the frame but not in n: ",
            paste(not_n, collapse = ", ")
          )
        )
      }
      if (length(not_frame) > 0) {
        mismatches <- c(
          mismatches,
          x = paste0(
            "In n but not on the frame: ",
            paste(not_frame, collapse = ", ")
          )
        )
      }
      rlang::abort(c(
        "The strata on the frame and on the sample size table, n, must match exactly.",
        mismatches
      ))
    }
    n_by_label <- stats::setNames(ss, n_label)
  }

  # If every strata variable is a factor, the new strata variable is a factor
  # with the certainty label as its first level, followed by the original
  # levels (one factor), or by the combinations of levels present on the
  # frame in level order (several factors)
  strata_levels <- NULL
  if (
    !is.null(strata) &&
      all(vapply(strata, \(v) is.factor(frame[[v]]), logical(1)))
  ) {
    if (length(strata) == 1) {
      strata_levels <- levels(frame[[strata]])
    } else {
      strata_levels <- levels(interaction(
        as.data.frame(frame)[strata],
        sep = "_",
        lex.order = TRUE,
        drop = TRUE
      ))
    }
  }

  if (certainty_label %in% c(names(n_by_label), strata_levels)) {
    rlang::abort(paste0(
      "A stratum is labeled '",
      certainty_label,
      "', which is the label for certainty units. ",
      "Choose another label with `certainty_label`."
    ))
  }

  #### Iteratively set aside certainty units within each stratum ####
  certainty <- rep(FALSE, nrow(frame))
  n_out <- n_by_label
  for (lab in names(n_by_label)) {
    rows <- which(stratum_label == lab)
    nh <- n_by_label[[lab]]
    if (nh > length(rows)) {
      rlang::abort(paste0(
        "Sample size (",
        nh,
        ") is greater than the number of units (",
        length(rows),
        ") in stratum ",
        lab,
        "."
      ))
    }
    cert_h <- find_certainty(frame[[mos]][rows], nh, threshold, lab)
    certainty[rows] <- cert_h
    n_out[[lab]] <- nh - sum(cert_h)
    if (!is.null(strata)) {
      message("Stratum: ", lab)
    }
    message(
      if (!is.null(strata)) "--",
      "Certainty units set aside: ",
      sum(cert_h),
      "; remaining sample size: ",
      n_out[[lab]]
    )
  }

  #### Build outputs ####
  stratum_out <- ifelse(certainty, certainty_label, stratum_label)
  mos_out <- ifelse(certainty, 1, frame[[mos]])

  # Keep non-certainty strata that still have units, then the certainty stratum
  remaining <- names(n_out)[names(n_out) %in% stratum_out]
  n_tab <- data.frame(
    stratum = remaining,
    sample_size = unname(n_out[remaining])
  )
  if (any(certainty)) {
    n_tab <- rbind(
      n_tab,
      data.frame(stratum = certainty_label, sample_size = sum(certainty))
    )
  }

  # Factor strata: same levels on the frame and the sample size table, with the
  # table sorted in level order (certainty stratum first)
  if (!is.null(strata_levels)) {
    all_levels <- c(certainty_label, strata_levels)
    stratum_out <- factor(stratum_out, levels = all_levels)
    n_tab$stratum <- factor(n_tab$stratum, levels = all_levels)
    n_tab <- n_tab[order(n_tab$stratum), ]
    rownames(n_tab) <- NULL
  }
  names(n_tab)[1] <- strata_var

  frame_out <- as_plain_df(frame)
  frame_out[[flag_var]] <- certainty
  frame_out[[mos_var]] <- mos_out
  frame_out[[strata_var]] <- stratum_out

  # Both outputs have the class of the input frame
  list(frame = restore_class(frame_out, frame), n = restore_class(n_tab, frame))
}

# Iteratively identify certainty units in one stratum
#
# @param mos Numeric vector of measures of size for the units in the stratum.
# @param n Sample size for the stratum.
# @param threshold Expected hits at or above which a unit is a certainty unit.
# @param label Stratum label, used in error messages.
# @param call The call to name in the error; defaults to the calling
#   function, `identify_setaside_certainty()`.
# @return Logical vector, TRUE for certainty units.
find_certainty <- function(
  mos,
  n,
  threshold,
  label,
  call = rlang::caller_env()
) {
  too_many <- function(certainty) {
    rlang::abort(
      paste0(
        "In stratum ",
        label,
        ", ",
        sum(certainty),
        " certainty units were set aside ",
        "but the sample size is ",
        n,
        ". Use a larger `threshold` or sample size."
      ),
      call = call
    )
  }
  certainty <- rep(FALSE, length(mos))
  repeat {
    n_left <- n - sum(certainty)
    if (all(certainty)) {
      break
    }
    if (n_left <= 0) {
      too_many(certainty)
    }
    exphits <- n_left * mos / sum(mos[!certainty])
    new_cert <- !certainty & exphits >= threshold
    if (!any(new_cert)) {
      break
    }
    certainty <- certainty | new_cert
  }
  if (sum(certainty) > n) {
    too_many(certainty)
  }
  certainty
}
