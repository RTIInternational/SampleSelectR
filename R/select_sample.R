#' Sample selection function
#'
#' Selects a random sample using a specified method and sample size. Selection
#' can also optionally be stratified and/or include a measure of size (mos) if a
#' PPS method is used.
#'
#' @param frame A data frame, data.table, or tibble from which to draw the
#'   sample. No default.
#'
#' @param method The desired sampling method. Valid options are "srs", "sys_eq",
#'   "sys_pps", and "chromy_pps". "sys" is also accepted as another name for
#'   "sys_eq", and "seq_pps" (sequential PPS) for "chromy_pps". No default.
#'
#' @param n The sample size to draw from the frame. If strata is NULL, must be a
#'   positive integer. If strata is not NULL, must be a data.frame, tibble, or
#'   data.table with columns for each stratification variable as the same type
#'   and variable names as the frame plus a column with the sample size
#'   (\code{sample_size}) which is a positive integer. No default.
#'
#' @param outall A logical value indicating whether to return the entire frame
#'   with a selection indicator or just the sample. Default is FALSE.
#'
#' @param strata A vector of characters with variable names of strata. Default
#'   is NULL.
#'
#' @param mos A character string defining the variable name on the frame for the
#'   measure of size. If not NULL, must have method = c("sys_pps",
#'   "chromy_pps"), and the variable must be numeric, non-missing, and greater
#'   than 0. If NULL, must have method = c("srs", "sys_eq"). Default is NULL.
#'
#' @param sort_vars A vector of characters indicating the variables that should
#'   be used to sort the frame. If not NULL, cannot have method = "srs". Default
#'   is NULL.
#'
#' @param sort_method A character string defining the method to implicitly sort
#'   the frame. Valid options are "serpentine" and "nest". Must coincide with
#'   sort_var; i.e., both must be NULL or both must be not NULL. Default is
#'   NULL.
#'
#' @return An object of the same class as `frame` (`data.frame`, `tibble`, or
#'   `data.table`) containing the entire frame with a selection indicator or
#'   just the sample, dependent on the value of outall. If strata is not NULL,
#'   the strata variables are the first columns. Selection probability and
#'   sampling weight are also included. May include various summary messages to
#'   the console when applicable for certain sampling methods.
#'
#' @examples
#'
#' # SRS of 100 US counties, using geographic region as strata
#' # n is a data frame containing the strata values and corresponding desired
#' # sample size
#' # Sample size column must be titled 'sample_size'
#'
#' n_df_srs <- data.frame(
#'   Region = as.factor(c("Northeast", "Midwest", "South", "West")),
#'   sample_size = c(25, 25, 25, 25)
#' )
#'
#' county_2023 |>
#'   select_sample(method = "srs", n = n_df_srs, strata = "Region")
#'
#'
#' # Systematic sample of 250 US universities. Each unit has an equal
#' # probability of being selected
#' # Includes a nested sort of enrollment total within sector
#' # Returns all obs from original data frame with a selection indicator column
#'
#' sample_sys_eq <- ipeds |>
#'   select_sample(
#'     method = "sys_eq", n = 250, outall = TRUE,
#'     sort_vars = c("SECTOR", "ENRTOT"), sort_method = "nest"
#'   )
#'
#' # For samples taken with outall = TRUE, the sample size can be verified by
#' # summing the SelectionIndicator column.
#'
#' sample_sys_eq
#' sum(sample_sys_eq$SelectionIndicator)
#'
#'
#' # Systematic PPS sample of 250 US universities. Each unit's probability of
#' # selection is proportional to its size measure.
#' # Using enrollment total as MOS
#' # Includes a nested sort of enrollment total within sector
#'
#' sample_sys_pps <- ipeds |>
#'   select_sample(
#'     method = "sys_pps", n = 250, mos = "ENRTOT",
#'     sort_vars = c("SECTOR", "ENRTOT"), sort_method = "nest"
#'   )
#'
#' # For pps samples, it is possible for a single sampling unit to be selected
#' # multiple times due to a large mos value. This is especially true as
#' # desired sample size increases. The result is the final sample may not meet
#' # the desired sample size. To verify the pps sample, the NumberHits column
#' # can be summed and should total to the desired sample size.
#'
#' sample_sys_pps
#' sum(sample_sys_pps$NumberHits)
#'
#'
#' # Sequential aka Chromy's method PPS sample of 500 PUMAs, using geographic
#' # region as strata
#' # Includes a serpentine sort of geographic division then state
#' # Using population total as MOS, each unit's probability of selection is
#' # proportional to its size measure.
#' # Note that there may be a discrepancy between the desired and final sample
#' # sizes. The final sample size can be verified by totaling NumberHits.
#'
#' n_df_chr <- data.frame(
#'   Region = as.factor(c("Northeast", "Midwest", "South", "West")),
#'   sample_size = c(125, 125, 125, 125)
#' )
#'
#' puma_2023 |>
#'   select_sample(
#'     method = "chromy_pps", n = n_df_chr, strata = "Region", mos = "Pop_Tot",
#'     sort_vars = c("Division", "State"), sort_method = "serpentine"
#'   )
#'
#' @export

select_sample <- function(
  frame,
  method,
  n,
  outall = FALSE,
  strata = NULL,
  mos = NULL,
  sort_vars = NULL,
  sort_method = NULL
) {
  #### Begin Assertion Checks ####

  # Checks run in two stages, so that the most basic mistake is reported
  # first: (1) each argument on its own and which arguments go together,
  # then (2) the arguments against the contents of the frame.

  #### Stage 1: each argument, and which arguments go together ####

  checkmate::assert_data_frame(frame, min.rows = 1, min.cols = 1)

  stop_if_invalid(
    checkmate::check_choice(
      method,
      c("srs", "sys_eq", "sys", "sys_pps", "chromy_pps", "seq_pps")
    ),
    "The sampling method must be one of 'srs', 'sys_eq' (or 'sys'), 'sys_pps', or 'chromy_pps' (or 'seq_pps')."
  )
  # Use one name for each method from here on
  method <- switch(method, sys = "sys_eq", seq_pps = "chromy_pps", method)

  stop_if_invalid(
    checkmate::check_flag(outall),
    "outall must be either TRUE or FALSE."
  )

  # mos is used by the PPS methods only
  if (!is.null(mos) && !(method %in% c("sys_pps", "chromy_pps"))) {
    rlang::abort(
      "Since mos is not NULL, sampling method must be either 'sys_pps' or 'chromy_pps'."
    )
  }
  if (is.null(mos) && !(method %in% c("srs", "sys_eq"))) {
    rlang::abort(
      "Since mos is NULL, sampling method must be either 'srs' or 'sys_eq'."
    )
  }

  # sort_vars and sort_method go together, and SRS does not sort
  if (!is.null(sort_vars) && method == "srs") {
    rlang::abort(
      "Since sort_vars is not NULL, sampling method cannot be 'srs'; i.e., sampling method must be either 'sys_eq', 'sys_pps', or 'chromy_pps'."
    )
  }
  if (!is.null(sort_method)) {
    stop_if_invalid(
      checkmate::check_choice(sort_method, c("serpentine", "nest")),
      "The sorting method must be one of 'serpentine' or 'nest'."
    )
    if (is.null(sort_vars)) {
      rlang::abort(
        "Since sort_method is not NULL, sort_vars must also not be NULL."
      )
    }
  } else if (!is.null(sort_vars)) {
    rlang::abort("Since sort_method is NULL, sort_vars must also be NULL.")
  }

  #### Stage 2: the arguments against the frame ####

  if (is.null(strata)) {
    stop_if_invalid(
      checkmate::check_int(n, lower = 1),
      "Since strata is NULL, n must be a positive integer of length 1."
    )
  } else {
    check_strata_vars(strata, frame)
    check_n_table(n, strata)

    # Check that there is a 1:1 correspondence between the distinct strata on frame and the values on the sample size table
    strata_frame <- unique(as_plain_df(frame)[strata])
    strata_n <- unique(as_plain_df(n)[strata])

    class_frame <- lapply(strata_frame, class) |> unlist()
    class_n <- lapply(strata_n, class) |> unlist()

    if (!all(class_frame == class_n)) {
      diffc <- names(class_frame)[which(class_frame != class_n)]
      rlang::abort(c(
        "Each strata variable must be the same type on the frame and on the sample size table, n.",
        stats::setNames(
          sprintf(
            "%s is %s on the frame but %s in n",
            diffc,
            class_frame[diffc],
            class_n[diffc]
          ),
          rep("x", length(diffc))
        )
      ))
    }

    key_frame <- strata_key(strata_frame, strata)
    key_n <- strata_key(strata_n, strata)
    strata_not_n <- strata_frame[!key_frame %in% key_n, , drop = FALSE]
    strata_not_frame <- strata_n[!key_n %in% key_frame, , drop = FALSE]

    if (nrow(strata_not_frame) > 0 || nrow(strata_not_n) > 0) {
      make_mismatch_text <- function(dat) {
        paste(strata_text(dat), collapse = "; ")
      }

      mismatches <- c()
      if (nrow(strata_not_n) > 0) {
        mismatches <- c(
          mismatches,
          x = paste0(
            "On the frame but not in n: ",
            make_mismatch_text(strata_not_n)
          )
        )
      }
      if (nrow(strata_not_frame) > 0) {
        mismatches <- c(
          mismatches,
          x = paste0(
            "In n but not on the frame: ",
            make_mismatch_text(strata_not_frame)
          )
        )
      }
      rlang::abort(c(
        "The strata on the frame and on the sample size table, n, must match exactly.",
        mismatches
      ))
    }
  }

  if (!is.null(mos)) {
    check_string_mos(mos, frame)
  }

  if (!is.null(sort_vars)) {
    stop_if_invalid(
      checkmate::check_character(sort_vars, min.len = 1, any.missing = FALSE),
      "Since sort_vars is not NULL, it must be a vector of character strings of variable names from the sampling frame."
    )
    stop_if_invalid(
      checkmate::check_names(names(frame), must.include = sort_vars),
      "Since sort_vars is not NULL, all sorting variables must be present on the sampling frame."
    )
    if (!is.null(strata)) {
      stop_if_invalid(
        checkmate::check_disjunct(sort_vars, strata),
        "Since sort_vars is not NULL, it must not overlap with the strata variables."
      )
    }
  }

  # Check that n is no larger than the number of units on the frame (overall
  # or in each stratum), except for chromy_pps, which can select a unit more
  # than once
  if (method != "chromy_pps") {
    if (is.null(strata)) {
      if (n > nrow(frame)) {
        rlang::abort(sprintf(
          "The sample size (n = %d) is larger than the number of units on the frame (%d). With method '%s', n cannot exceed the number of units.",
          n,
          nrow(frame),
          method
        ))
      }
    } else {
      frame_df <- as.data.frame(frame)
      N_h <- stats::aggregate(
        list(N_h = rep(1L, nrow(frame_df))),
        frame_df[strata],
        FUN = sum
      )
      n_vs_N <- merge(
        as.data.frame(n)[c(strata, "sample_size")],
        N_h,
        by = strata
      )
      too_big <- n_vs_N[n_vs_N$sample_size > n_vs_N$N_h, , drop = FALSE]
      if (nrow(too_big) > 0) {
        stratum_txt <- do.call(
          paste,
          c(lapply(strata, \(v) paste0(v, "=", too_big[[v]])), sep = ", ")
        )
        rlang::abort(c(
          sprintf(
            "The sample size is larger than the number of units on the frame in %d %s. With method '%s', n cannot exceed the number of units in a stratum.",
            nrow(too_big),
            ifelse(nrow(too_big) == 1, "stratum", "strata"),
            method
          ),
          stats::setNames(
            sprintf(
              "%s: n = %d, but only %d %s",
              stratum_txt,
              too_big$sample_size,
              too_big$N_h,
              ifelse(too_big$N_h == 1, "unit", "units")
            ),
            rep("x", nrow(too_big))
          )
        ))
      }
    }
  }

  if (is.null(sort_vars) && method != "srs") {
    message(
      "No sorting variables are provided so frame is assumed to be already sorted for systematic sampling."
    )
  }

  #### End Assertion Checks ####

  frame_df <- as_plain_df(frame)

  # Split the frame into strata, in the order each stratum first appears on
  # the frame. Each stratum's frame leaves out the strata variables, which are
  # added back at the front of the output.
  if (is.null(strata)) {
    strata_rows <- list(seq_len(nrow(frame_df)))
    sample_sizes <- n
    labels <- list(NULL)
    sample_vars <- names(frame_df)
  } else {
    n_df <- as_plain_df(n)
    frame_key <- strata_key(frame_df, strata)
    first_rows <- which(!duplicated(frame_key))
    strata_rows <- split(
      seq_len(nrow(frame_df)),
      factor(frame_key, levels = frame_key[first_rows])
    )
    n_rows <- match(frame_key[first_rows], strata_key(n_df, strata))
    sample_sizes <- n_df$sample_size[n_rows]
    labels <- as.list(strata_text(
      n_df[n_rows, strata, drop = FALSE],
      sep = " = "
    ))
    sample_vars <- setdiff(names(frame_df), strata)
  }

  sampler <- switch(
    method,
    srs = \(f, n, curstrat) srs(f, n, outall = outall, curstrat = curstrat),
    sys_eq = \(f, n, curstrat) sys(f, n, curstrat = curstrat, outall = outall),
    sys_pps = \(f, n, curstrat) {
      sys_pps(f, n, mos = mos, outall = outall, curstrat = curstrat)
    },
    chromy_pps = \(f, n, curstrat) {
      chromy_pps(f, n, mos = mos, outall = outall, curstrat = curstrat)
    }
  )

  samples <- Map(
    function(rows, n_h, curstrat) {
      stratum_frame <- frame_df[rows, sample_vars, drop = FALSE]

      # Sort, if necessary. "nest" sorts with method = "radix", which puts NA
      # values last and sorts character values in C-locale order
      if (identical(sort_method, "serpentine")) {
        stratum_frame <- serp_sort(stratum_frame, sort_vars)
      } else if (identical(sort_method, "nest")) {
        sort_order <- do.call(
          order,
          c(unname(as.list(stratum_frame[sort_vars])), method = "radix")
        )
        stratum_frame <- stratum_frame[sort_order, , drop = FALSE]
      }

      stratum_sample <- sampler(stratum_frame, n_h, curstrat)

      if (is.null(strata)) {
        stratum_sample
      } else {
        cbind(
          frame_df[rep(rows[1], nrow(stratum_sample)), strata, drop = FALSE],
          stratum_sample
        )
      }
    },
    strata_rows,
    sample_sizes,
    labels
  )

  restore_class(do.call(rbind, unname(samples)), frame)
}
