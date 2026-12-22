#' Sample selection function
#'
#' Selects a random sample using a specified method and sample size. Selection can also optionally be stratified and/or include a measure of
#' size (mos) if a PPS method is used.
#'
#' @param frame A data frame, data.table, or tibble from which to draw the sample. No default.
#'
#' @param method The desired sampling method. Valid options are "srs", "sys_eq", "sys_pps", and "chromy_pps". No default.
#'
#' @param n The sample size to draw from the frame. If strata is NULL, must be a positive integer. If strata is not NULL, must be a
#' data.frame, tibble, or data.table with columns for each stratification variable as the same type and variable names as the frame
#' plus a column with the sample size (\code{sample_size}) which is a positive integer. No default.
#'
#' @param outall A logical value indicating whether to return the entire frame with a selection indicator or just the sample. Default is FALSE.
#'
#' @param strata A vector of characters with variable names of strata. Default is NULL.
#'
#' @param mos A character string defining the variable name on the frame for the measure of size. If not NULL, must have method = c("sys_pps", "chromy_pps"), and the variable must be numeric, non-missing, and greater than 0.
#'            If NULL, must have method=c("srs", "sys"). Default is NULL.
#'
#' @param sort_vars A vector of characters indicating the variables that should be used to sort the frame. If not NULL, cannot have method = "srs".
#'                  Default is NULL.
#'
#' @param sort_method A character string defining the method to implicitly sort the frame. Valid options are "serpentine" and "nest". Must coincide
#'                    with sort_var; i.e., both must be NULL or both must be not NULL. Default is NULL.
#'
#' @return A tidytable object containing the entire frame with a selection indicator or just the sample, dependent on the value of outall.
#' Selection probability and sampling weight are also included. May include various summary messages to the console when applicable for
#' certain sampling methods.
#'
#' @examples
#'
#' # SRS of 100 US counties, using geographic region as strata
#' # n is a data frame containing the strata values and corresponding desired sample size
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
#' # Systematic sample of 250 US universities. Each unit has an equal probability of being selected
#' # Includes a nested sort of enrollment total within sector
#' # Returns all obs from original data frame with a selection indicator column
#'
#' sample_sys_eq <- ipeds |>
#'   select_sample(
#'     method = "sys_eq", n = 250, outall = TRUE,
#'     sort_vars = c("SECTOR", "ENRTOT"), sort_method = "nest"
#'   )
#'
#' # For samples taken with outall = TRUE, the sample size can be verified by summing
#' # the SelectionIndicator column.
#'
#' sample_sys_eq
#' sum(sample_sys_eq$SelectionIndicator)
#'
#'
#' # Systematic PPS sample of 250 US universities. Each unit's probability of selection
#' # is proportional to its size measure.
#' # Using enrollment total as MOS
#' # Includes a nested sort of enrollment total within sector
#'
#' sample_sys_pps <- ipeds |>
#'   select_sample(
#'     method = "sys_pps", n = 250, mos = "ENRTOT",
#'     sort_vars = c("SECTOR", "ENRTOT"), sort_method = "nest"
#'   )
#'
#' # For pps samples, it is possible for a single sampling unit to be selected multiple times
#' # due to a large mos value. This is especially true as desired sample size increases. The
#' # result is the final sample may not meet the desired sample size. To verify the pps sample,
#' # the NumberHits column can be summed and should total to the desired sample size.
#'
#' sample_sys_pps
#' sum(sample_sys_pps$NumberHits)
#'
#'
#' # Sequential aka Chromy's method PPS sample of 500 PUMAs, using geographic region as strata
#' # Includes a serpentine sort of geographic division then state
#' # Using population total as MOS, each unit's probability of selection is proportional to its
#' # size measure.
#' # Note that there may be a discrepancy between the desired and final sample sizes. The final
#' # sample size can be verified by totaling NumberHits.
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

select_sample <- function(frame, method, n, outall = FALSE, strata = NULL, mos = NULL, sort_vars = NULL, sort_method = NULL) {
  #### Begin Assertion Checks ####

  checkmate::assert_data_frame(frame, min.rows = 1, min.cols = 1)

  # Check that method is a valid sampling option
  stop_if_invalid(
    checkmate::check_choice(method, c("srs", "sys_eq", "sys_pps", "chromy_pps", "seq_pps", "sys")),
    "The sampling method must be one of 'srs', 'sys_eq', 'sys_pps', or 'chromy_pps'."
  )

  if (is.null(strata)) {
    stop_if_invalid(
      checkmate::check_int(n, lower = 1),
      "Since strata is NULL, n must be a positive integer of length 1."
    )
  } else {
    check_strata_vars(strata, frame)
    check_n_table(n, strata)

    # Check that there is a 1:1 correspondence between the distinct strata on frame and the values on the sample size table
    get_distinct_str <- function(dat) {
      dat |>
        tidytable::distinct(tidytable::all_of(strata)) |>
        tidytable::select(tidytable::all_of(strata))
    }

    check_frame <- get_distinct_str(frame)
    check_n <- get_distinct_str(n)

    class_frame <- lapply(check_frame, class) |> unlist()
    class_n <- lapply(check_n, class) |> unlist()

    if (!all(class_frame == class_n)) {
      diffc <- names(class_frame)[which(class_frame != class_n)] |>
        paste(collapse = ", ")
      stop(paste0("The class for strata ", diffc, " on the sampling frame and the sample size are not the same."))
    }

    check_notn <- check_frame |>
      tidytable::anti_join(check_n, by = strata)
    check_notframe <- check_n |>
      tidytable::anti_join(check_frame, by = strata)

    if (nrow(check_notframe) > 0 || nrow(check_notn) > 0) {
      make_mismatch_text <- function(dat) {
        dat |>
          tidytable::mutate(row = tidytable::row_number()) |>
          tidytable::pivot_longer(cols = -row) |>
          tidytable::mutate(txt = paste(.data$name, .data$value, sep = "=")) |>
          tidytable::summarise(
            txt = paste(.data$txt, collapse = ", "),
            .by = "row"
          ) |>
          tidytable::summarise(
            txt = paste(.data$txt, collapse = ";")
          ) |>
          tidytable::pull(.data$txt)
      }

      txtframe <- txtn <- NULL
      if (nrow(check_notframe) > 0) {
        txtframe <- make_mismatch_text(check_notframe)
      }
      if (nrow(check_notn) > 0) {
        txtn <- make_mismatch_text(check_notn)
      }

      if (!is.null(txtframe) && !is.null(txtn)) {
        stop(paste("There are strata values on frame but not sample (", txtn, ") and values on sample but not frame (", txtframe, ")."))
      } else if (!is.null(txtframe)) {
        stop(paste("There are strata values on sample but not frame (", txtframe, ")."))
      } else if (!is.null(txtn)) {
        stop(paste("There are strata values on frame but not sample (", txtn, ")."))
      }
    }
  }

  # Check that n is no larger than the number of units on the frame (overall
  # or in each stratum), except for chromy_pps, which can select a unit more
  # than once
  if (!(method %in% c("chromy_pps", "seq_pps"))) {
    if (is.null(strata)) {
      if (n > nrow(frame)) {
        rlang::abort(
          sprintf(
            "The sample size (n = %d) is larger than the number of units on the frame (%d). With method '%s', n cannot exceed the number of units.",
            n, nrow(frame), method
          ),
          call = rlang::current_env()
        )
      }
    } else {
      frame_df <- as.data.frame(frame)
      N_h <- stats::aggregate(
        list(N_h = rep(1L, nrow(frame_df))),
        frame_df[strata],
        FUN = sum
      )
      n_vs_N <- merge(as.data.frame(n)[c(strata, "sample_size")], N_h, by = strata)
      too_big <- n_vs_N[n_vs_N$sample_size > n_vs_N$N_h, , drop = FALSE]
      if (nrow(too_big) > 0) {
        stratum_txt <- do.call(
          paste,
          c(lapply(strata, function(v) paste0(v, "=", too_big[[v]])), sep = ", ")
        )
        rlang::abort(
          c(
            sprintf(
              "The sample size is larger than the number of units on the frame in %d %s. With method '%s', n cannot exceed the number of units in a stratum.",
              nrow(too_big), ifelse(nrow(too_big) == 1, "stratum", "strata"), method
            ),
            stats::setNames(
              sprintf(
                "%s: n = %d, but only %d %s",
                stratum_txt, too_big$sample_size, too_big$N_h, ifelse(too_big$N_h == 1, "unit", "units")
              ),
              rep("x", nrow(too_big))
            )
          ),
          call = rlang::current_env()
        )
      }
    }
  }

  stop_if_invalid(
    checkmate::check_flag(outall),
    "outall must be either TRUE or FALSE."
  )

  if (!is.null(mos)) {
    # Check that method is valid for mos
    if (!(method %in% c("sys_pps", "chromy_pps", "seq_pps"))) {
      stop("Since mos is not NULL, sampling method must be either 'sys_pps' or 'chromy_pps'.")
    }
    check_string_mos(mos, frame)
  } else {
    # If mos is NULL, check that method is valid for no mos
    if (!(method %in% c("srs", "sys_eq", "sys"))) {
      stop("Since mos is NULL, sampling method must be either 'srs' or 'sys_eq'.")
    }
  }


  # Check that sort_vars is a list of character strings that appear as variables on the frame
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
    # Check that sampling method is not srs
    if (method == "srs") {
      stop("Since sort_vars is not NULL, sampling method cannot be 'srs'; i.e., sampling method must be either 'sys_eq', 'sys_pps', or 'chromy_pps'.")
    }
  } else {
    # Check if sampling method is srs. If not, display message stating that no sorting will be done as there are no sorting variables
    if (method != "srs") {
      message("No sorting variables are provided so frame is assumed to be already sorted for systematic sampling.")
    }
  }


  # Check that sort_method is a valid sorting option
  if (!is.null(sort_method)) {
    stop_if_invalid(
      checkmate::check_choice(sort_method, c("serpentine", "nest")),
      "The sorting method must be one of 'serpentine' or 'nest'."
    )
    # Check that sort_vars is not NULL
    if (is.null(sort_vars)) {
      stop("Since sort_method is not NULL, sort_vars must also not be NULL.")
    }
  } else {
    # Check that sort_vars is also NULL
    if (!is.null(sort_vars)) {
      stop("Since sort_method is NULL, sort_vars must also be NULL.")
    }
  }

  #### End Assertion Checks ####

  # Stratified Sampling
  if (is.null(strata)) {
    frame <- frame |>
      tidytable::mutate(.strata = 1)

    nvec <- n

    n <- data.frame(.strata = 1, sample_size = nvec) |>
      tidytable::mutate(strlab = NA)

    strata <- ".strata"
    strataog <- NULL
  } else {
    strataog <- strata
    strnm <- tidytable::map(strata, ~ paste(.x, n[[.x]], sep = " = ")) |>
      unlist() |>
      matrix(nrow = length(strata), byrow = TRUE) |>
      apply(2, paste, collapse = ", ")
    n <- n |>
      tidytable::mutate(strlab = strnm)
  }

  # First, split the frame into multiple strata frames if strata is not NULL
  strata_frames <-
    frame |>
    tidytable::group_by(tidytable::all_of(strata)) |>
    tidytable::nest() |>
    tidytable::full_join(n, by = strata) |>
    tidytable::ungroup()

  # Sort, if necessary
  if (is.null(sort_method)) {
    # do nothing
  } else if (sort_method == "serpentine") {
    strata_frames <- strata_frames |>
      tidytable::mutate(data = tidytable::map(.data$data, ~ serp_sort(.x, sort_vars)))
  } else if (sort_method == "nest") {
    strata_frames <- strata_frames |>
      tidytable::mutate(data = tidytable::map(.data$data, ~ tidytable::arrange(.x, tidytable::pick(tidytable::all_of(sort_vars)))))
  }

  # Finally, pass along to helper sampling function based on method

  inplist <- list(frame = strata_frames$data, n = strata_frames$sample_size, curstrat = strata_frames$strlab)

  if (method == "srs") {
    if (!is.null(strataog)) {
      samptmp <- inplist |>
        tidytable::pmap(.f = function(frame, n, curstrat) srs(frame, n, curstrat, outall = outall))
    } else {
      samptmp <- list(srs(inplist$frame[[1]], inplist$n, outall = outall))
    }
  } else if (method %in% c("sys_eq", "sys")) {
    if (!is.null(strataog)) {
      samptmp <- inplist |>
        tidytable::pmap(.f = function(frame, n, curstrat) sys(frame, n, curstrat, outall = outall))
    } else {
      samptmp <- list(sys(inplist$frame[[1]], inplist$n, outall = outall))
    }
  } else if (method == "sys_pps") {
    if (!is.null(strataog)) {
      samptmp <- inplist |>
        tidytable::pmap(.f = function(frame, n, curstrat) sys_pps(frame, n, curstrat, outall = outall, mos = mos))
    } else {
      samptmp <- list(sys_pps(inplist$frame[[1]], inplist$n, outall = outall, mos = mos))
    }
  } else if (method %in% c("chromy_pps", "seq_pps")) {
    if (!is.null(strataog)) {
      samptmp <- inplist |>
        tidytable::pmap(.f = function(frame, n, curstrat) chromy_pps(frame, n, curstrat, outall = outall, mos = mos))
    } else {
      samptmp <- list(chromy_pps(inplist$frame[[1]], inplist$n, outall = outall, mos = mos))
    }
  }

  sampout <- strata_frames |>
    tidytable::select(tidytable::all_of(strataog)) |>
    tidytable::mutate(sample = samptmp) |>
    data.table() |>
    tidytable::unnest(sample)

  # Return final dataframe
  return(sampout)
}
