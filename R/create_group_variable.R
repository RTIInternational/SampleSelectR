#' Create grouping variable
#'
#' Given a data frame and a vector of variables, creates a new variable that assigns a unique ID to each group of rows that have the same values
#' for the given variables. The function will return the data frame with the new id variable added.
#'
#' @param .data A data frame. No default.
#'
#' @param groupvars A vector of character variables which are the names of the columns to sort on. No default.
#'
#' @param groupid ID grouping variable name. No default.
#'
#' @param call The call to name in the error; defaults to the calling function
#'   (e.g., `serp_sort()`), since this function is internal.
#'
#' @return A copy of the input data with the addition of the grouping ID
#'   variable. Groups are numbered 1, 2, ... in the order they first appear in
#'   the data, and missing values form their own group.
#'
#' @noRd

create_group_variable <- function(.data, groupvars, groupid, call = rlang::caller_env()) {
  stop_if_invalid(
    checkmate::check_names(colnames(.data), disjunct.from = groupid),
    paste0(
      "The data already has a column named '", groupid,
      "', which is needed for sorting. Rename or remove that column first."
    ),
    call = call
  )

  # Code each variable by exact value (match() treats NA as its own value),
  # then number each combination of codes in order of first appearance
  codes <- lapply(groupvars, function(v) {
    x <- .data[[v]]
    match(x, unique(x))
  })
  key <- do.call(paste, c(codes, sep = "\r"))
  .data[[groupid]] <- match(key, unique(key))

  .data
}
