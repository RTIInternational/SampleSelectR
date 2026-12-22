#' Serpentine sort function
#'
#' Sorts the rows in a given data frame in a hierarchical fashion given a list of variables (...)
#'
#' @param .data A data frame. No default.
#'
#' @param ... Variables to sort by - must be listed as character variables. No default.
#'
#' @param naorder Logical value for whether to put NA values at the end of the sorted data frame. Default value is TRUE and treats
#'                NA values as the largest values when sorting. A value of FALSE treats NA Values as the smallest values when sorting.
#'
#' @param sortID Logical value that indicates whether the sort group information used to implement the sorting should be added to .data.
#'               By default, sort group is FALSE which means the sort group information is not added to .data. When TRUE, and there are
#'               k variables to sort by, a set of k-1 sort group variables with names sortSerpj (j=1 to k-1) are added to .data.
#'
#' @return A copy of .data that is hierarchically sorted and, if specified, includes the sort group variables created for sorting
#'
#' @examples
#' # Sort counties by Region, then Division, in a serpentine pattern
#' county_2023 |>
#'   serp_sort("Region", "Division")
#'
#' # Keep the intermediate sort-group columns (sortSerp1, sortSerp2)
#' county_2023 |>
#'   serp_sort("Region", "Division", sortID = TRUE)
#'
#' @export

serp_sort <- function(.data, ..., naorder = TRUE, sortID = FALSE) {
  checkmate::assert_flag(naorder)
  checkmate::assert_flag(sortID)
  checkmate::assert_data_frame(.data, min.rows = 1, min.cols = 1)

  # Pull variables to sort by from ... and check that each is a column of .data
  vars <- unlist(list(...))
  stop_if_invalid(
    checkmate::check_character(vars, min.len = 1, any.missing = FALSE),
    "Specify at least one variable to sort by, as a character string (e.g., serp_sort(df, \"Region\", \"Division\"))."
  )
  checkmate::assert_names(colnames(.data), must.include = vars, .var.name = "colnames(.data)")

  j <- length(vars)
  group_vars <- paste0("sortSerp", seq_len(j))
  sorted <- as_plain_df(.data)

  # Sort by the first variable, then number its groups (sortSerp1)
  sorted <- sorted[order(sorted[[vars[1]]], na.last = naorder), , drop = FALSE]
  sorted <- create_group_variable(sorted, vars[1], group_vars[1])

  # Sort each later variable within the groups formed by the variables before
  # it: ascending in odd-numbered groups and descending in even-numbered
  # groups, which gives the serpentine pattern
  for (i in seq_len(j)[-1]) {
    prev_group <- sorted[[group_vars[i - 1]]]
    pieces <- lapply(seq_len(max(prev_group)), function(l) {
      piece <- sorted[prev_group == l, , drop = FALSE]
      descending <- l %% 2 == 0
      # NA values sort as largest when naorder is TRUE, so they go last when
      # ascending and first when descending; the reverse when naorder is FALSE
      piece[order(piece[[vars[i]]], decreasing = descending, na.last = naorder != descending), , drop = FALSE]
    })
    sorted <- do.call(rbind, pieces)
    sorted <- create_group_variable(sorted, vars[seq_len(i)], group_vars[i])
  }

  # Keep or drop the sort group variables per sortID
  if (!sortID) {
    sorted[group_vars] <- NULL
  }

  restore_class(sorted, .data)
}
