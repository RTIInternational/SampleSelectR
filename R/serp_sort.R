#' Serpentine sort function
#'
#' Sorts the rows in a given data frame in a hierarchical fashion given a list
#' of variables (...)
#'
#' @param .data A data frame. No default.
#'
#' @param ... Variables to sort by - must be listed as character variables. No
#'   default.
#'
#' @param naorder Logical value for whether to put NA values at the end of the
#'   sorted data frame. Default value is TRUE and treats NA values as the
#'   largest values when sorting. A value of FALSE treats NA Values as the
#'   smallest values when sorting.
#'
#' @param sortID Logical value that indicates whether the sort group information
#'   used to implement the sorting should be added to .data. By default, sort
#'   group is FALSE which means the sort group information is not added to
#'   .data. When TRUE, and there are k variables to sort by, a set of k-1 sort
#'   group variables with names sortSerpj (j=1 to k-1) are added to .data.
#'
#' @return A copy of .data that is hierarchically sorted and, if specified,
#'   includes the sort group variables created for sorting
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
  checkmate::assert_names(
    colnames(.data),
    must.include = vars,
    .var.name = "colnames(.data)"
  )

  j <- length(vars)

  # The sort group columns (sortSerp1, ..., sortSerpj) must not already exist
  for (groupid in paste0("sortSerp", seq_len(j))) {
    stop_if_invalid(
      checkmate::check_names(colnames(.data), disjunct.from = groupid),
      paste0(
        "The data already has a column named '",
        groupid,
        "', which is needed for sorting. Rename or remove that column first."
      )
    )
  }

  df <- as_plain_df(.data)

  # Work on the sort variables only, building up a row order (perm) and
  # subsetting the frame once at the end. groups[[i]] numbers the groups
  # formed by the first i variables, in order of first appearance.

  # Sort by the first variable, then number its groups
  perm <- order(df[[vars[1]]], na.last = naorder)
  groups <- list(serp_group_id(0L, df[[vars[1]]][perm]))

  # Sort each later variable within the groups formed by the variables before
  # it: ascending in odd-numbered groups and descending in even-numbered
  # groups, which gives the serpentine pattern
  for (i in seq_len(j)[-1]) {
    prev_group <- groups[[i - 1]]
    v <- df[[vars[i]]][perm]
    descending <- prev_group %% 2 == 0

    # xtfrm() gives numeric keys that sort as v does (ties included), so
    # negating them sorts descending
    key <- as.numeric(xtfrm(v))
    is_na <- is.na(key)
    key[is_na] <- 0
    key[descending] <- -key[descending]

    # NA values sort as largest when naorder is TRUE, so they go last when
    # ascending and first when descending; the reverse when naorder is FALSE
    na_rank <- ifelse(is_na, ifelse(naorder != descending, 1L, -1L), 0L)

    # Stable sort, so ties keep their current order within each group
    o <- order(prev_group, na_rank, key, method = "radix")
    perm <- perm[o]
    groups <- lapply(groups, `[`, o)
    groups[[i]] <- serp_group_id(groups[[i - 1]], v[o])
  }

  sorted <- df[perm, , drop = FALSE]

  # Add the sort group variables if asked for
  if (sortID) {
    sorted[paste0("sortSerp", seq_len(j))] <- groups
  }

  restore_class(sorted, .data)
}

# Number the groups formed by an existing group id and a new variable, in
# order of first appearance (NA is its own group)
serp_group_id <- function(prev_group, v) {
  code <- match(v, unique(v))
  combined <- prev_group * (max(code) + 1) + code
  match(combined, unique(combined))
}
