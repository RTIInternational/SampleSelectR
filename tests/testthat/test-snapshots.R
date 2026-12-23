# Fixed-seed snapshot tests: record the exact units each method selects, the
# weights and hits, and the messages printed, so a change that alters the
# sample drawn for a given seed fails here.
#
# If a change is meant to alter samples (e.g., a bug fix in a selection
# method), review the differences with testthat::snapshot_review(), accept
# them with testthat::snapshot_accept(), and note the change in NEWS.md.
#
# The frame uses only numeric and factor sort variables, since the order of
# character values depends on the locale. Results are printed as plain
# data.frames so changes in tibble printing do not affect the snapshots.

snap_frame <- data.frame(
  id = 1:30,
  region = factor(rep(c("East", "North", "West"), times = c(12, 10, 8))),
  type = factor(rep(c("Public", "Private", "Other"), length.out = 30)),
  size = c(
    3,
    1,
    NA,
    2,
    5,
    4,
    1,
    2,
    3,
    NA,
    5,
    4,
    2,
    1,
    3,
    4,
    5,
    2,
    1,
    3,
    4,
    2,
    5,
    1,
    3,
    2,
    4,
    5,
    1,
    3
  ),
  mos = c(
    120,
    3,
    8,
    15,
    2,
    40,
    6,
    9,
    1,
    22,
    5,
    70,
    11,
    4,
    9,
    300,
    7,
    2,
    13,
    6,
    25,
    3,
    18,
    5,
    60,
    8,
    2,
    14,
    30,
    4
  )
)

# Round the random start and sampling interval in the printed messages to 10
# significant digits. R prints them to 15, where the last digit can differ
# across platforms (e.g., Apple silicon) from floating-point rounding.
snap_round <- function(lines) {
  pattern <- "^(.*(Random start \\(r\\)|Sampling interval \\(k\\)): )(.*)$"
  hit <- grepl(pattern, lines)
  value <- as.numeric(sub(pattern, "\\3", lines[hit]))
  lines[hit] <- paste0(sub(pattern, "\\1", lines[hit]), signif(value, 10))
  lines
}

# Columns to show: the identifiers and the sampling columns that exist
snap_show <- function(x) {
  x <- as.data.frame(x)
  keep <- c(
    "region",
    "id",
    "SelectionIndicator",
    "SelectionProbability",
    "SamplingWeight",
    "NumberHits",
    "ExpectedHits"
  )
  print(x[intersect(keep, names(x))], row.names = FALSE)
}

test_that("srs() selects the same units for a fixed seed", {
  expect_snapshot(transform = snap_round, {
    set.seed(20261222)
    snap_show(srs(snap_frame, n = 5))
    snap_show(srs(snap_frame, n = 5, outall = TRUE))
  })
})

test_that("sys() selects the same units for a fixed seed", {
  expect_snapshot(transform = snap_round, {
    set.seed(20261222)
    snap_show(sys(snap_frame, n = 6))
    snap_show(sys(snap_frame, n = 7, outall = TRUE))
  })
})

test_that("sys_pps() selects the same units for a fixed seed", {
  expect_snapshot(transform = snap_round, {
    set.seed(20261222)
    # Unit 16 has expected hits above 1, so it can be hit more than once
    snap_show(sys_pps(snap_frame, n = 6, mos = "mos"))
    snap_show(sys_pps(snap_frame, n = 4, mos = "mos", outall = TRUE))
  })
})

test_that("chromy_pps() selects the same units for a fixed seed", {
  expect_snapshot(transform = snap_round, {
    set.seed(20261222)
    # Some expected hits above 1 (minimum replacement, Table 1)
    snap_show(chromy_pps(snap_frame, n = 6, mos = "mos"))
    # All expected hits below 1 (nonreplacement, Table 2)
    snap_show(chromy_pps(
      snap_frame[-c(1, 16), ],
      n = 4,
      mos = "mos",
      outall = TRUE
    ))
  })
})

test_that("select_sample() selects the same units for a fixed seed", {
  n_region <- data.frame(
    region = factor(c("East", "North", "West")),
    sample_size = c(4L, 3L, 2L)
  )
  expect_snapshot(transform = snap_round, {
    set.seed(20261222)
    snap_show(select_sample(snap_frame, "srs", n = n_region, strata = "region"))
    snap_show(select_sample(
      snap_frame,
      "sys_eq",
      n = n_region,
      strata = "region",
      sort_vars = c("type", "size"),
      sort_method = "nest"
    ))
    snap_show(select_sample(
      snap_frame,
      "sys_pps",
      n = n_region,
      strata = "region",
      mos = "mos",
      sort_vars = c("type", "size"),
      sort_method = "serpentine"
    ))
    snap_show(select_sample(
      snap_frame,
      "chromy_pps",
      n = n_region,
      strata = "region",
      mos = "mos",
      sort_vars = "size",
      sort_method = "serpentine"
    ))
    snap_show(select_sample(snap_frame, "sys_eq", n = 8, outall = TRUE))
  })
})

test_that("serp_sort() gives the same order", {
  expect_snapshot(transform = snap_round, {
    print(
      serp_sort(snap_frame, "region", "type", "size")[c(
        "id",
        "region",
        "type",
        "size"
      )],
      row.names = FALSE
    )
    print(
      serp_sort(snap_frame, "type", "size", naorder = FALSE, sortID = TRUE),
      row.names = FALSE
    )
  })
})

test_that("identify_setaside_certainty() sets aside the same units", {
  n_region <- data.frame(
    region = factor(c("East", "North", "West")),
    sample_size = c(4L, 3L, 2L)
  )
  expect_snapshot(transform = snap_round, {
    setaside <- identify_setaside_certainty(
      snap_frame,
      n = n_region,
      mos = "mos",
      strata = "region"
    )
    print(
      setaside$frame[c(
        "id",
        "region",
        "mos",
        "Certainty",
        "CertaintyMOS",
        "CertaintyStratum"
      )],
      row.names = FALSE
    )
    print(setaside$n, row.names = FALSE)
    set.seed(20261222)
    snap_show(select_sample(
      setaside$frame,
      "sys_pps",
      n = setaside$n,
      strata = "CertaintyStratum",
      mos = "CertaintyMOS"
    ))
  })
})
