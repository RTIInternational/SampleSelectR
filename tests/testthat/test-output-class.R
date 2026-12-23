# Every function returns the class it was given: data.frame, tibble,
# data.table, or tidytable

frame_df <- data.frame(id = 1:12, mos = 1:12, reg = rep(c("A", "B"), 6))
sizes <- data.frame(reg = c("A", "B"), sample_size = 2)

run_all <- function(frame) {
  suppressMessages(list(
    srs = srs(frame, 3),
    sys = sys(frame, 3),
    sys_pps = sys_pps(frame, 3, mos = "mos"),
    chromy_pps = chromy_pps(frame, 3, mos = "mos"),
    select_sample = select_sample(frame, "srs", n = sizes, strata = "reg"),
    select_sample_unstratified = select_sample(frame, "sys_eq", n = 3),
    serp_sort = serp_sort(frame, "reg", "id"),
    setaside_frame = identify_setaside_certainty(
      frame,
      n = 2,
      mos = "mos"
    )$frame,
    setaside_n = identify_setaside_certainty(frame, n = 2, mos = "mos")$n
  ))
}

expect_all_class <- function(results, expected) {
  for (nm in names(results)) {
    expect_identical(class(results[[nm]]), expected, label = nm)
  }
}

test_that("a data.frame gives a data.frame", {
  expect_all_class(run_all(frame_df), "data.frame")
})

test_that("a tibble gives a tibble", {
  frame_tbl <- frame_df
  class(frame_tbl) <- c("tbl_df", "tbl", "data.frame")
  expect_all_class(run_all(frame_tbl), c("tbl_df", "tbl", "data.frame"))
})

test_that("the example datasets (tibbles) give tibbles", {
  expect_s3_class(suppressMessages(srs(county_2023, 5)), "tbl_df")
})

test_that("a data.table gives a data.table that still works with :=", {
  skip_if_not_installed("data.table")
  frame_dt <- data.table::as.data.table(frame_df)
  expect_all_class(run_all(frame_dt), c("data.table", "data.frame"))

  samp <- suppressMessages(srs(frame_dt, 3))
  expect_no_warning(data.table::set(samp, j = "flag", value = TRUE))
  expect_true("flag" %in% names(samp))
})

test_that("a tidytable gives a tidytable", {
  skip_if_not_installed("data.table")
  frame_tt <- data.table::as.data.table(frame_df)
  data.table::setattr(
    frame_tt,
    "class",
    c("tidytable", "tbl", "data.table", "data.frame")
  )
  expect_all_class(
    run_all(frame_tt),
    c("tidytable", "tbl", "data.table", "data.frame")
  )
})
