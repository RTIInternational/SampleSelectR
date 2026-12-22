test_that("n on frame does not cause issue - chromy_pps", {
  county_2023_slim_n <- county_2023 |>
    tidytable::select(GEOID, Region, Pop_Tot) |>
    tidytable::mutate(
      n = 50,
      ExpHits_man = 10 * Pop_Tot / sum(Pop_Tot),
      .by = "Region"
    )

  sampsizes <- county_2023_slim_n |>
    tidytable::distinct(Region) |>
    tidytable::mutate(sample_size = 10)

  set.seed(12345)
  samp1 <- county_2023_slim_n |>
    select_sample(
      "chromy_pps",
      n = sampsizes,
      strata = "Region",
      mos = "Pop_Tot",
      outall = TRUE
    )
  set.seed(12345)
  samp2 <- county_2023_slim_n |>
    tidytable::select(-n) |>
    select_sample(
      "chromy_pps",
      n = sampsizes,
      strata = "Region",
      mos = "Pop_Tot",
      outall = TRUE
    )
  expect_equal(
    samp1 |> tidytable::select(-n),
    samp2
  )
})

test_that("n on frame does not cause issue - srs", {
  county_2023_slim_n <- county_2023 |>
    tidytable::select(GEOID, Region, Pop_Tot) |>
    tidytable::mutate(
      n = 50,
      ExpHits_man = 10 * Pop_Tot / sum(Pop_Tot),
      .by = "Region"
    )

  sampsizes <- county_2023_slim_n |>
    tidytable::distinct(Region) |>
    tidytable::mutate(sample_size = 10)

  set.seed(12345)
  samp1 <- county_2023_slim_n |>
    select_sample(
      "srs",
      n = sampsizes,
      strata = "Region",
      outall = TRUE
    )
  set.seed(12345)
  samp2 <- county_2023_slim_n |>
    tidytable::select(-n) |>
    select_sample(
      "srs",
      n = sampsizes,
      strata = "Region",
      outall = TRUE
    )
  expect_equal(
    samp1 |> tidytable::select(-n),
    samp2
  )
})

test_that("n on frame does not cause issue - sys_pps", {
  county_2023_slim_n <- county_2023 |>
    tidytable::select(GEOID, Region, Pop_Tot) |>
    tidytable::mutate(
      n = 50,
      ExpHits_man = 10 * Pop_Tot / sum(Pop_Tot),
      .by = "Region"
    )

  sampsizes <- county_2023_slim_n |>
    tidytable::distinct(Region) |>
    tidytable::mutate(sample_size = 10)

  set.seed(12345)
  samp1 <- county_2023_slim_n |>
    select_sample(
      "sys_pps",
      n = sampsizes,
      strata = "Region",
      mos = "Pop_Tot",
      outall = TRUE
    )
  set.seed(12345)
  samp2 <- county_2023_slim_n |>
    tidytable::select(-n) |>
    select_sample(
      "sys_pps",
      n = sampsizes,
      strata = "Region",
      mos = "Pop_Tot",
      outall = TRUE
    )
  expect_equal(
    samp1 |> tidytable::select(-n),
    samp2
  )
})

test_that("n on frame does not cause issue - sys", {
  county_2023_slim_n <- county_2023 |>
    tidytable::select(GEOID, Region, Pop_Tot) |>
    tidytable::mutate(
      n = 50,
      ExpHits_man = 10 * Pop_Tot / sum(Pop_Tot),
      .by = "Region"
    )

  sampsizes <- county_2023_slim_n |>
    tidytable::distinct(Region) |>
    tidytable::mutate(sample_size = 10)

  set.seed(12345)
  samp1 <- county_2023_slim_n |>
    select_sample(
      "sys",
      n = sampsizes,
      strata = "Region",
      outall = TRUE
    )
  set.seed(12345)
  samp2 <- county_2023_slim_n |>
    tidytable::select(-n) |>
    select_sample(
      "sys",
      n = sampsizes,
      strata = "Region",
      outall = TRUE
    )
  expect_equal(
    samp1 |> tidytable::select(-n),
    samp2
  )
})

test_that("select_sample requires a measure of size greater than 0", {
  frame <- data.frame(id = 1:4, mos = c(3, 0, 4, 2))
  expect_error(
    select_sample(frame, "sys_pps", n = 2, mos = "mos"),
    "greater than 0"
  )
  expect_error(
    select_sample(frame, "chromy_pps", n = 2, mos = "mos"),
    "greater than 0"
  )
})

test_that("select_sample gives clear errors for an invalid mos", {
  frame <- data.frame(id = 1:4, mos = c(3, 1, 4, 2), txt = letters[1:4])
  quiet <- function(...) suppressMessages(select_sample(...))

  expect_error(quiet(frame, "srs", n = 2, mos = "mos"), "sampling method must be either 'sys_pps' or 'chromy_pps'")
  expect_error(quiet(frame, "sys_pps", n = 2), "Since mos is NULL")
  expect_error(quiet(frame, "sys_pps", n = 2, mos = c("mos", "id")), "`mos` must be the name of one column")
  expect_error(quiet(frame, "sys_pps", n = 2, mos = 1), "`mos` must be the name of one column")
  expect_error(quiet(frame, "sys_pps", n = 2, mos = "nope"), "no column on the frame named 'nope'")
  expect_error(quiet(frame, "sys_pps", n = 2, mos = "txt"), "must be numeric.*not 'character'")
  expect_error(
    quiet(transform(frame, mos = c(3, NA, 4, 2)), "sys_pps", n = 2, mos = "mos"),
    "must be numeric.*missing values"
  )
  expect_error(
    quiet(transform(frame, mos = c(3, -1, 4, 2)), "chromy_pps", n = 2, mos = "mos"),
    "greater than 0.*Element 2 is not > 0"
  )
})

test_that("select_sample errors name select_sample() as the call", {
  frame <- data.frame(id = 1:4, mos = c(3, 0, 4, 2))
  err <- expect_error(select_sample(frame, "sys_pps", n = 2, mos = "mos"))
  expect_equal(rlang::call_name(conditionCall(err)), "select_sample")
})

test_that("select_sample gives clear errors for invalid arguments", {
  frame <- data.frame(id = 1:4, reg = c("A", "A", "B", "B"))
  sizes <- data.frame(reg = c("A", "B"), sample_size = c(1, 1))
  quiet <- function(...) suppressMessages(select_sample(...))

  # frame
  expect_error(quiet(as.list(frame), "srs", n = 2), "type 'data.frame'")
  expect_error(quiet(frame[0, ], "srs", n = 2), "at least 1 rows")

  # method: must be one of the documented values, in lower case
  expect_error(quiet(frame, "pps", n = 2), "sampling method must be one of")
  expect_error(quiet(frame, "SRS", n = 2), "but is 'SRS'")
  expect_error(quiet(frame, 1, n = 2), "sampling method must be one of")

  # n without strata
  expect_error(quiet(frame, "srs", n = 2.5), "n must be a positive integer of length 1")
  expect_error(quiet(frame, "srs", n = 0), "n must be a positive integer of length 1")
  expect_error(quiet(frame, "srs", n = NA), "n must be a positive integer of length 1")

  # strata and the sample size table
  expect_error(quiet(frame, "srs", n = sizes, strata = 1), "vector of character strings of variable names")
  expect_error(quiet(frame, "srs", n = sizes, strata = "region"), "must be present on the frame.*'region'")
  expect_error(quiet(frame, "srs", n = 2, strata = "reg"), "n must be a data frame")
  expect_error(quiet(frame, "srs", n = sizes["reg"], strata = "reg"), "column named 'sample_size'")
  expect_error(
    quiet(frame, "srs", n = transform(sizes, sample_size = c(1, NA)), strata = "reg"),
    "positive, non-missing integer.*missing values"
  )
  expect_error(
    quiet(frame, "srs", n = transform(sizes, sample_size = c(1, 1.5)), strata = "reg"),
    "positive, non-missing integer"
  )
  expect_error(quiet(frame, "srs", n = sizes[c(1, 1, 2), ], strata = "reg"), "repeated strata values")

  # outall
  expect_error(quiet(frame, "srs", n = 2, outall = NA), "outall must be either TRUE or FALSE")
  expect_error(quiet(frame, "srs", n = 2, outall = c(TRUE, FALSE)), "outall must be either TRUE or FALSE")
  expect_error(quiet(frame, "srs", n = 2, outall = "yes"), "outall must be either TRUE or FALSE")

  # sort_vars and sort_method
  expect_error(
    quiet(frame, "sys_eq", n = 2, sort_vars = 1, sort_method = "nest"),
    "vector of character strings of variable names from the sampling frame"
  )
  expect_error(
    quiet(frame, "sys_eq", n = 2, sort_vars = "nope", sort_method = "nest"),
    "sorting variables must be present.*'nope'"
  )
  expect_error(
    quiet(frame, "sys_eq", n = sizes, strata = "reg", sort_vars = "reg", sort_method = "nest"),
    "must not overlap with the strata variables"
  )
  expect_error(
    quiet(frame, "srs", n = 2, sort_vars = "id", sort_method = "nest"),
    "sampling method cannot be 'srs'"
  )
  expect_error(
    quiet(frame, "sys_eq", n = 2, sort_vars = "id", sort_method = "Serpentine"),
    "sorting method must be one of 'serpentine' or 'nest'"
  )
  expect_error(quiet(frame, "sys_eq", n = 2, sort_method = "nest"), "sort_vars must also not be NULL")
  expect_error(quiet(frame, "sys_eq", n = 2, sort_vars = "id"), "sort_vars must also be NULL")
})

test_that("select_sample checks n against the number of units before sampling", {
  frame <- data.frame(id = 1:5, reg = c("A", "A", "B", "B", "C"), mos = 1:5)
  quiet <- function(...) suppressMessages(select_sample(...))

  # Unstratified
  err <- expect_error(quiet(frame, "srs", n = 6), "n = 6\\) is larger than the number of units on the frame \\(5\\)")
  expect_equal(rlang::call_name(conditionCall(err)), "select_sample")
  expect_error(quiet(frame, "sys_pps", n = 6, mos = "mos"), "With method 'sys_pps'")

  # Stratified: every stratum that is too small is listed
  sizes <- data.frame(reg = c("A", "B", "C"), sample_size = c(1, 3, 2))
  err <- expect_error(
    quiet(frame, "sys_eq", n = sizes, strata = "reg"),
    "in 2 strata.*reg=B: n = 3, but only 2 units.*reg=C: n = 2, but only 1 unit"
  )
  expect_equal(rlang::call_name(conditionCall(err)), "select_sample")

  # chromy_pps can select a unit more than once, so n may exceed N
  set.seed(1)
  expect_no_error(quiet(frame, "chromy_pps", n = 6, mos = "mos"))
  expect_no_error(quiet(frame, "chromy_pps", n = sizes, strata = "reg", mos = "mos"))
})

test_that("select_sample accepts 'sys' and 'seq_pps' as other names for 'sys_eq' and 'chromy_pps'", {
  frame <- data.frame(id = 1:20, mos = 1:20)
  quiet <- function(...) suppressMessages(select_sample(...))

  set.seed(42)
  samp_sys_eq <- quiet(frame, "sys_eq", n = 5)
  set.seed(42)
  samp_sys <- quiet(frame, "sys", n = 5)
  expect_equal(samp_sys, samp_sys_eq)

  set.seed(42)
  samp_chromy <- quiet(frame, "chromy_pps", n = 5, mos = "mos")
  set.seed(42)
  samp_seq <- quiet(frame, "seq_pps", n = 5, mos = "mos")
  expect_equal(samp_seq, samp_chromy)

  # The other names follow the same rules as the main names
  expect_error(quiet(frame, "sys", n = 5, mos = "mos"), "Since mos is not NULL")
  expect_error(quiet(frame, "seq_pps", n = 5), "Since mos is NULL")
  expect_error(quiet(frame, "pps", n = 5), "'sys_eq' \\(or 'sys'\\).*'chromy_pps' \\(or 'seq_pps'\\)")
})

test_that("select_sample reports mistakes in how arguments go together first", {
  frame <- data.frame(id = 1:4, reg = c("A", "A", "B", "B"), mos = c(3, 1, 4, 2))
  bad_sizes <- data.frame(reg = c("A", "B"))
  quiet <- function(...) suppressMessages(select_sample(...))

  # mos with SRS is reported before the problem with the sample size table
  expect_error(quiet(frame, "srs", n = bad_sizes, strata = "reg", mos = "mos"), "Since mos is not NULL")
  # sort_vars with SRS is reported before the missing sort variable
  expect_error(quiet(frame, "srs", n = 2, sort_vars = "nope", sort_method = "nest"), "cannot be 'srs'")
  # sort_method without sort_vars is reported before n
  expect_error(quiet(frame, "sys_eq", n = -1, sort_method = "nest"), "sort_vars must also not be NULL")
})

test_that("select_sample lists the strata that do not match", {
  frame <- data.frame(id = 1:4, reg = c("A", "A", "B", "B"))
  quiet <- function(...) suppressMessages(select_sample(...))

  err <- expect_error(
    quiet(frame, "srs", n = data.frame(reg = c("A", "C"), sample_size = 1), strata = "reg"),
    "must match exactly.*On the frame but not in n: reg=B.*In n but not on the frame: reg=C"
  )
  expect_equal(rlang::call_name(conditionCall(err)), "select_sample")
  expect_error(
    quiet(transform(frame, reg = factor(reg)), "srs", n = data.frame(reg = c("A", "B"), sample_size = 1), strata = "reg"),
    "same type.*reg is factor on the frame but character in n"
  )
})
