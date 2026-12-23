# A frame that already has a column named `n` (and another extra column)
# must give the same sample as the frame without it
county_2023_slim_n <- as.data.frame(county_2023)[c(
  "GEOID",
  "Region",
  "Pop_Tot"
)]
county_2023_slim_n$n <- 50
county_2023_slim_n$ExpHits_man <- stats::ave(
  county_2023_slim_n$Pop_Tot,
  county_2023_slim_n$Region,
  FUN = \(x) 10 * x / sum(x)
)
sampsizes <- unique(county_2023_slim_n["Region"])
sampsizes$sample_size <- 10

for (method in c("chromy_pps", "srs", "sys_pps", "sys")) {
  test_that(paste("n on frame does not cause issue -", method), {
    mos <- if (method %in% c("chromy_pps", "sys_pps")) "Pop_Tot" else NULL
    sample_with <- function(frame) {
      set.seed(12345)
      suppressMessages(select_sample(
        frame,
        method,
        n = sampsizes,
        strata = "Region",
        mos = mos,
        outall = TRUE
      ))
    }
    samp1 <- sample_with(county_2023_slim_n)
    samp2 <- sample_with(county_2023_slim_n[names(county_2023_slim_n) != "n"])
    expect_equal(samp1[names(samp1) != "n"], samp2)
  })
}

test_that("select_sample requires a measure of size greater than 0", {
  frame <- data.frame(id = 1:4, mos = c(3, 0, 4, 2))
  expect_snapshot(
    select_sample(frame, "sys_pps", n = 2, mos = "mos"),
    error = TRUE
  )
  expect_snapshot(
    select_sample(frame, "chromy_pps", n = 2, mos = "mos"),
    error = TRUE
  )
})

test_that("select_sample gives clear errors for an invalid mos", {
  frame <- data.frame(id = 1:4, mos = c(3, 1, 4, 2), txt = letters[1:4])
  quiet <- function(...) suppressMessages(select_sample(...))

  expect_snapshot(quiet(frame, "srs", n = 2, mos = "mos"), error = TRUE)
  expect_snapshot(quiet(frame, "sys_pps", n = 2), error = TRUE)
  expect_snapshot(
    quiet(frame, "sys_pps", n = 2, mos = c("mos", "id")),
    error = TRUE
  )
  expect_snapshot(quiet(frame, "sys_pps", n = 2, mos = 1), error = TRUE)
  expect_snapshot(quiet(frame, "sys_pps", n = 2, mos = "nope"), error = TRUE)
  expect_snapshot(quiet(frame, "sys_pps", n = 2, mos = "txt"), error = TRUE)
  expect_snapshot(
    quiet(
      transform(frame, mos = c(3, NA, 4, 2)),
      "sys_pps",
      n = 2,
      mos = "mos"
    ),
    error = TRUE
  )
  expect_snapshot(
    quiet(
      transform(frame, mos = c(3, -1, 4, 2)),
      "chromy_pps",
      n = 2,
      mos = "mos"
    ),
    error = TRUE
  )
})

test_that("select_sample errors name select_sample() as the call", {
  frame <- data.frame(id = 1:4, mos = c(3, 0, 4, 2))
  expect_snapshot(
    select_sample(frame, "sys_pps", n = 2, mos = "mos"),
    error = TRUE
  )
})

test_that("select_sample gives clear errors for invalid arguments", {
  frame <- data.frame(id = 1:4, reg = c("A", "A", "B", "B"))
  sizes <- data.frame(reg = c("A", "B"), sample_size = c(1, 1))
  quiet <- function(...) suppressMessages(select_sample(...))

  # frame
  expect_snapshot(quiet(as.list(frame), "srs", n = 2), error = TRUE)
  expect_snapshot(quiet(frame[0, ], "srs", n = 2), error = TRUE)

  # method: must be one of the documented values, in lower case
  expect_snapshot(quiet(frame, "pps", n = 2), error = TRUE)
  expect_snapshot(quiet(frame, "SRS", n = 2), error = TRUE)
  expect_snapshot(quiet(frame, 1, n = 2), error = TRUE)

  # n without strata
  expect_snapshot(quiet(frame, "srs", n = 2.5), error = TRUE)
  expect_snapshot(quiet(frame, "srs", n = 0), error = TRUE)
  expect_snapshot(quiet(frame, "srs", n = NA), error = TRUE)

  # strata and the sample size table
  expect_snapshot(quiet(frame, "srs", n = sizes, strata = 1), error = TRUE)
  expect_snapshot(
    quiet(frame, "srs", n = sizes, strata = "region"),
    error = TRUE
  )
  expect_snapshot(quiet(frame, "srs", n = 2, strata = "reg"), error = TRUE)
  expect_snapshot(
    quiet(frame, "srs", n = sizes["reg"], strata = "reg"),
    error = TRUE
  )
  expect_snapshot(
    quiet(
      frame,
      "srs",
      n = transform(sizes, sample_size = c(1, NA)),
      strata = "reg"
    ),
    error = TRUE
  )
  expect_snapshot(
    quiet(
      frame,
      "srs",
      n = transform(sizes, sample_size = c(1, 1.5)),
      strata = "reg"
    ),
    error = TRUE
  )
  expect_snapshot(
    quiet(frame, "srs", n = sizes[c(1, 1, 2), ], strata = "reg"),
    error = TRUE
  )

  # outall
  expect_snapshot(quiet(frame, "srs", n = 2, outall = NA), error = TRUE)
  expect_snapshot(
    quiet(frame, "srs", n = 2, outall = c(TRUE, FALSE)),
    error = TRUE
  )
  expect_snapshot(quiet(frame, "srs", n = 2, outall = "yes"), error = TRUE)

  # sort_vars and sort_method
  expect_snapshot(
    quiet(frame, "sys_eq", n = 2, sort_vars = 1, sort_method = "nest"),
    error = TRUE
  )
  expect_snapshot(
    quiet(frame, "sys_eq", n = 2, sort_vars = "nope", sort_method = "nest"),
    error = TRUE
  )
  expect_snapshot(
    quiet(
      frame,
      "sys_eq",
      n = sizes,
      strata = "reg",
      sort_vars = "reg",
      sort_method = "nest"
    ),
    error = TRUE
  )
  expect_snapshot(
    quiet(frame, "srs", n = 2, sort_vars = "id", sort_method = "nest"),
    error = TRUE
  )
  expect_snapshot(
    quiet(frame, "sys_eq", n = 2, sort_vars = "id", sort_method = "Serpentine"),
    error = TRUE
  )
  expect_snapshot(
    quiet(frame, "sys_eq", n = 2, sort_method = "nest"),
    error = TRUE
  )
  expect_snapshot(quiet(frame, "sys_eq", n = 2, sort_vars = "id"), error = TRUE)
})

test_that("select_sample checks n against the number of units before sampling", {
  frame <- data.frame(id = 1:5, reg = c("A", "A", "B", "B", "C"), mos = 1:5)
  quiet <- function(...) suppressMessages(select_sample(...))

  # Unstratified
  expect_snapshot(quiet(frame, "srs", n = 6), error = TRUE)
  expect_snapshot(quiet(frame, "sys_pps", n = 6, mos = "mos"), error = TRUE)

  # Stratified: every stratum that is too small is listed
  sizes <- data.frame(reg = c("A", "B", "C"), sample_size = c(1, 3, 2))
  expect_snapshot(
    quiet(frame, "sys_eq", n = sizes, strata = "reg"),
    error = TRUE
  )

  # chromy_pps can select a unit more than once, so n may exceed N
  set.seed(1)
  expect_no_error(quiet(frame, "chromy_pps", n = 6, mos = "mos"))
  expect_no_error(quiet(
    frame,
    "chromy_pps",
    n = sizes,
    strata = "reg",
    mos = "mos"
  ))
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
  expect_snapshot(quiet(frame, "sys", n = 5, mos = "mos"), error = TRUE)
  expect_snapshot(quiet(frame, "seq_pps", n = 5), error = TRUE)
  expect_snapshot(quiet(frame, "pps", n = 5), error = TRUE)
})

test_that("select_sample reports mistakes in how arguments go together first", {
  frame <- data.frame(
    id = 1:4,
    reg = c("A", "A", "B", "B"),
    mos = c(3, 1, 4, 2)
  )
  bad_sizes <- data.frame(reg = c("A", "B"))
  quiet <- function(...) suppressMessages(select_sample(...))

  # mos with SRS is reported before the problem with the sample size table
  expect_snapshot(
    quiet(frame, "srs", n = bad_sizes, strata = "reg", mos = "mos"),
    error = TRUE
  )
  # sort_vars with SRS is reported before the missing sort variable
  expect_snapshot(
    quiet(frame, "srs", n = 2, sort_vars = "nope", sort_method = "nest"),
    error = TRUE
  )
  # sort_method without sort_vars is reported before n
  expect_snapshot(
    quiet(frame, "sys_eq", n = -1, sort_method = "nest"),
    error = TRUE
  )
})

test_that("select_sample lists the strata that do not match", {
  frame <- data.frame(id = 1:4, reg = c("A", "A", "B", "B"))
  quiet <- function(...) suppressMessages(select_sample(...))

  expect_snapshot(
    quiet(
      frame,
      "srs",
      n = data.frame(reg = c("A", "C"), sample_size = 1),
      strata = "reg"
    ),
    error = TRUE
  )
  expect_snapshot(
    quiet(
      transform(frame, reg = factor(reg)),
      "srs",
      n = data.frame(reg = c("A", "B"), sample_size = 1),
      strata = "reg"
    ),
    error = TRUE
  )
})
