test_that("srs selects every row with probability n / N", {
  skip_on_cran()
  set.seed(8675309)
  N <- 12
  n <- 5
  frame <- data.frame(id = seq_len(N))
  hits <- sim_hits(
    \() as.numeric(srs(frame, n, outall = TRUE)$SelectionIndicator),
    reps = 1000
  )
  expect_true(all(colSums(hits) == n))
  expect_hits_near(hits, rep(n / N, N))
})

test_that("srs never selects a row more than once", {
  skip_on_cran()
  set.seed(8675309)
  frame <- data.frame(id = 1:12)
  samples <- replicate(
    200,
    suppressMessages(srs(frame, 5))$id,
    simplify = FALSE
  )
  expect_true(all(lengths(samples) == 5))
  expect_true(all(vapply(samples, anyDuplicated, integer(1)) == 0))
})

test_that("srs selects all rows when n equals N", {
  set.seed(8675309)
  frame <- data.frame(id = 1:7)
  samp <- suppressMessages(srs(frame, 7))
  expect_setequal(samp$id, 1:7)
})

test_that("sampling functions give clear errors that name the function called", {
  frame <- data.frame(id = 1:4, mos = c(3, 1, 4, 2))
  call_of <- function(expr) rlang::call_name(conditionCall(expect_error(expr)))

  expect_error(
    srs(as.list(frame), 2),
    "frame must be a data frame, data.table, or tibble"
  )
  expect_error(sys(frame[0, ], 2), "must have at least one row")
  expect_error(
    srs(frame, 5),
    "no larger than the number of units on the frame \\(4\\)"
  )
  expect_error(sys(frame, 2.5), "`n` must be a single whole number")
  expect_error(
    chromy_pps(frame, NA, mos = "mos"),
    "`n` must be a single whole number"
  )
  expect_error(
    chromy_pps(frame, -1, mos = "mos"),
    "at least 1.*Element 1 is not >= 1"
  )
  expect_error(chromy_pps(frame, 0, mos = "mos"), "at least 1")
  expect_error(srs(frame, 0), "at least 1")
  expect_error(
    sys_pps(frame, 2, mos = "mos", outall = NA),
    "`outall` must be either TRUE or FALSE"
  )

  expect_equal(call_of(srs(frame, 5)), "srs")
  expect_equal(call_of(sys(frame, 5)), "sys")
  expect_equal(call_of(sys_pps(frame, 5, mos = "mos")), "sys_pps")
  expect_equal(
    call_of(chromy_pps(frame, 2, mos = "mos", outall = "yes")),
    "chromy_pps"
  )
})
