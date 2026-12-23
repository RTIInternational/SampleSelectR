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
  expect_all_equal(colSums(hits), n)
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
  expect_all_equal(lengths(samples), 5)
  expect_all_equal(vapply(samples, anyDuplicated, integer(1)), 0)
})

test_that("srs selects all rows when n equals N", {
  set.seed(8675309)
  frame <- data.frame(id = 1:7)
  samp <- suppressMessages(srs(frame, 7))
  expect_setequal(samp$id, 1:7)
})

test_that("sampling functions give clear errors that name the function called", {
  frame <- data.frame(id = 1:4, mos = c(3, 1, 4, 2))
  expect_snapshot(srs(as.list(frame), 2), error = TRUE)
  expect_snapshot(sys(frame[0, ], 2), error = TRUE)
  expect_snapshot(srs(frame, 5), error = TRUE)
  expect_snapshot(sys(frame, 2.5), error = TRUE)
  expect_snapshot(chromy_pps(frame, NA, mos = "mos"), error = TRUE)
  expect_snapshot(chromy_pps(frame, -1, mos = "mos"), error = TRUE)
  expect_snapshot(chromy_pps(frame, 0, mos = "mos"), error = TRUE)
  expect_snapshot(srs(frame, 0), error = TRUE)
  expect_snapshot(sys_pps(frame, 2, mos = "mos", outall = NA), error = TRUE)
  expect_snapshot(sys(frame, 5), error = TRUE)
  expect_snapshot(sys_pps(frame, 5, mos = "mos"), error = TRUE)
  expect_snapshot(
    chromy_pps(frame, 2, mos = "mos", outall = "yes"),
    error = TRUE
  )
})
