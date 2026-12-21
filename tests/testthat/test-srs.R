test_that("srs selects every row with probability n / N", {
  skip_on_cran()
  set.seed(8675309)
  N <- 12
  n <- 5
  frame <- data.frame(id = seq_len(N))
  hits <- sim_hits(
    function() as.numeric(srs(frame, n, outall = TRUE)$SelectionIndicator),
    reps = 1000
  )
  expect_true(all(colSums(hits) == n))
  expect_hits_near(hits, rep(n / N, N))
})

test_that("srs never selects a row more than once", {
  skip_on_cran()
  set.seed(8675309)
  frame <- data.frame(id = 1:12)
  samples <- replicate(200, suppressMessages(srs(frame, 5))$id, simplify = FALSE)
  expect_true(all(lengths(samples) == 5))
  expect_true(all(vapply(samples, anyDuplicated, integer(1)) == 0))
})

test_that("srs selects all rows when n equals N", {
  set.seed(8675309)
  frame <- data.frame(id = 1:7)
  samp <- suppressMessages(srs(frame, 7))
  expect_setequal(samp$id, 1:7)
})
