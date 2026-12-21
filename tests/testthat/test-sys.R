# Repeatedly draw a systematic sample from a frame of N rows and record which
# rows were selected and the realized sample sizes
sys_sim <- function(N, n, reps) {
  frame <- data.frame(id = seq_len(N))
  hits <- integer(N)
  sizes <- integer(reps)
  for (i in seq_len(reps)) {
    ids <- suppressMessages(sys(frame, n))$id
    hits[ids] <- hits[ids] + 1L
    sizes[i] <- length(ids)
  }
  list(rate = hits / reps, sizes = sizes)
}

test_that("sys can select every row, integer interval (#15)", {
  skip_on_cran()
  set.seed(8675309)
  res <- sys_sim(N = 10, n = 2, reps = 1000)
  expect_true(all(res$rate > 0))
  expect_true(all(res$sizes == 2))
  # each row should be hit about n / N of the time
  expect_true(all(abs(res$rate - 2 / 10) < 0.06))
})

test_that("sys can select every row, fractional interval (#15)", {
  skip_on_cran()
  set.seed(8675309)
  res <- sys_sim(N = 10, n = 3, reps = 1000)
  expect_true(all(res$rate > 0))
  expect_true(all(res$sizes == 3))
  expect_true(all(abs(res$rate - 3 / 10) < 0.06))
})

test_that("sys selects all rows when n equals N", {
  set.seed(8675309)
  frame <- data.frame(id = 1:7)
  samp <- suppressMessages(sys(frame, 7))
  expect_equal(samp$id, 1:7)
})
