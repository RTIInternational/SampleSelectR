sys_pps_hits <- function(frame, n, reps) {
  sim_hits(
    function() sys_pps(frame, n, mos = "mos", outall = TRUE)$NumberHits,
    reps = reps
  )
}

test_that("sys_pps hits match expected hits, all expected hits below 1", {
  skip_on_cran()
  set.seed(8675309)
  frame <- data.frame(id = 1:8, mos = c(3, 1, 2, 5, 4, 1, 2, 6))
  n <- 3
  expected <- n * frame$mos / sum(frame$mos)
  hits <- sys_pps_hits(frame, n, reps = 1000)
  expect_true(all(colSums(hits) == n))
  expect_hits_in_range(hits, expected)
  expect_hits_near(hits, expected)
})

test_that("sys_pps hits match expected hits, some expected hits above 1", {
  skip_on_cran()
  set.seed(8675309)
  frame <- data.frame(id = 1:8, mos = c(30, 1, 2, 3, 4, 5, 6, 9))
  n <- 3
  expected <- n * frame$mos / sum(frame$mos)
  hits <- sys_pps_hits(frame, n, reps = 1000)
  expect_true(all(colSums(hits) == n))
  expect_hits_in_range(hits, expected)
  expect_hits_near(hits, expected)
  # a unit with expected hits of at least 1 is always selected
  expect_true(all(hits[1, ] >= 1))
})

test_that("sys_pps requires a measure of size greater than 0", {
  frame <- data.frame(id = 1:4, mos = c(3, 0, 4, 2))
  expect_error(sys_pps(frame, 2, mos = "mos"), "greater than 0")
})
