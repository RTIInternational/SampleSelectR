test_that("chromy sample size is correct", {
  set.seed(8675309)
  N <- 10000L
  n <- floor(N * .2)
  mos <- rlnorm(N, meanlog = 0, sdlog = 2)
  exphits <- n * mos / sum(mos)
  hits <- chromy_inner(exphits)
  expect_equal(sum(hits), sum(exphits), expected.label = "n")
})

test_that("chromy sample size is nonnegative", {
  set.seed(8675309)
  N <- 10000L
  n <- floor(N * .2)
  mos <- rlnorm(N, meanlog = 0, sdlog = 2)
  exphits <- n * mos / sum(mos)
  hits <- chromy_inner(exphits)
  expect_gte(min(hits), 0)
})


test_that("chromy hits within correct range", {
  set.seed(8675309)
  N <- 10000L
  n <- floor(N * .2)
  mos <- rlnorm(N, meanlog = 0, sdlog = 2)
  exphits <- n * mos / sum(mos)
  hits <- chromy_inner(exphits)
  expect(
    all(hits >= floor(exphits) & hits <= (floor(exphits) + 1)),
    "Number of hits is outside of floor(exphits) and floor(exphits)+1"
  )
})

test_that("chromy always gets sample size of 1 when hits .5/.5", {
  expect(
    all(replicate(1000, sum(chromy_inner(c(.5, .5)))) == 1),
    "Did not get a sample size of 1 when expected hits was .5/.5"
  )
})

test_that("chromy hits within correct range for PNR case", {
  expect(
    all(replicate(1000, chromy_inner(mtcars$wt / sum(mtcars$wt))) %in% c(0, 1)),
    "Number of hits for PNR is not exactly 0 or 1"
  )
})

chromy_pps_hits <- function(frame, n, reps) {
  sim_hits(
    \() chromy_pps(frame, n, mos = "mos", outall = TRUE)$NumberHits,
    reps = reps
  )
}

test_that("chromy_pps hits match expected hits, PNR case", {
  skip_on_cran()
  set.seed(8675309)
  frame <- data.frame(id = 1:8, mos = c(3, 1, 2, 5, 4, 1, 2, 6))
  n <- 3
  expected <- n * frame$mos / sum(frame$mos)
  hits <- chromy_pps_hits(frame, n, reps = 1000)
  expect_true(all(colSums(hits) == n))
  expect_hits_in_range(hits, expected)
  expect_hits_near(hits, expected)
})

test_that("chromy_pps hits match expected hits, PMR case", {
  skip_on_cran()
  set.seed(8675309)
  frame <- data.frame(id = 1:8, mos = c(30, 1, 2, 3, 4, 5, 6, 9))
  n <- 3
  expected <- n * frame$mos / sum(frame$mos)
  hits <- chromy_pps_hits(frame, n, reps = 1000)
  expect_true(all(colSums(hits) == n))
  expect_hits_in_range(hits, expected)
  expect_hits_near(hits, expected)
})

test_that("chromy_pps requires a measure of size greater than 0", {
  frame <- data.frame(id = 1:4, mos = c(3, 0, 4, 2))
  expect_error(chromy_pps(frame, 2, mos = "mos"), "greater than 0")
})

test_that("chromy_inner reports a non-whole exphits sum clearly", {
  expect_error(
    chromy_inner(c(0.5, 0.4, 1)),
    "must add up to a whole number.*1.9"
  )
  expect_error(chromy_inner(c(-0.5, 1.5, 1)), "not >= 0")
})

test_that("chromy_inner failures are reported as internal errors", {
  expect_error(
    chromy_inner(c(0.5, 0.4, 1)),
    "internal error.*SampleSelectR.*report"
  )
})
