# Helpers for stochastic tests of the sampling methods.

# Call `draw()` `reps` times and return a matrix of hits with one row per frame
# row and one column per draw. `draw()` must return a numeric vector of hits
# (number of times each frame row was selected) in frame order.
sim_hits <- function(draw, reps) {
  replicate(reps, suppressMessages(draw()))
}

# Check that the average number of hits for each frame row is close to its
# expected value. Every method selects a row either floor(e) or ceiling(e)
# times, so the variance per draw is at most 0.25 and the tolerance below is
# at least 4 standard errors for every row.
expect_hits_near <- function(hits, expected) {
  tol <- 4 * sqrt(0.25 / ncol(hits))
  expect_lt(max(abs(rowMeans(hits) - expected)), tol)
}

# Check that every draw selects each row floor(expected) or ceiling(expected)
# times
expect_hits_in_range <- function(hits, expected) {
  expect_all_true(c(hits >= floor(expected) & hits <= ceiling(expected)))
}
