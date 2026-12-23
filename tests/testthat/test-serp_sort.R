test_that("serp_sort gives clear errors for invalid inputs", {
  d <- data.frame(a = c(2, 1, 2, 1), b = c(1, 2, 3, 4))

  expect_snapshot(serp_sort(d), error = TRUE)
  expect_snapshot(serp_sort(d, 1), error = TRUE)
  expect_snapshot(serp_sort(d, "a", "nope"), error = TRUE)
  expect_snapshot(serp_sort(as.list(d), "a"), error = TRUE)
  expect_snapshot(serp_sort(d, "a", naorder = NA), error = TRUE)
  expect_snapshot(serp_sort(d, "a", sortID = "yes"), error = TRUE)
})

test_that("serp_sort errors clearly if a sort group column already exists", {
  d <- data.frame(a = c(2, 1, 2, 1), b = c(1, 2, 3, 4), sortSerp1 = 0)
  expect_snapshot(serp_sort(d, "a", "b"), error = TRUE)
})
