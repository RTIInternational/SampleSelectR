test_that("serp_sort gives clear errors for invalid inputs", {
  d <- data.frame(a = c(2, 1, 2, 1), b = c(1, 2, 3, 4))

  expect_error(serp_sort(d), "at least one variable to sort by")
  expect_error(
    serp_sort(d, 1),
    "at least one variable to sort by.*not 'double'"
  )
  expect_error(serp_sort(d, "a", "nope"), "missing elements \\{'nope'\\}")
  expect_error(serp_sort(as.list(d), "a"), "type 'data.frame'")
  expect_error(serp_sort(d, "a", naorder = NA), "naorder")
  expect_error(serp_sort(d, "a", sortID = "yes"), "sortID")
})

test_that("serp_sort errors clearly if a sort group column already exists", {
  d <- data.frame(a = c(2, 1, 2, 1), b = c(1, 2, 3, 4), sortSerp1 = 0)
  err <- expect_error(
    serp_sort(d, "a", "b"),
    "already has a column named 'sortSerp1'"
  )
  expect_equal(rlang::call_name(conditionCall(err)), "serp_sort")
})
