#########
# No/invalid allocation method

test_that("allocate fails when no/invalid allocation method is provided", {
  expect_error(
    allocate(),
    regexp = 'argument "allocation" is missing, with no default'
  )
  expect_error(
    allocate(allocation = "random"),
    regexp = "'arg' should be one of .proportional., .power., .neyman., .optimal."
  )
  expect_error(
    allocate(N.h = c(10, 20, 30)),
    regexp = 'argument "allocation" is missing, with no default'
  )
  expect_error(
    allocate(n.h = c(10, 20, 30)),
    regexp = "unused argument \\(n\\.h = c\\(10, 20, 30\\)\\)"
  )
})

#########
# Proportional allocation method
test_that("Proportional - allocate throws error/warning when invalid inputs are provided", {
  expect_error(
    allocate("proportional"),
    regexp = 'argument "N\\.h" is missing, with no default'
  )
  expect_error(
    allocate("proportional", N.h = c(10, 20, 30)),
    regexp = 'The n\\.samp parameter must be specified for allocation=="proportional"'
  )

  expect_error(
    allocate("proportional", N.h = c(10, 20, 30), n.samp = 90),
    regexp = "sum\\(N\\.h\\) is less than n\\.samp"
  )

  expect_error(
    allocate("proportional", N.h = c(10, 20, 30), n.samp = 5),
    regexp = "The requested sample size \\(n\\.samp\\) is too small to satisfy the lower-bound requirements across all strata"
  )
  expect_error(
    allocate("proportional", N.h = numeric(), n.samp = 6),
    regexp = "The N\\.h parameter must be a vector of positive values \\(integers or non-integers\\)"
  )
  expect_error(
    allocate("proportional", N.h = c(0, 10, 20), n.samp = 6),
    regexp = "The N\\.h parameter must be a vector of positive values \\(integers or non-integers\\)"
  )

  expect_error(
    allocate("proportional", N.h = c(-10, 10, 20), n.samp = 6),
    regexp = "The N\\.h parameter must be a vector of positive values \\(integers or non-integers\\)"
  )

  expect_error(
    allocate("proportional", N.h = c(10, 20, 30), n.samp = 0),
    regexp = "The n\\.samp parameter must be a positive integer of length 1"
  )
  expect_error(
    allocate("proportional", N.h = c(10, 20, 30), n.samp = -1),
    regexp = "The n\\.samp parameter must be a positive integer of length 1"
  )
  expect_error(
    allocate("proportional", N.h = c(10, 20, 30), n.samp = c(1, 10)),
    regexp = "The n\\.samp parameter must be a positive integer of length 1"
  )
})


test_that("Proportional - proportions in returned sample match the relative proportions in N.h (when min(n.samp*N.h/sum(N.h)) > lbound and all((n.samp*N.h/sum(N.h)) %% 1 == 0)", {
  # Formula: .n.samp*.N.h/sum(.N.h)
  expect_equal(
    allocate("proportional", N.h = c(2, 4), n.samp = 3, lbound = 1),
    c(1, 2)
  )
  expect_equal(
    allocate("proportional", N.h = c(5, 5), n.samp = 4, lbound = 1),
    c(2, 2)
  )
  expect_equal(
    allocate("proportional", N.h = c(20, 30, 40), n.samp = 9, lbound = 2),
    c(2, 3, 4)
  )
  expect_equal(
    allocate("proportional", N.h = c(25, 50, 100), n.samp = 21, lbound = 3),
    c(3, 6, 12)
  )
})


test_that("Proportional - does sum(rounded_allocations) = n.samp?", {
  expect_equal(
    sum(allocate("proportional", N.h = c(2, 4), n.samp = 3, lbound = 1)),
    3
  )
  expect_equal(
    sum(allocate("proportional", N.h = c(5, 5), n.samp = 4, lbound = 1)),
    4
  )
  expect_equal(
    sum(allocate("proportional", N.h = c(20, 30, 40), n.samp = 9)),
    9
  )
  expect_equal(
    sum(allocate(
      "proportional",
      N.h = c(25, 50, 100),
      n.samp = 21,
      lbound = 3
    )),
    21
  )
  expect_equal(
    sum(allocate("proportional", N.h = c(25, 50, 100), n.samp = 9, lbound = 3)),
    9
  )
})


test_that("Proportional - does min(rounded_allocations) >= lbound?", {
  expect_gte(
    min(allocate("proportional", N.h = c(2, 4), n.samp = 3, lbound = 1)),
    1
  )
  expect_gte(
    min(allocate("proportional", N.h = c(5, 5), n.samp = 4, lbound = 1)),
    1
  )
  expect_gte(
    min(allocate("proportional", N.h = c(20, 30, 40), n.samp = 9)),
    2
  )
  expect_gte(
    min(allocate(
      "proportional",
      N.h = c(25, 50, 100),
      n.samp = 21,
      lbound = 3
    )),
    3
  )
  expect_gte(
    min(allocate("proportional", N.h = c(25, 50, 100), n.samp = 9, lbound = 3)),
    3
  )
})


#########
# Power allocation method

test_that("Power - allocate throws error/warning when invalid inputs are provided", {
  expect_error(
    allocate("power"),
    regexp = 'argument "N\\.h" is missing, with no default'
  )
  expect_error(
    allocate("power", N.h = c(10, 20, 30)),
    regexp = 'The n\\.samp parameter must be specified for allocation=="power".*\n.*The power parameter must be specified for allocation=="power"'
  )
  expect_error(
    allocate("power", N.h = c(10, 20, 30), n.samp = 90),
    regexp = 'The power parameter must be specified for allocation=="power"'
  )
  expect_error(
    allocate("power", N.h = c(10, 20, 30), n.samp = 90, power = -0.5),
    regexp = "The power parameter must be a positive value between 0 and 1, inclusive"
  )
  expect_error(
    allocate("power", N.h = c(10, 20, 30), n.samp = 90, power = 2),
    regexp = "The power parameter must be a positive value between 0 and 1, inclusive"
  )
  expect_error(
    allocate("power", N.h = c(10, 20, 30), n.samp = 90, power = 0.5),
    regexp = "sum\\(N\\.h\\) is less than n\\.samp"
  )
  expect_error(
    allocate("power", N.h = c(10, 20, 30), n.samp = 5, power = 0.5),
    regexp = "The requested sample size \\(n\\.samp\\) is too small to satisfy the lower-bound requirements across all strata."
  )
})

test_that("Power - proportions in returned sample match the unrounded sample", {
  # Formula:
  # N.h.powered <- N.h^power
  # N.powered <- sum(N.h.powered)
  # allocations <- n.samp * N.h.powered / N.powered
  expect_equal(
    allocate("power", power = 0.5, N.h = c(8, 8, 32), n.samp = 20),
    c(5, 5, 10)
  )
  expect_equal(
    allocate("power", power = 0.25, N.h = c(16, 81), n.samp = 10),
    c(4, 6)
  )
  expect_equal(
    allocate("power", power = 1 / 3, N.h = c(8, 27), n.samp = 15),
    c(6, 9)
  )
  expect_equal(
    allocate("power", power = 1 / 2, N.h = c(9, 16, 25), n.samp = 24),
    c(6, 8, 10)
  )
})


test_that("Power - does sum(rounded_allocations) = n.samp?", {
  expect_equal(
    sum(allocate("power", power = 0.5, N.h = c(4, 4, 16), n.samp = 20)),
    20
  )
  expect_equal(
    sum(allocate("power", power = 0.25, N.h = c(16, 81), n.samp = 10)),
    10
  )
  expect_equal(
    sum(allocate("power", power = 1 / 3, N.h = c(8, 27), n.samp = 15)),
    15
  )
  expect_equal(
    sum(allocate("power", power = 1 / 2, N.h = c(9, 16, 25), n.samp = 24)),
    24
  )
  expect_equal(
    sum(allocate(
      "power",
      power = 1 / 2,
      N.h = c(9, 16, 25),
      n.samp = 24,
      lbound = 8
    )),
    24
  )
})


test_that("Power - does min(rounded_allocations) >= lbound?", {
  expect_gte(
    min(allocate("power", power = 0.5, N.h = c(4, 4, 16), n.samp = 20)),
    2
  )
  expect_gte(
    min(allocate("power", power = 0.25, N.h = c(16, 81), n.samp = 10)),
    2
  )
  expect_gte(
    min(allocate("power", power = 1 / 3, N.h = c(8, 27), n.samp = 15)),
    2
  )
  expect_gte(
    min(allocate("power", power = 1 / 2, N.h = c(9, 16, 25), n.samp = 24)),
    2
  )
  expect_gte(
    min(allocate(
      "power",
      power = 1 / 2,
      N.h = c(9, 16, 25),
      n.samp = 24,
      lbound = 8
    )),
    8
  )
})


#########
# Neyman allocation method

test_that("Neyman - allocate throws error/warning when invalid inputs are provided", {
  expect_error(
    allocate("neyman"),
    regexp = 'argument "N\\.h" is missing, with no default'
  )
  expect_error(
    allocate("neyman", N.h = c(10, 20, 30)),
    regexp = 'The n\\.samp parameter must be specified for allocation=="neyman".*\n.*The S\\.h parameter must be specified for allocation=="neyman"'
  )
  expect_error(
    allocate("neyman", N.h = c(10, 20, 30), n.samp = 90),
    regexp = 'The S\\.h parameter must be specified for allocation=="neyman"'
  )
  expect_error(
    allocate("neyman", N.h = c(10, 20, 30), n.samp = 90, S.h = 0.5),
    regexp = "The S\\.h parameter must be a vector of positive values \\(integers or non-integers\\) that are the same length as N\\.h"
  )
  expect_error(
    allocate("neyman", N.h = c(10, 20), n.samp = 90, S.h = c(-0.5, 1.5)),
    regexp = "The S\\.h parameter must be a vector of positive values \\(integers or non-integers\\) that are the same length as N\\.h"
  )
  expect_error(
    allocate("neyman", N.h = c(10, 20, 30), n.samp = 90, S.h = c(0, 1, 2)),
    regexp = "The S\\.h parameter must be a vector of positive values \\(integers or non-integers\\) that are the same length as N\\.h"
  )
  expect_error(
    allocate(
      "neyman",
      N.h = c(10, 20, 30),
      n.samp = 90,
      S.h = c(0.5, 1.5, 2.5)
    ),
    regexp = "sum\\(N\\.h\\) is less than n\\.samp"
  )

  expect_error(
    allocate("neyman", N.h = c(20, 30), n.samp = 3, S.h = c(1, 2)),
    regexp = "The requested sample size \\(n\\.samp\\) is too small to satisfy the lower-bound requirements across all strata"
  )
})

test_that("Neyman - proportions in returned sample match the unrounded sample", {
  # Formula:
  # propNum <- N.h * S.h # Numerator
  # propDen <- sum(propNum) # Denominator
  # allocations <- n.samp * propNum / propDen
  expect_equal(
    allocate("neyman", N.h = c(8, 8, 32), n.samp = 20, S.h = c(1, 1, 2)),
    c(2, 2, 16)
  )
  expect_equal(
    allocate("neyman", N.h = c(10, 10, 10), n.samp = 20, S.h = c(1, 1, 2)),
    c(5, 5, 10)
  )
  expect_equal(
    allocate("neyman", N.h = c(30, 60), n.samp = 12, S.h = c(1, 1)),
    c(4, 8)
  )
  expect_equal(
    allocate(
      "neyman",
      N.h = c(50, 100, 200),
      n.samp = 99,
      S.h = c(5, 15, 2.5),
      lbound = 1
    ),
    c(11, 66, 22)
  )
})


test_that("Neyman - does sum(rounded_allocations) = n.samp?", {
  expect_equal(
    sum(allocate("neyman", N.h = c(8, 8, 32), n.samp = 20, S.h = c(1, 1, 2))),
    20
  )
  expect_equal(
    sum(allocate("neyman", N.h = c(10, 10, 10), n.samp = 20, S.h = c(1, 1, 2))),
    20
  )
  expect_equal(
    sum(allocate("neyman", N.h = c(30, 60), n.samp = 12, S.h = c(1, 1))),
    12
  )
  expect_equal(
    sum(allocate(
      "neyman",
      N.h = c(25, 50, 100),
      n.samp = 99,
      S.h = c(5, 15, 2.5),
      lbound = 1
    )),
    99
  )
  expect_equal(
    sum(allocate(
      "neyman",
      N.h = c(100, 50, 150),
      n.samp = 100,
      S.h = c(7.5, 10, 2.5),
      lbound = 25
    )),
    100
  )
})


test_that("Neyman - does min(rounded_allocations) >= lbound?", {
  expect_gte(
    min(allocate("neyman", N.h = c(8, 8, 32), n.samp = 20, S.h = c(1, 1, 2))),
    2
  )
  expect_gte(
    min(allocate("neyman", N.h = c(10, 10, 10), n.samp = 20, S.h = c(1, 1, 2))),
    2
  )
  expect_gte(
    min(allocate("neyman", N.h = c(30, 60), n.samp = 12, S.h = c(1, 1))),
    2
  )
  expect_gte(
    min(allocate(
      "neyman",
      N.h = c(25, 50, 100),
      n.samp = 99,
      S.h = c(5, 15, 2.5),
      lbound = 1
    )),
    1
  )
  expect_gte(
    min(allocate(
      "neyman",
      N.h = c(100, 50, 150),
      n.samp = 100,
      S.h = c(7.5, 10, 2.5),
      lbound = 25
    )),
    25
  )
})


#########
# Optimal (cost) allocation method

test_that("Optimal (cost) - allocate throws error/warning when invalid inputs are provided", {
  expect_error(
    allocate("optimal"),
    regexp = 'argument "N\\.h" is missing, with no default'
  )
  expect_error(
    allocate("optimal", N.h = c(10, 20, 30)),
    regexp = 'The S\\.h parameter must be specified for allocation=="optimal".*\n.*The c\\.h parameter must be specified for allocation=="optimal".*\n.*Exactly one of the cost and variance parameters should be supplied for allocation=="optimal"'
  )
  expect_error(
    allocate("optimal", N.h = c(10, 20, 30), c.h = c(3, 2, 1)),
    regexp = 'The S\\.h parameter must be specified for allocation=="optimal".*\n.*Exactly one of the cost and variance parameters should be supplied for allocation=="optimal"'
  )
  expect_error(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2, 1),
      S.h = c(0.5, 1, 1.5)
    ),
    regexp = 'Exactly one of the cost and variance parameters should be supplied for allocation=="optimal"'
  )
  expect_error(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2, 1),
      S.h = c(0.5, 1, 1.5),
      cost = 100,
      variance = 5
    ),
    regexp = 'Exactly one of the cost and variance parameters should be supplied for allocation=="optimal"'
  )
  expect_error(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2, 1),
      S.h = c(0.5, 1, 1.5),
      cost = 0
    ),
    regexp = "The cost parameter must be a positive value \\(integer or non-integer\\)"
  )
  expect_error(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2, 1),
      S.h = c(0.5, 1, 1.5),
      cost = c(100, 50)
    ),
    regexp = "The cost parameter must be a positive value \\(integer or non-integer\\)"
  )
  expect_error(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(0, 2, 1),
      S.h = c(0.5, 1, 1.5),
      cost = 100
    ),
    regexp = "The c\\.h parameter must be a vector of positive values \\(integers or non-integers\\) that are the same length as N.h"
  )
  expect_error(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2),
      S.h = c(0.5, 1, 1.5),
      cost = 100
    ),
    regexp = "The c\\.h parameter must be a vector of positive values \\(integers or non-integers\\) that are the same length as N.h"
  )
})

test_that("Optimal (cost) - proportions in returned sample match the unrounded sample", {
  # Formula:
  # propNum <- N.h * S.h / sqrt(c.h)
  # propDen <- sum(N.h * S.h * sqrt(c.h))
  # allocations <- cost * propNum / propDen
  expect_equal(
    allocate(
      "optimal",
      N.h = c(100, 150),
      S.h = c(1.5, 1),
      c.h = c(1, 4),
      cost = 24
    ),
    c(8, 4)
  )
  expect_equal(
    allocate(
      "optimal",
      N.h = c(100, 75, 150),
      S.h = c(1, 1, 1.5),
      c.h = c(1, 1, 4),
      cost = 100
    ),
    c(16, 12, 18)
  )
})


test_that("Optimal (cost) - does the total cost of the allocated sample align with the cost parameter (when a solution exists (e.g., (sum(lbound*c.h) > cost)?", {
  expect_equal(
    sum(
      c(1, 4) *
        allocate(
          "optimal",
          N.h = c(100, 150),
          S.h = c(1.5, 1),
          c.h = c(1, 4),
          cost = 24
        )
    ),
    24
  )
  expect_equal(
    sum(
      c(1, 1, 4) *
        allocate(
          "optimal",
          N.h = c(100, 75, 150),
          S.h = c(1, 1, 1.5),
          c.h = c(1, 1, 4),
          cost = 100
        )
    ),
    100
  )
})


test_that("Optimal (cost) - does min(rounded_allocations) >= lbound?", {
  expect_gte(
    min(allocate(
      "optimal",
      N.h = c(100, 150),
      S.h = c(1.5, 1),
      c.h = c(1, 4),
      cost = 24,
      lbound = 4
    )),
    4
  )
  expect_gte(
    min(allocate(
      "optimal",
      N.h = c(100, 75, 150),
      S.h = c(1, 1, 1.5),
      c.h = c(1, 1, 4),
      cost = 100,
      lbound = 12
    )),
    12
  )

  expect_error(
    allocate(
      "optimal",
      N.h = c(100, 75, 150),
      S.h = c(1, 1, 1.5),
      c.h = c(1, 4, 4),
      cost = 5
    ),
    regexp = "The specified cost limit is too small to satisfy the minimum required allocation across strata"
  )
})


#########
# Optimal (variance) allocation method

test_that("Optimal (variance) - allocate throws error/warning when invalid inputs are provided", {
  expect_error(
    allocate("optimal"),
    regexp = 'argument "N\\.h" is missing, with no default'
  )
  expect_error(
    allocate("optimal", N.h = c(10, 20, 30)),
    regexp = 'The S\\.h parameter must be specified for allocation=="optimal".*\n.*The c\\.h parameter must be specified for allocation=="optimal".*\n.*Exactly one of the cost and variance parameters should be supplied for allocation=="optimal"'
  )
  expect_error(
    allocate("optimal", N.h = c(10, 20, 30), c.h = c(3, 2, 1)),
    regexp = 'The S\\.h parameter must be specified for allocation=="optimal".*\n.*Exactly one of the cost and variance parameters should be supplied for allocation=="optimal"'
  )
  expect_error(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2, 1),
      S.h = c(0.5, 1, 1.5)
    ),
    regexp = 'Exactly one of the cost and variance parameters should be supplied for allocation=="optimal"'
  )
  expect_error(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2, 1),
      S.h = c(0.5, 1, 1.5),
      cost = 100,
      variance = 5
    ),
    regexp = 'Exactly one of the cost and variance parameters should be supplied for allocation=="optimal"'
  )
  expect_error(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2, 1),
      S.h = c(0.5, 1, 1.5),
      variance = 0
    ),
    regexp = "The variance parameter must be a positive value \\(integer or non-integer\\)"
  )
  expect_error(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2, 1),
      S.h = c(0.5, 1, 1.5),
      variance = c(100, 50)
    ),
    regexp = "The variance parameter must be a positive value \\(integer or non-integer\\)"
  )
  expect_error(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(0, 2, 1),
      S.h = c(0.5, 1, 1.5),
      variance = 100
    ),
    regexp = "The c\\.h parameter must be a vector of positive values \\(integers or non-integers\\) that are the same length as N.h"
  )
  expect_error(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2),
      S.h = c(0.5, 1, 1.5),
      variance = 100
    ),
    regexp = "The c\\.h parameter must be a vector of positive values \\(integers or non-integers\\) that are the same length as N.h"
  )
})

test_that("Optimal (variance) - rounded allocation meets variance target", {
  smv <- function(n.h, N.h, S.h) {
    N <- sum(N.h)
    W.h <- N.h / N
    sum(W.h^2 * (1 - n.h / N.h) * S.h^2 / n.h)
  }

  r <- allocate(
    "optimal",
    N.h = c(36, 64),
    S.h = c(9, 9),
    c.h = c(4, 1),
    variance = 1
  )
  expect_lte(smv(r, c(36, 64), c(9, 9)), 1)
  expect_true(all(r <= c(36, 64)))
  expect_true(all(r >= 2))

  r <- allocate(
    "optimal",
    N.h = c(100, 64, 144),
    S.h = c(49, 36, 64),
    c.h = c(16, 4, 9),
    variance = 3.5
  )
  expect_lte(smv(r, c(100, 64, 144), c(49, 36, 64)), 3.5)
  expect_true(all(r <= c(100, 64, 144)))
  expect_true(all(r >= 2))
})


test_that("Optimal (variance) - does min(rounded_allocations) >= lbound?", {
  expect_gte(
    min(allocate(
      "optimal",
      N.h = c(36, 64),
      S.h = c(9, 9),
      c.h = c(4, 1),
      variance = 1
    )),
    2
  )
  expect_gte(
    min(allocate(
      "optimal",
      N.h = c(100, 64, 144),
      S.h = c(49, 36, 64),
      c.h = c(16, 4, 9),
      variance = 3.5
    )),
    2
  )
  expect_warning(
    result <- allocate(
      "optimal",
      N.h = c(100, 75, 150),
      S.h = c(1, 1, 1.5),
      c.h = c(1, 4, 4),
      variance = 5
    ),
    regexp = "lower-bound allocation already satisfies"
  )
  expect_gte(min(result), 2)
})


#####
# outputs parameter tests
test_that("outputs = 'rounded' (default) returns a bare integer vector", {
  x <- allocate("proportional", N.h = c(20, 30, 40), n.samp = 9)
  expect_false(is.list(x))
  expect_length(x, 3)
  expect_type(x, "integer")
})

test_that("outputs = 'raw' returns a bare numeric vector", {
  x <- allocate(
    "proportional",
    N.h = c(20, 30, 40),
    n.samp = 9,
    outputs = "raw"
  )
  expect_false(is.list(x))
  expect_length(x, 3)
  expect_type(x, "double")
})

test_that("outputs = c('raw','adjusted','rounded') returns a named list in order", {
  x <- allocate(
    "proportional",
    N.h = c(20, 30, 40),
    n.samp = 9,
    outputs = c("raw", "adjusted", "rounded")
  )
  expect_type(x, "list")
  expect_named(x, c("raw", "adjusted", "rounded"))
  expect_length(x$raw, 3)
  expect_length(x$adjusted, 3)
  expect_length(x$rounded, 3)
})

test_that("outputs = c('adjusted','rounded') returns a two-element named list", {
  x <- allocate(
    "neyman",
    N.h = c(30, 60),
    n.samp = 12,
    S.h = c(1, 1),
    outputs = c("adjusted", "rounded")
  )
  expect_type(x, "list")
  expect_named(x, c("adjusted", "rounded"))
})

test_that("outputs with invalid value errors", {
  expect_error(
    allocate("proportional", N.h = c(20, 30, 40), n.samp = 9, outputs = "foo"),
    regexp = "'arg' should be one of"
  )
})


######
# Upper-bound invariant across allocation modes
test_that("Rounded allocations never exceed N.h", {
  # Capacity-limited proportional (n.samp equals sum(N.h))
  r <- allocate("proportional", N.h = c(4, 4, 16), n.samp = 20)
  expect_true(all(r <= c(4, 4, 16)))
  expect_equal(sum(r), 20)

  # Capacity-limited Neyman with a stratum forced against its cap
  r <- allocate(
    "neyman",
    N.h = c(25, 50, 100),
    n.samp = 99,
    S.h = c(5, 15, 2.5),
    lbound = 1
  )
  expect_true(all(r <= c(25, 50, 100)))
  expect_equal(sum(r), 99)

  # Capacity-limited Power
  r <- allocate("power", N.h = c(4, 4, 16), n.samp = 20, power = 0.5)
  expect_true(all(r <= c(4, 4, 16)))
  expect_equal(sum(r), 20)
})


######
# Cost-constrained: budget invariant
test_that("Cost-constrained allocation never exceeds budget", {
  r <- allocate(
    "optimal",
    N.h = c(100, 150),
    S.h = c(1.5, 1),
    c.h = c(1, 4),
    cost = 24
  )
  expect_lte(sum(r * c(1, 4)), 24)

  r <- allocate(
    "optimal",
    N.h = c(100, 75, 150),
    S.h = c(1, 1, 1.5),
    c.h = c(1, 1, 4),
    cost = 100
  )
  expect_lte(sum(r * c(1, 1, 4)), 100)
})

######
# lbound == N.h edge case
test_that("lbound == N.h in one stratum is handled", {
  r <- allocate("proportional", N.h = c(5, 20, 30), n.samp = 15, lbound = 5)
  expect_equal(r[1], 5L)
  expect_equal(sum(r), 15)
  expect_true(all(r <= c(5, 20, 30)))
  expect_true(all(r >= 5))
})


#####
# Irrelevant-parameter warnings
test_that("Irrelevant parameters trigger warnings", {
  expect_warning(
    allocate("proportional", N.h = c(10, 20), n.samp = 5, S.h = c(1, 2)),
    regexp = "S\\.h parameter is not used for allocation=.* and was ignored"
  )
  expect_warning(
    allocate("neyman", N.h = c(10, 20), n.samp = 5, S.h = c(1, 2), power = 0.5),
    regexp = "power parameter is not used for allocation=.* and was ignored"
  )
  expect_warning(
    allocate("proportional", N.h = c(10, 20), n.samp = 5, cost = 100),
    regexp = "cost parameter is not used for allocation=.* and was ignored"
  )
})


#####
# checkmate-based argument checks
test_that("Invalid argument errors include what is wrong", {
  expect_error(
    allocate("proportional", N.h = c(10, 20, 30), n.samp = 2.5),
    "The n\\.samp parameter must be a positive integer of length 1 \\(Must be of type 'single integerish value'"
  )
  expect_error(
    allocate("proportional", N.h = c(10, 0, 30), n.samp = 6),
    "The N\\.h parameter must be a vector of positive values.*\\(Element 2 is not > 0\\)"
  )
  expect_error(
    allocate("neyman", N.h = c(10, 20, 30), n.samp = 9, S.h = c(1, 2)),
    "The S\\.h parameter .*same length as N\\.h \\(Must have length 3, but has length 2\\)"
  )
  expect_error(
    allocate("power", N.h = c(10, 20, 30), n.samp = 9, power = 2),
    "between 0 and 1, inclusive \\(Element 1 is not <= 1\\)"
  )
})

test_that("Missing values in inputs give a clear error", {
  expect_error(
    allocate("proportional", N.h = c(10, NA, 30), n.samp = 6),
    "The N\\.h parameter must be a vector of positive values.*missing values"
  )
  expect_error(
    allocate("proportional", N.h = c(10, 20, 30), n.samp = NA),
    "The n\\.samp parameter must be a positive integer of length 1"
  )
  expect_error(
    allocate("proportional", N.h = c(10, 20, 30), n.samp = 9, lbound = NA),
    "The lbound parameter must be a positive integer of length 1"
  )
  expect_error(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      S.h = c(1, 1, 1),
      c.h = c(1, 1, 1),
      cost = NA_real_
    ),
    "The cost parameter must be a positive value"
  )
})

test_that("Several invalid arguments are all reported", {
  expect_error(
    allocate("neyman", N.h = c(10, 20, 30), n.samp = 0, S.h = c(1, -1, 1)),
    "The n\\.samp parameter.*.*\n.*The S\\.h parameter"
  )
})

test_that("allocate errors name allocate() and lead with the allocation", {
  err <- expect_error(
    allocate("neyman", N.h = c(10, 20, 30), n.samp = 90, S.h = c(1, 1, 1)),
    'Cannot compute allocation="neyman" with these inputs:.*sum\\(N\\.h\\) is less than n\\.samp \\(60 < 90\\)'
  )
  expect_equal(rlang::call_name(conditionCall(err)), "allocate")
})
