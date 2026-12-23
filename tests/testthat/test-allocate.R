#########
# No/invalid allocation method

test_that("allocate fails when no/invalid allocation method is provided", {
  expect_snapshot(allocate(), error = TRUE)
  expect_snapshot(allocate(allocation = "random"), error = TRUE)
  expect_snapshot(allocate(N.h = c(10, 20, 30)), error = TRUE)
  expect_snapshot(allocate(n.h = c(10, 20, 30)), error = TRUE)
})

#########
# Proportional allocation method
test_that("Proportional - allocate throws error/warning when invalid inputs are provided", {
  expect_snapshot(allocate("proportional"), error = TRUE)
  expect_snapshot(allocate("proportional", N.h = c(10, 20, 30)), error = TRUE)

  expect_snapshot(
    allocate("proportional", N.h = c(10, 20, 30), n.samp = 90),
    error = TRUE
  )

  expect_snapshot(
    allocate("proportional", N.h = c(10, 20, 30), n.samp = 5),
    error = TRUE
  )
  expect_snapshot(
    allocate("proportional", N.h = numeric(), n.samp = 6),
    error = TRUE
  )
  expect_snapshot(
    allocate("proportional", N.h = c(0, 10, 20), n.samp = 6),
    error = TRUE
  )

  expect_snapshot(
    allocate("proportional", N.h = c(-10, 10, 20), n.samp = 6),
    error = TRUE
  )

  expect_snapshot(
    allocate("proportional", N.h = c(10, 20, 30), n.samp = 0),
    error = TRUE
  )
  expect_snapshot(
    allocate("proportional", N.h = c(10, 20, 30), n.samp = -1),
    error = TRUE
  )
  expect_snapshot(
    allocate("proportional", N.h = c(10, 20, 30), n.samp = c(1, 10)),
    error = TRUE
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
  expect_snapshot(allocate("power"), error = TRUE)
  expect_snapshot(allocate("power", N.h = c(10, 20, 30)), error = TRUE)
  expect_snapshot(
    allocate("power", N.h = c(10, 20, 30), n.samp = 90),
    error = TRUE
  )
  expect_snapshot(
    allocate("power", N.h = c(10, 20, 30), n.samp = 90, power = -0.5),
    error = TRUE
  )
  expect_snapshot(
    allocate("power", N.h = c(10, 20, 30), n.samp = 90, power = 2),
    error = TRUE
  )
  expect_snapshot(
    allocate("power", N.h = c(10, 20, 30), n.samp = 90, power = 0.5),
    error = TRUE
  )
  expect_snapshot(
    allocate("power", N.h = c(10, 20, 30), n.samp = 5, power = 0.5),
    error = TRUE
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
  expect_snapshot(allocate("neyman"), error = TRUE)
  expect_snapshot(allocate("neyman", N.h = c(10, 20, 30)), error = TRUE)
  expect_snapshot(
    allocate("neyman", N.h = c(10, 20, 30), n.samp = 90),
    error = TRUE
  )
  expect_snapshot(
    allocate("neyman", N.h = c(10, 20, 30), n.samp = 90, S.h = 0.5),
    error = TRUE
  )
  expect_snapshot(
    allocate("neyman", N.h = c(10, 20), n.samp = 90, S.h = c(-0.5, 1.5)),
    error = TRUE
  )
  expect_snapshot(
    allocate("neyman", N.h = c(10, 20, 30), n.samp = 90, S.h = c(0, 1, 2)),
    error = TRUE
  )
  expect_snapshot(
    allocate(
      "neyman",
      N.h = c(10, 20, 30),
      n.samp = 90,
      S.h = c(0.5, 1.5, 2.5)
    ),
    error = TRUE
  )

  expect_snapshot(
    allocate("neyman", N.h = c(20, 30), n.samp = 3, S.h = c(1, 2)),
    error = TRUE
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
  expect_snapshot(allocate("optimal"), error = TRUE)
  expect_snapshot(allocate("optimal", N.h = c(10, 20, 30)), error = TRUE)
  expect_snapshot(
    allocate("optimal", N.h = c(10, 20, 30), c.h = c(3, 2, 1)),
    error = TRUE
  )
  expect_snapshot(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2, 1),
      S.h = c(0.5, 1, 1.5)
    ),
    error = TRUE
  )
  expect_snapshot(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2, 1),
      S.h = c(0.5, 1, 1.5),
      cost = 100,
      variance = 5
    ),
    error = TRUE
  )
  expect_snapshot(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2, 1),
      S.h = c(0.5, 1, 1.5),
      cost = 0
    ),
    error = TRUE
  )
  expect_snapshot(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2, 1),
      S.h = c(0.5, 1, 1.5),
      cost = c(100, 50)
    ),
    error = TRUE
  )
  expect_snapshot(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(0, 2, 1),
      S.h = c(0.5, 1, 1.5),
      cost = 100
    ),
    error = TRUE
  )
  expect_snapshot(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2),
      S.h = c(0.5, 1, 1.5),
      cost = 100
    ),
    error = TRUE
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

  expect_snapshot(
    allocate(
      "optimal",
      N.h = c(100, 75, 150),
      S.h = c(1, 1, 1.5),
      c.h = c(1, 4, 4),
      cost = 5
    ),
    error = TRUE
  )
})


#########
# Optimal (variance) allocation method

test_that("Optimal (variance) - allocate throws error/warning when invalid inputs are provided", {
  expect_snapshot(allocate("optimal"), error = TRUE)
  expect_snapshot(allocate("optimal", N.h = c(10, 20, 30)), error = TRUE)
  expect_snapshot(
    allocate("optimal", N.h = c(10, 20, 30), c.h = c(3, 2, 1)),
    error = TRUE
  )
  expect_snapshot(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2, 1),
      S.h = c(0.5, 1, 1.5)
    ),
    error = TRUE
  )
  expect_snapshot(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2, 1),
      S.h = c(0.5, 1, 1.5),
      cost = 100,
      variance = 5
    ),
    error = TRUE
  )
  expect_snapshot(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2, 1),
      S.h = c(0.5, 1, 1.5),
      variance = 0
    ),
    error = TRUE
  )
  expect_snapshot(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2, 1),
      S.h = c(0.5, 1, 1.5),
      variance = c(100, 50)
    ),
    error = TRUE
  )
  expect_snapshot(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(0, 2, 1),
      S.h = c(0.5, 1, 1.5),
      variance = 100
    ),
    error = TRUE
  )
  expect_snapshot(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      c.h = c(3, 2),
      S.h = c(0.5, 1, 1.5),
      variance = 100
    ),
    error = TRUE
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
  expect_all_true(r <= c(36, 64))
  expect_gte(min(r), 2)

  r <- allocate(
    "optimal",
    N.h = c(100, 64, 144),
    S.h = c(49, 36, 64),
    c.h = c(16, 4, 9),
    variance = 3.5
  )
  expect_lte(smv(r, c(100, 64, 144), c(49, 36, 64)), 3.5)
  expect_all_true(r <= c(100, 64, 144))
  expect_gte(min(r), 2)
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
  expect_snapshot(
    result <- allocate(
      "optimal",
      N.h = c(100, 75, 150),
      S.h = c(1, 1, 1.5),
      c.h = c(1, 4, 4),
      variance = 5
    )
  )
  expect_gte(min(result), 2)
})


#####
# outputs parameter tests
test_that("outputs = 'rounded' (default) returns a bare integer vector", {
  x <- allocate("proportional", N.h = c(20, 30, 40), n.samp = 9)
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
  expect_snapshot(
    allocate("proportional", N.h = c(20, 30, 40), n.samp = 9, outputs = "foo"),
    error = TRUE
  )
})


######
# Upper-bound invariant across allocation modes
test_that("Rounded allocations never exceed N.h", {
  # Capacity-limited proportional (n.samp equals sum(N.h))
  r <- allocate("proportional", N.h = c(4, 4, 16), n.samp = 20)
  expect_all_true(r <= c(4, 4, 16))
  expect_equal(sum(r), 20)

  # Capacity-limited Neyman with a stratum forced against its cap
  r <- allocate(
    "neyman",
    N.h = c(25, 50, 100),
    n.samp = 99,
    S.h = c(5, 15, 2.5),
    lbound = 1
  )
  expect_all_true(r <= c(25, 50, 100))
  expect_equal(sum(r), 99)

  # Capacity-limited Power
  r <- allocate("power", N.h = c(4, 4, 16), n.samp = 20, power = 0.5)
  expect_all_true(r <= c(4, 4, 16))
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
  expect_all_true(r <= c(5, 20, 30))
  expect_gte(min(r), 5)
})


#####
# Irrelevant-parameter warnings
test_that("Irrelevant parameters trigger warnings", {
  expect_snapshot(allocate(
    "proportional",
    N.h = c(10, 20),
    n.samp = 5,
    S.h = c(1, 2)
  ))
  expect_snapshot(allocate(
    "neyman",
    N.h = c(10, 20),
    n.samp = 5,
    S.h = c(1, 2),
    power = 0.5
  ))
  expect_snapshot(allocate(
    "proportional",
    N.h = c(10, 20),
    n.samp = 5,
    cost = 100
  ))
})


#####
# checkmate-based argument checks
test_that("Invalid argument errors include what is wrong", {
  expect_snapshot(
    allocate("proportional", N.h = c(10, 20, 30), n.samp = 2.5),
    error = TRUE
  )
  expect_snapshot(
    allocate("proportional", N.h = c(10, 0, 30), n.samp = 6),
    error = TRUE
  )
  expect_snapshot(
    allocate("neyman", N.h = c(10, 20, 30), n.samp = 9, S.h = c(1, 2)),
    error = TRUE
  )
  expect_snapshot(
    allocate("power", N.h = c(10, 20, 30), n.samp = 9, power = 2),
    error = TRUE
  )
})

test_that("Missing values in inputs give a clear error", {
  expect_snapshot(
    allocate("proportional", N.h = c(10, NA, 30), n.samp = 6),
    error = TRUE
  )
  expect_snapshot(
    allocate("proportional", N.h = c(10, 20, 30), n.samp = NA),
    error = TRUE
  )
  expect_snapshot(
    allocate("proportional", N.h = c(10, 20, 30), n.samp = 9, lbound = NA),
    error = TRUE
  )
  expect_snapshot(
    allocate(
      "optimal",
      N.h = c(10, 20, 30),
      S.h = c(1, 1, 1),
      c.h = c(1, 1, 1),
      cost = NA_real_
    ),
    error = TRUE
  )
})

test_that("Several invalid arguments are all reported", {
  expect_snapshot(
    allocate("neyman", N.h = c(10, 20, 30), n.samp = 0, S.h = c(1, -1, 1)),
    error = TRUE
  )
})

test_that("allocate errors name allocate() and lead with the allocation", {
  expect_snapshot(
    allocate("neyman", N.h = c(10, 20, 30), n.samp = 90, S.h = c(1, 1, 1)),
    error = TRUE
  )
})
