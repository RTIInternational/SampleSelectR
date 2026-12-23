# allocate fails when no/invalid allocation method is provided

    Code
      allocate()
    Condition
      Error in `allocate()`:
      ! argument "allocation" is missing, with no default

---

    Code
      allocate(allocation = "random")
    Condition
      Error in `match.arg()`:
      ! 'arg' should be one of "proportional", "power", "neyman", "optimal"

---

    Code
      allocate(N.h = c(10, 20, 30))
    Condition
      Error in `allocate()`:
      ! argument "allocation" is missing, with no default

---

    Code
      allocate(n.h = c(10, 20, 30))
    Condition
      Error in `allocate()`:
      ! unused argument (n.h = c(10, 20, 30))

# Proportional - allocate throws error/warning when invalid inputs are provided

    Code
      allocate("proportional")
    Condition
      Error in `allocate()`:
      ! argument "N.h" is missing, with no default

---

    Code
      allocate("proportional", N.h = c(10, 20, 30))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="proportional" with these inputs:
      x The n.samp parameter must be specified for allocation=="proportional"

---

    Code
      allocate("proportional", N.h = c(10, 20, 30), n.samp = 90)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="proportional" with these inputs:
      x sum(N.h) is less than n.samp (60 < 90); the sample size cannot exceed the total number of units.

---

    Code
      allocate("proportional", N.h = c(10, 20, 30), n.samp = 5)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="proportional" with these inputs:
      x The requested sample size (n.samp) is too small to satisfy the lower-bound requirements across all strata.

---

    Code
      allocate("proportional", N.h = numeric(), n.samp = 6)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="proportional" with these inputs:
      x The N.h parameter must be a vector of positive values (integers or non-integers) (Must have length >= 1, but has length 0)

---

    Code
      allocate("proportional", N.h = c(0, 10, 20), n.samp = 6)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="proportional" with these inputs:
      x The N.h parameter must be a vector of positive values (integers or non-integers) (Element 1 is not > 0)

---

    Code
      allocate("proportional", N.h = c(-10, 10, 20), n.samp = 6)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="proportional" with these inputs:
      x The N.h parameter must be a vector of positive values (integers or non-integers) (Element 1 is not > 0)

---

    Code
      allocate("proportional", N.h = c(10, 20, 30), n.samp = 0)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="proportional" with these inputs:
      x The n.samp parameter must be a positive integer of length 1 (Element 1 is not >= 1)

---

    Code
      allocate("proportional", N.h = c(10, 20, 30), n.samp = -1)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="proportional" with these inputs:
      x The n.samp parameter must be a positive integer of length 1 (Element 1 is not >= 1)

---

    Code
      allocate("proportional", N.h = c(10, 20, 30), n.samp = c(1, 10))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="proportional" with these inputs:
      x The n.samp parameter must be a positive integer of length 1 (Must have length 1)

# Power - allocate throws error/warning when invalid inputs are provided

    Code
      allocate("power")
    Condition
      Error in `allocate()`:
      ! argument "N.h" is missing, with no default

---

    Code
      allocate("power", N.h = c(10, 20, 30))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="power" with these inputs:
      x The n.samp parameter must be specified for allocation=="power"
      x The power parameter must be specified for allocation=="power"

---

    Code
      allocate("power", N.h = c(10, 20, 30), n.samp = 90)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="power" with these inputs:
      x The power parameter must be specified for allocation=="power"

---

    Code
      allocate("power", N.h = c(10, 20, 30), n.samp = 90, power = -0.5)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="power" with these inputs:
      x The power parameter must be a positive value between 0 and 1, inclusive (Element 1 is not >= 0)

---

    Code
      allocate("power", N.h = c(10, 20, 30), n.samp = 90, power = 2)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="power" with these inputs:
      x The power parameter must be a positive value between 0 and 1, inclusive (Element 1 is not <= 1)

---

    Code
      allocate("power", N.h = c(10, 20, 30), n.samp = 90, power = 0.5)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="power" with these inputs:
      x sum(N.h) is less than n.samp (60 < 90); the sample size cannot exceed the total number of units.

---

    Code
      allocate("power", N.h = c(10, 20, 30), n.samp = 5, power = 0.5)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="power" with these inputs:
      x The requested sample size (n.samp) is too small to satisfy the lower-bound requirements across all strata.

# Neyman - allocate throws error/warning when invalid inputs are provided

    Code
      allocate("neyman")
    Condition
      Error in `allocate()`:
      ! argument "N.h" is missing, with no default

---

    Code
      allocate("neyman", N.h = c(10, 20, 30))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="neyman" with these inputs:
      x The n.samp parameter must be specified for allocation=="neyman"
      x The S.h parameter must be specified for allocation=="neyman"

---

    Code
      allocate("neyman", N.h = c(10, 20, 30), n.samp = 90)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="neyman" with these inputs:
      x The S.h parameter must be specified for allocation=="neyman"

---

    Code
      allocate("neyman", N.h = c(10, 20, 30), n.samp = 90, S.h = 0.5)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="neyman" with these inputs:
      x The S.h parameter must be a vector of positive values (integers or non-integers) that are the same length as N.h (Must have length 3, but has length 1)

---

    Code
      allocate("neyman", N.h = c(10, 20), n.samp = 90, S.h = c(-0.5, 1.5))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="neyman" with these inputs:
      x The S.h parameter must be a vector of positive values (integers or non-integers) that are the same length as N.h (Element 1 is not > 0)

---

    Code
      allocate("neyman", N.h = c(10, 20, 30), n.samp = 90, S.h = c(0, 1, 2))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="neyman" with these inputs:
      x The S.h parameter must be a vector of positive values (integers or non-integers) that are the same length as N.h (Element 1 is not > 0)

---

    Code
      allocate("neyman", N.h = c(10, 20, 30), n.samp = 90, S.h = c(0.5, 1.5, 2.5))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="neyman" with these inputs:
      x sum(N.h) is less than n.samp (60 < 90); the sample size cannot exceed the total number of units.

---

    Code
      allocate("neyman", N.h = c(20, 30), n.samp = 3, S.h = c(1, 2))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="neyman" with these inputs:
      x The requested sample size (n.samp) is too small to satisfy the lower-bound requirements across all strata.

# Optimal (cost) - allocate throws error/warning when invalid inputs are provided

    Code
      allocate("optimal")
    Condition
      Error in `allocate()`:
      ! argument "N.h" is missing, with no default

---

    Code
      allocate("optimal", N.h = c(10, 20, 30))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x The S.h parameter must be specified for allocation=="optimal"
      x The c.h parameter must be specified for allocation=="optimal"
      x Exactly one of the cost and variance parameters should be supplied for allocation=="optimal"

---

    Code
      allocate("optimal", N.h = c(10, 20, 30), c.h = c(3, 2, 1))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x The S.h parameter must be specified for allocation=="optimal"
      x Exactly one of the cost and variance parameters should be supplied for allocation=="optimal"

---

    Code
      allocate("optimal", N.h = c(10, 20, 30), c.h = c(3, 2, 1), S.h = c(0.5, 1, 1.5))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x Exactly one of the cost and variance parameters should be supplied for allocation=="optimal"

---

    Code
      allocate("optimal", N.h = c(10, 20, 30), c.h = c(3, 2, 1), S.h = c(0.5, 1, 1.5),
      cost = 100, variance = 5)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x Exactly one of the cost and variance parameters should be supplied for allocation=="optimal"

---

    Code
      allocate("optimal", N.h = c(10, 20, 30), c.h = c(3, 2, 1), S.h = c(0.5, 1, 1.5),
      cost = 0)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x The cost parameter must be a positive value (integer or non-integer) (Element 1 is not > 0)

---

    Code
      allocate("optimal", N.h = c(10, 20, 30), c.h = c(3, 2, 1), S.h = c(0.5, 1, 1.5),
      cost = c(100, 50))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x The cost parameter must be a positive value (integer or non-integer) (Must have length 1, but has length 2)

---

    Code
      allocate("optimal", N.h = c(10, 20, 30), c.h = c(0, 2, 1), S.h = c(0.5, 1, 1.5),
      cost = 100)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x The c.h parameter must be a vector of positive values (integers or non-integers) that are the same length as N.h (Element 1 is not > 0)

---

    Code
      allocate("optimal", N.h = c(10, 20, 30), c.h = c(3, 2), S.h = c(0.5, 1, 1.5),
      cost = 100)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x The c.h parameter must be a vector of positive values (integers or non-integers) that are the same length as N.h (Must have length 3, but has length 2)

# Optimal (cost) - does min(rounded_allocations) >= lbound?

    Code
      allocate("optimal", N.h = c(100, 75, 150), S.h = c(1, 1, 1.5), c.h = c(1, 4, 4),
      cost = 5)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x The specified cost limit is too small to satisfy the minimum required allocation across strata.

# Optimal (variance) - allocate throws error/warning when invalid inputs are provided

    Code
      allocate("optimal")
    Condition
      Error in `allocate()`:
      ! argument "N.h" is missing, with no default

---

    Code
      allocate("optimal", N.h = c(10, 20, 30))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x The S.h parameter must be specified for allocation=="optimal"
      x The c.h parameter must be specified for allocation=="optimal"
      x Exactly one of the cost and variance parameters should be supplied for allocation=="optimal"

---

    Code
      allocate("optimal", N.h = c(10, 20, 30), c.h = c(3, 2, 1))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x The S.h parameter must be specified for allocation=="optimal"
      x Exactly one of the cost and variance parameters should be supplied for allocation=="optimal"

---

    Code
      allocate("optimal", N.h = c(10, 20, 30), c.h = c(3, 2, 1), S.h = c(0.5, 1, 1.5))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x Exactly one of the cost and variance parameters should be supplied for allocation=="optimal"

---

    Code
      allocate("optimal", N.h = c(10, 20, 30), c.h = c(3, 2, 1), S.h = c(0.5, 1, 1.5),
      cost = 100, variance = 5)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x Exactly one of the cost and variance parameters should be supplied for allocation=="optimal"

---

    Code
      allocate("optimal", N.h = c(10, 20, 30), c.h = c(3, 2, 1), S.h = c(0.5, 1, 1.5),
      variance = 0)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x The variance parameter must be a positive value (integer or non-integer) (Element 1 is not > 0)

---

    Code
      allocate("optimal", N.h = c(10, 20, 30), c.h = c(3, 2, 1), S.h = c(0.5, 1, 1.5),
      variance = c(100, 50))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x The variance parameter must be a positive value (integer or non-integer) (Must have length 1, but has length 2)

---

    Code
      allocate("optimal", N.h = c(10, 20, 30), c.h = c(0, 2, 1), S.h = c(0.5, 1, 1.5),
      variance = 100)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x The c.h parameter must be a vector of positive values (integers or non-integers) that are the same length as N.h (Element 1 is not > 0)

---

    Code
      allocate("optimal", N.h = c(10, 20, 30), c.h = c(3, 2), S.h = c(0.5, 1, 1.5),
      variance = 100)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x The c.h parameter must be a vector of positive values (integers or non-integers) that are the same length as N.h (Must have length 3, but has length 2)

# Optimal (variance) - does min(rounded_allocations) >= lbound?

    Code
      result <- allocate("optimal", N.h = c(100, 75, 150), S.h = c(1, 1, 1.5), c.h = c(
        1, 4, 4), variance = 5)
    Condition
      Warning in `.adjust_precision_constrained()`:
      The lower-bound allocation already satisfies the variance target; returning lower-bound allocation.
    Message
      Sample allocation of 6 (sample cost: 18) using optimal with the relevant inputs:
        N.h = 100, 75, 150
        S.h = 1, 1, 1.5
        c.h = 1, 4, 4
        variance = 5
      
      Output:
       rounded = 2, 2, 2

# outputs with invalid value errors

    Code
      allocate("proportional", N.h = c(20, 30, 40), n.samp = 9, outputs = "foo")
    Condition
      Error in `match.arg()`:
      ! 'arg' should be one of "raw", "adjusted", "rounded"

# Irrelevant parameters trigger warnings

    Code
      allocate("proportional", N.h = c(10, 20), n.samp = 5, S.h = c(1, 2))
    Condition
      Warning:
      The S.h parameter is not used for allocation="proportional" and was ignored.
    Message
      Sample allocation of 5 using proportional with the relevant inputs:
        N.h = 10, 20
      
      Output:
       rounded = 2, 3
    Output
      [1] 2 3

---

    Code
      allocate("neyman", N.h = c(10, 20), n.samp = 5, S.h = c(1, 2), power = 0.5)
    Condition
      Warning:
      The power parameter is not used for allocation="neyman" and was ignored.
    Message
      Sample allocation of 5 using neyman with the relevant inputs:
        N.h = 10, 20
        S.h = 1, 2
      
      Output:
       rounded = 2, 3
    Output
      [1] 2 3

---

    Code
      allocate("proportional", N.h = c(10, 20), n.samp = 5, cost = 100)
    Condition
      Warning:
      The cost parameter is not used for allocation="proportional" and was ignored.
    Message
      Sample allocation of 5 using proportional with the relevant inputs:
        N.h = 10, 20
      
      Output:
       rounded = 2, 3
    Output
      [1] 2 3

# Invalid argument errors include what is wrong

    Code
      allocate("proportional", N.h = c(10, 20, 30), n.samp = 2.5)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="proportional" with these inputs:
      x The n.samp parameter must be a positive integer of length 1 (Must be of type 'single integerish value', not 'double')

---

    Code
      allocate("proportional", N.h = c(10, 0, 30), n.samp = 6)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="proportional" with these inputs:
      x The N.h parameter must be a vector of positive values (integers or non-integers) (Element 2 is not > 0)

---

    Code
      allocate("neyman", N.h = c(10, 20, 30), n.samp = 9, S.h = c(1, 2))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="neyman" with these inputs:
      x The S.h parameter must be a vector of positive values (integers or non-integers) that are the same length as N.h (Must have length 3, but has length 2)

---

    Code
      allocate("power", N.h = c(10, 20, 30), n.samp = 9, power = 2)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="power" with these inputs:
      x The power parameter must be a positive value between 0 and 1, inclusive (Element 1 is not <= 1)

# Missing values in inputs give a clear error

    Code
      allocate("proportional", N.h = c(10, NA, 30), n.samp = 6)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="proportional" with these inputs:
      x The N.h parameter must be a vector of positive values (integers or non-integers) (Contains missing values (element 2))

---

    Code
      allocate("proportional", N.h = c(10, 20, 30), n.samp = NA)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="proportional" with these inputs:
      x The n.samp parameter must be a positive integer of length 1 (May not be NA)

---

    Code
      allocate("proportional", N.h = c(10, 20, 30), n.samp = 9, lbound = NA)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="proportional" with these inputs:
      x The lbound parameter must be a positive integer of length 1 (May not be NA)

---

    Code
      allocate("optimal", N.h = c(10, 20, 30), S.h = c(1, 1, 1), c.h = c(1, 1, 1),
      cost = NA_real_)
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="optimal" with these inputs:
      x The cost parameter must be a positive value (integer or non-integer) (Contains missing values (element 1))

# Several invalid arguments are all reported

    Code
      allocate("neyman", N.h = c(10, 20, 30), n.samp = 0, S.h = c(1, -1, 1))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="neyman" with these inputs:
      x The n.samp parameter must be a positive integer of length 1 (Element 1 is not >= 1)
      x The S.h parameter must be a vector of positive values (integers or non-integers) that are the same length as N.h (Element 2 is not > 0)

# allocate errors name allocate() and lead with the allocation

    Code
      allocate("neyman", N.h = c(10, 20, 30), n.samp = 90, S.h = c(1, 1, 1))
    Condition
      Error in `allocate()`:
      ! Cannot compute allocation="neyman" with these inputs:
      x sum(N.h) is less than n.samp (60 < 90); the sample size cannot exceed the total number of units.

