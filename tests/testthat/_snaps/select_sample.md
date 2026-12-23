# select_sample requires a measure of size greater than 0

    Code
      select_sample(frame, "sys_pps", n = 2, mos = "mos")
    Condition
      Error in `select_sample()`:
      ! The measure of size column 'mos' must be numeric, with no missing values, and greater than 0 for every unit.
      x Element 2 is not > 0

---

    Code
      select_sample(frame, "chromy_pps", n = 2, mos = "mos")
    Condition
      Error in `select_sample()`:
      ! The measure of size column 'mos' must be numeric, with no missing values, and greater than 0 for every unit.
      x Element 2 is not > 0

# select_sample gives clear errors for an invalid mos

    Code
      quiet(frame, "srs", n = 2, mos = "mos")
    Condition
      Error in `select_sample()`:
      ! Since mos is not NULL, sampling method must be either 'sys_pps' or 'chromy_pps'.

---

    Code
      quiet(frame, "sys_pps", n = 2)
    Condition
      Error in `select_sample()`:
      ! Since mos is NULL, sampling method must be either 'srs' or 'sys_eq'.

---

    Code
      quiet(frame, "sys_pps", n = 2, mos = c("mos", "id"))
    Condition
      Error in `select_sample()`:
      ! `mos` must be the name of one column on the frame, given as a character string.
      x Must have length 1

---

    Code
      quiet(frame, "sys_pps", n = 2, mos = 1)
    Condition
      Error in `select_sample()`:
      ! `mos` must be the name of one column on the frame, given as a character string.
      x Must be of type 'string', not 'double'

---

    Code
      quiet(frame, "sys_pps", n = 2, mos = "nope")
    Condition
      Error in `select_sample()`:
      ! There is no column on the frame named 'nope' to use as the measure of size (`mos`).
      x Names must include the elements {'nope'}, but is missing elements {'nope'}

---

    Code
      quiet(frame, "sys_pps", n = 2, mos = "txt")
    Condition
      Error in `select_sample()`:
      ! The measure of size column 'txt' must be numeric, with no missing values, and greater than 0 for every unit.
      x Must be of type 'numeric', not 'character'

---

    Code
      quiet(transform(frame, mos = c(3, NA, 4, 2)), "sys_pps", n = 2, mos = "mos")
    Condition
      Error in `select_sample()`:
      ! The measure of size column 'mos' must be numeric, with no missing values, and greater than 0 for every unit.
      x Contains missing values (element 2)

---

    Code
      quiet(transform(frame, mos = c(3, -1, 4, 2)), "chromy_pps", n = 2, mos = "mos")
    Condition
      Error in `select_sample()`:
      ! The measure of size column 'mos' must be numeric, with no missing values, and greater than 0 for every unit.
      x Element 2 is not > 0

# select_sample errors name select_sample() as the call

    Code
      select_sample(frame, "sys_pps", n = 2, mos = "mos")
    Condition
      Error in `select_sample()`:
      ! The measure of size column 'mos' must be numeric, with no missing values, and greater than 0 for every unit.
      x Element 2 is not > 0

# select_sample gives clear errors for invalid arguments

    Code
      quiet(as.list(frame), "srs", n = 2)
    Condition
      Error in `select_sample()`:
      ! Assertion on 'frame' failed: Must be of type 'data.frame', not 'list'.

---

    Code
      quiet(frame[0, ], "srs", n = 2)
    Condition
      Error in `select_sample()`:
      ! Assertion on 'frame' failed: Must have at least 1 rows, but has 0 rows.

---

    Code
      quiet(frame, "pps", n = 2)
    Condition
      Error in `select_sample()`:
      ! The sampling method must be one of 'srs', 'sys_eq' (or 'sys'), 'sys_pps', or 'chromy_pps' (or 'seq_pps').
      x Must be element of set {'srs','sys_eq','sys','sys_pps','chromy_pps','seq_pps'}, but is 'pps'

---

    Code
      quiet(frame, "SRS", n = 2)
    Condition
      Error in `select_sample()`:
      ! The sampling method must be one of 'srs', 'sys_eq' (or 'sys'), 'sys_pps', or 'chromy_pps' (or 'seq_pps').
      x Must be element of set {'srs','sys_eq','sys','sys_pps','chromy_pps','seq_pps'}, but is 'SRS'

---

    Code
      quiet(frame, 1, n = 2)
    Condition
      Error in `select_sample()`:
      ! The sampling method must be one of 'srs', 'sys_eq' (or 'sys'), 'sys_pps', or 'chromy_pps' (or 'seq_pps').
      x Must be element of set {'srs','sys_eq','sys','sys_pps','chromy_pps','seq_pps'}, but types do not match (numeric != character)

---

    Code
      quiet(frame, "srs", n = 2.5)
    Condition
      Error in `select_sample()`:
      ! Since strata is NULL, n must be a positive integer of length 1.
      x Must be of type 'single integerish value', not 'double'

---

    Code
      quiet(frame, "srs", n = 0)
    Condition
      Error in `select_sample()`:
      ! Since strata is NULL, n must be a positive integer of length 1.
      x Element 1 is not >= 1

---

    Code
      quiet(frame, "srs", n = NA)
    Condition
      Error in `select_sample()`:
      ! Since strata is NULL, n must be a positive integer of length 1.
      x May not be NA

---

    Code
      quiet(frame, "srs", n = sizes, strata = 1)
    Condition
      Error in `select_sample()`:
      ! If strata is not NULL, it must be a vector of character strings of variable names.
      x Must be of type 'character', not 'double'

---

    Code
      quiet(frame, "srs", n = sizes, strata = "region")
    Condition
      Error in `select_sample()`:
      ! If strata is not NULL, all strata variables must be present on the frame.
      x Names must include the elements {'region'}, but is missing elements {'region'}

---

    Code
      quiet(frame, "srs", n = 2, strata = "reg")
    Condition
      Error in `select_sample()`:
      ! Since strata is not NULL, n must be a data frame, data.table, or tibble.
      x Must be of type 'data.frame', not 'double'

---

    Code
      quiet(frame, "srs", n = sizes["reg"], strata = "reg")
    Condition
      Error in `select_sample()`:
      ! Since strata is not NULL, the sample size table, n, must have all strata variables and a column named 'sample_size'.
      x Names must include the elements {'reg','sample_size'}, but is missing elements {'sample_size'}

---

    Code
      quiet(frame, "srs", n = transform(sizes, sample_size = c(1, NA)), strata = "reg")
    Condition
      Error in `select_sample()`:
      ! Since strata is not NULL, each value of sample_size must be a positive, non-missing integer.
      x Contains missing values (element 2)

---

    Code
      quiet(frame, "srs", n = transform(sizes, sample_size = c(1, 1.5)), strata = "reg")
    Condition
      Error in `select_sample()`:
      ! Since strata is not NULL, each value of sample_size must be a positive, non-missing integer.
      x Must be of type 'integerish', but element 2 is not close to an integer

---

    Code
      quiet(frame, "srs", n = sizes[c(1, 1, 2), ], strata = "reg")
    Condition
      Error in `select_sample()`:
      ! There are repeated strata values on the sample size table. Must be unique and no repeats.

---

    Code
      quiet(frame, "srs", n = 2, outall = NA)
    Condition
      Error in `select_sample()`:
      ! outall must be either TRUE or FALSE.
      x May not be NA

---

    Code
      quiet(frame, "srs", n = 2, outall = c(TRUE, FALSE))
    Condition
      Error in `select_sample()`:
      ! outall must be either TRUE or FALSE.
      x Must have length 1

---

    Code
      quiet(frame, "srs", n = 2, outall = "yes")
    Condition
      Error in `select_sample()`:
      ! outall must be either TRUE or FALSE.
      x Must be of type 'logical flag', not 'character'

---

    Code
      quiet(frame, "sys_eq", n = 2, sort_vars = 1, sort_method = "nest")
    Condition
      Error in `select_sample()`:
      ! Since sort_vars is not NULL, it must be a vector of character strings of variable names from the sampling frame.
      x Must be of type 'character', not 'double'

---

    Code
      quiet(frame, "sys_eq", n = 2, sort_vars = "nope", sort_method = "nest")
    Condition
      Error in `select_sample()`:
      ! Since sort_vars is not NULL, all sorting variables must be present on the sampling frame.
      x Names must include the elements {'nope'}, but is missing elements {'nope'}

---

    Code
      quiet(frame, "sys_eq", n = sizes, strata = "reg", sort_vars = "reg",
        sort_method = "nest")
    Condition
      Error in `select_sample()`:
      ! Since sort_vars is not NULL, it must not overlap with the strata variables.
      x Must be disjunct from {'reg'}, but has elements {'reg'}

---

    Code
      quiet(frame, "srs", n = 2, sort_vars = "id", sort_method = "nest")
    Condition
      Error in `select_sample()`:
      ! Since sort_vars is not NULL, sampling method cannot be 'srs'; i.e., sampling method must be either 'sys_eq', 'sys_pps', or 'chromy_pps'.

---

    Code
      quiet(frame, "sys_eq", n = 2, sort_vars = "id", sort_method = "Serpentine")
    Condition
      Error in `select_sample()`:
      ! The sorting method must be one of 'serpentine' or 'nest'.
      x Must be element of set {'serpentine','nest'}, but is 'Serpentine'

---

    Code
      quiet(frame, "sys_eq", n = 2, sort_method = "nest")
    Condition
      Error in `select_sample()`:
      ! Since sort_method is not NULL, sort_vars must also not be NULL.

---

    Code
      quiet(frame, "sys_eq", n = 2, sort_vars = "id")
    Condition
      Error in `select_sample()`:
      ! Since sort_method is NULL, sort_vars must also be NULL.

# select_sample checks n against the number of units before sampling

    Code
      quiet(frame, "srs", n = 6)
    Condition
      Error in `select_sample()`:
      ! The sample size (n = 6) is larger than the number of units on the frame (5). With method 'srs', n cannot exceed the number of units.

---

    Code
      quiet(frame, "sys_pps", n = 6, mos = "mos")
    Condition
      Error in `select_sample()`:
      ! The sample size (n = 6) is larger than the number of units on the frame (5). With method 'sys_pps', n cannot exceed the number of units.

---

    Code
      quiet(frame, "sys_eq", n = sizes, strata = "reg")
    Condition
      Error in `select_sample()`:
      ! The sample size is larger than the number of units on the frame in 2 strata. With method 'sys_eq', n cannot exceed the number of units in a stratum.
      x reg=B: n = 3, but only 2 units
      x reg=C: n = 2, but only 1 unit

# select_sample accepts 'sys' and 'seq_pps' as other names for 'sys_eq' and 'chromy_pps'

    Code
      quiet(frame, "sys", n = 5, mos = "mos")
    Condition
      Error in `select_sample()`:
      ! Since mos is not NULL, sampling method must be either 'sys_pps' or 'chromy_pps'.

---

    Code
      quiet(frame, "seq_pps", n = 5)
    Condition
      Error in `select_sample()`:
      ! Since mos is NULL, sampling method must be either 'srs' or 'sys_eq'.

---

    Code
      quiet(frame, "pps", n = 5)
    Condition
      Error in `select_sample()`:
      ! The sampling method must be one of 'srs', 'sys_eq' (or 'sys'), 'sys_pps', or 'chromy_pps' (or 'seq_pps').
      x Must be element of set {'srs','sys_eq','sys','sys_pps','chromy_pps','seq_pps'}, but is 'pps'

# select_sample reports mistakes in how arguments go together first

    Code
      quiet(frame, "srs", n = bad_sizes, strata = "reg", mos = "mos")
    Condition
      Error in `select_sample()`:
      ! Since mos is not NULL, sampling method must be either 'sys_pps' or 'chromy_pps'.

---

    Code
      quiet(frame, "srs", n = 2, sort_vars = "nope", sort_method = "nest")
    Condition
      Error in `select_sample()`:
      ! Since sort_vars is not NULL, sampling method cannot be 'srs'; i.e., sampling method must be either 'sys_eq', 'sys_pps', or 'chromy_pps'.

---

    Code
      quiet(frame, "sys_eq", n = -1, sort_method = "nest")
    Condition
      Error in `select_sample()`:
      ! Since sort_method is not NULL, sort_vars must also not be NULL.

# select_sample lists the strata that do not match

    Code
      quiet(frame, "srs", n = data.frame(reg = c("A", "C"), sample_size = 1), strata = "reg")
    Condition
      Error in `select_sample()`:
      ! The strata on the frame and on the sample size table, n, must match exactly.
      x On the frame but not in n: reg=B
      x In n but not on the frame: reg=C

---

    Code
      quiet(transform(frame, reg = factor(reg)), "srs", n = data.frame(reg = c("A",
        "B"), sample_size = 1), strata = "reg")
    Condition
      Error in `select_sample()`:
      ! Each strata variable must be the same type on the frame and on the sample size table, n.
      x reg is factor on the frame but character in n

