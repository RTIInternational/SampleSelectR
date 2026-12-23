# invalid inputs give errors

    Code
      quiet(as.list(frame), n = 1, mos = "mos")
    Condition
      Error in `identify_setaside_certainty()`:
      ! Assertion on 'frame' failed: Must be of type 'data.frame', not 'list'.

---

    Code
      quiet(frame, n = 1, mos = "nope")
    Condition
      Error in `identify_setaside_certainty()`:
      ! There is no column on the frame named 'nope' to use as the measure of size (`mos`).
      x Names must include the elements {'nope'}, but is missing elements {'nope'}

---

    Code
      quiet(transform(frame, mos = c(0, 1, 2, 3)), n = 1, mos = "mos")
    Condition
      Error in `identify_setaside_certainty()`:
      ! The measure of size column 'mos' must be numeric, with no missing values, and greater than 0 for every unit.
      x Element 1 is not > 0

---

    Code
      quiet(frame, n = 1.5, mos = "mos")
    Condition
      Error in `identify_setaside_certainty()`:
      ! Since strata is NULL, n must be a positive integer of length 1.
      x Must be of type 'single integerish value', not 'double'

---

    Code
      quiet(frame, n = 5, mos = "mos")
    Condition
      Error in `identify_setaside_certainty()`:
      ! Sample size (5) is greater than the number of units (4) in stratum Noncertainty.

---

    Code
      quiet(frame, n = 1, mos = "mos", threshold = 0)
    Condition
      Error in `identify_setaside_certainty()`:
      ! `threshold` must be a single positive number.
      x Element 1 is not > 0

---

    Code
      quiet(frame, n = 1, mos = "mos", strata = "nope")
    Condition
      Error in `identify_setaside_certainty()`:
      ! If strata is not NULL, all strata variables must be present on the frame.
      x Names must include the elements {'nope'}, but is missing elements {'nope'}

---

    Code
      quiet(frame, n = 1, mos = "mos", strata = "region")
    Condition
      Error in `identify_setaside_certainty()`:
      ! Since strata is not NULL, n must be a data frame, data.table, or tibble.
      x Must be of type 'data.frame', not 'double'

---

    Code
      quiet(frame, n = sizes[1, ], mos = "mos", strata = "region")
    Condition
      Error in `identify_setaside_certainty()`:
      ! The strata on the frame and on the sample size table, n, must match exactly.
      x On the frame but not in n: B

---

    Code
      quiet(frame, n = sizes[c(1, 1, 2), ], mos = "mos", strata = "region")
    Condition
      Error in `identify_setaside_certainty()`:
      ! There are repeated strata values on the sample size table. Must be unique and no repeats.

---

    Code
      quiet(transform(frame, Certainty = 1), n = 1, mos = "mos")
    Condition
      Error in `identify_setaside_certainty()`:
      ! The frame already has a column named 'Certainty'. Rename or remove it, or choose other names with `flag_var`, `mos_var`, or `strata_var`.

---

    Code
      quiet(transform(frame, region = c("Certainty", "Certainty", "B", "B")), n = data.frame(
        region = c("Certainty", "B"), sample_size = 1), mos = "mos", strata = "region")
    Condition
      Error in `identify_setaside_certainty()`:
      ! A stratum is labeled 'Certainty', which is the label for certainty units. Choose another label with `certainty_label`.

---

    Code
      quiet(data.frame(mos = c(1, 1)), n = 1, mos = "mos", threshold = 0.5)
    Condition
      Error in `identify_setaside_certainty()`:
      ! In stratum Noncertainty, 2 certainty units were set aside but the sample size is 1. Use a larger `threshold` or sample size.

# invalid names give errors

    Code
      quiet(frame, n = 1, mos = "mos", flag_var = "")
    Condition
      Error in `identify_setaside_certainty()`:
      ! `flag_var` must be a single non-empty character string.
      x All elements must have at least 1 characters, but element 1 has 0 characters

---

    Code
      quiet(frame, n = 1, mos = "mos", certainty_label = NA_character_)
    Condition
      Error in `identify_setaside_certainty()`:
      ! `certainty_label` must be a single non-empty character string.
      x May not be NA

---

    Code
      quiet(frame, n = 1, mos = "mos", mos_var = "Certainty")
    Condition
      Error in `identify_setaside_certainty()`:
      ! `flag_var`, `mos_var`, and `strata_var` must all be different.

---

    Code
      quiet(frame, n = 1, mos = "mos", strata_var = "id")
    Condition
      Error in `identify_setaside_certainty()`:
      ! The frame already has a column named 'id'. Rename or remove it, or choose other names with `flag_var`, `mos_var`, or `strata_var`.

---

    Code
      quiet(frame, n = 1, mos = "mos", certainty_label = "Noncertainty")
    Condition
      Error in `identify_setaside_certainty()`:
      ! A stratum is labeled 'Noncertainty', which is the label for certainty units. Choose another label with `certainty_label`.

# strata values that join to the same label give an error

    Code
      suppressMessages(identify_setaside_certainty(frame, n = sizes, mos = "mos",
        strata = c("a", "b")))
    Condition
      Error in `identify_setaside_certainty()`:
      ! Joining the strata values with "_" gives the same label for different strata. Combine the strata into one variable before calling this function.

# an unused factor level matching the certainty label gives an error

    Code
      suppressMessages(identify_setaside_certainty(frame, n = sizes, mos = "mos",
        strata = "region"))
    Condition
      Error in `identify_setaside_certainty()`:
      ! A stratum is labeled 'Certainty', which is the label for certainty units. Choose another label with `certainty_label`.

# identify_setaside_certainty errors name the function and list mismatched strata

    Code
      suppressMessages(identify_setaside_certainty(frame, n = data.frame(region = c(
        "A", "C"), sample_size = 1), mos = "mos", strata = "region"))
    Condition
      Error in `identify_setaside_certainty()`:
      ! The strata on the frame and on the sample size table, n, must match exactly.
      x On the frame but not in n: B
      x In n but not on the frame: C

---

    Code
      suppressMessages(identify_setaside_certainty(data.frame(mos = c(1, 1)), n = 1,
      mos = "mos", threshold = 0.5))
    Condition
      Error in `identify_setaside_certainty()`:
      ! In stratum Noncertainty, 2 certainty units were set aside but the sample size is 1. Use a larger `threshold` or sample size.

