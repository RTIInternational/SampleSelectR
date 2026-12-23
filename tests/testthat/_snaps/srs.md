# sampling functions give clear errors that name the function called

    Code
      srs(as.list(frame), 2)
    Condition
      Error in `srs()`:
      ! The frame must be a data frame, data.table, or tibble.
      x Must be of type 'data.frame', not 'list'

---

    Code
      sys(frame[0, ], 2)
    Condition
      Error in `sys()`:
      ! The sampling frame must have at least one row.
      x Must have at least 1 rows, but has 0 rows

---

    Code
      srs(frame, 5)
    Condition
      Error in `srs()`:
      ! `n` must be a single whole number, at least 1 and no larger than the number of units on the frame (4).
      x Element 1 is not <= 4

---

    Code
      sys(frame, 2.5)
    Condition
      Error in `sys()`:
      ! `n` must be a single whole number, at least 1 and no larger than the number of units on the frame (4).
      x Must be of type 'single integerish value', not 'double'

---

    Code
      chromy_pps(frame, NA, mos = "mos")
    Condition
      Error in `chromy_pps()`:
      ! `n` must be a single whole number, at least 1.
      x May not be NA

---

    Code
      chromy_pps(frame, -1, mos = "mos")
    Condition
      Error in `chromy_pps()`:
      ! `n` must be a single whole number, at least 1.
      x Element 1 is not >= 1

---

    Code
      chromy_pps(frame, 0, mos = "mos")
    Condition
      Error in `chromy_pps()`:
      ! `n` must be a single whole number, at least 1.
      x Element 1 is not >= 1

---

    Code
      srs(frame, 0)
    Condition
      Error in `srs()`:
      ! `n` must be a single whole number, at least 1 and no larger than the number of units on the frame (4).
      x Element 1 is not >= 1

---

    Code
      sys_pps(frame, 2, mos = "mos", outall = NA)
    Condition
      Error in `sys_pps()`:
      ! `outall` must be either TRUE or FALSE.
      x May not be NA

---

    Code
      sys(frame, 5)
    Condition
      Error in `sys()`:
      ! `n` must be a single whole number, at least 1 and no larger than the number of units on the frame (4).
      x Element 1 is not <= 4

---

    Code
      sys_pps(frame, 5, mos = "mos")
    Condition
      Error in `sys_pps()`:
      ! `n` must be a single whole number, at least 1 and no larger than the number of units on the frame (4).
      x Element 1 is not <= 4

---

    Code
      chromy_pps(frame, 2, mos = "mos", outall = "yes")
    Condition
      Error in `chromy_pps()`:
      ! `outall` must be either TRUE or FALSE.
      x Must be of type 'logical flag', not 'character'

