# chromy_pps requires a measure of size greater than 0

    Code
      chromy_pps(frame, 2, mos = "mos")
    Condition
      Error in `chromy_pps()`:
      ! The measure of size column 'mos' must be numeric, with no missing values, and greater than 0 for every unit.
      x Element 2 is not > 0

# chromy_inner reports a non-whole exphits sum clearly

    Code
      chromy_inner(c(0.5, 0.4, 1))
    Condition
      Error in `chromy_inner()`:
      ! The expected hits (exphits) must add up to a whole number, the sample size, but they add up to 1.9.
      i This is an internal error that was detected in the SampleSelectR package.
        Please report it at <https://github.com/RTIInternational/SampleSelectR/issues> with a reprex (<https://tidyverse.org/help/>) and the full backtrace.

---

    Code
      chromy_inner(c(-0.5, 1.5, 1))
    Condition
      Error in `chromy_inner()`:
      ! The expected hits (exphits) must be non-negative numbers.
      x Element 1 is not >= 0
      i This is an internal error that was detected in the SampleSelectR package.
        Please report it at <https://github.com/RTIInternational/SampleSelectR/issues> with a reprex (<https://tidyverse.org/help/>) and the full backtrace.

# chromy_inner failures are reported as internal errors

    Code
      chromy_inner(c(0.5, 0.4, 1))
    Condition
      Error in `chromy_inner()`:
      ! The expected hits (exphits) must add up to a whole number, the sample size, but they add up to 1.9.
      i This is an internal error that was detected in the SampleSelectR package.
        Please report it at <https://github.com/RTIInternational/SampleSelectR/issues> with a reprex (<https://tidyverse.org/help/>) and the full backtrace.

