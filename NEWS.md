# Dev version

* SampleSelectR no longer depends on tidytable or data.table; it now uses base R plus checkmate, rlang, and tibble (so tibbles, including the bundled datasets, print compactly). data.table is now only suggested. Functions now return the same class as their input: a `data.frame` gives a `data.frame`, a tibble gives a tibble, and a `data.table` gives a `data.table`. Previously every function returned a tidytable. Samples are unchanged: the same seed gives the same sample as before. Sampling is also much faster, especially with many strata or large frames: for example, `select_sample()` with 500 strata is about 10 to 20 times faster, and `serp_sort()` and `chromy_pps()` are about 7 to 40 times faster.
* Corrected systematic sampling algorithm start values. [#15](https://github.com/RTIInternational/SampleSelectR/issues/15)
* `sys()` now uses the same selection code as `sys_pps()`, with every unit given the same measure of size, so there is one implementation of systematic selection to maintain. Samples and printed output are unchanged. [#22](https://github.com/RTIInternational/SampleSelectR/issues/22)
* The measure of size (`mos`) for `sys_pps()`, `chromy_pps()`, and `select_sample()` must now be greater than 0 for every unit. Previously a value of 0 was allowed, and `chromy_pps()` could select units with a measure of size of 0 when all expected hits were below 1.
* Added stochastic tests checking that `srs()`, `sys()`, `sys_pps()`, and `chromy_pps()` select units at their expected rates.
* New function `identify_setaside_certainty()` iteratively identifies units with expected hits at or above a threshold (default 1) to set aside as certainty units before PPS sampling. It returns the frame with a certainty flag, a measure of size to use for sampling, and a new strata variable that puts all certainty units in one stratum, along with an updated sample size table for `select_sample()`.
* The `method` and `sort_method` arguments of `select_sample()` are now case-sensitive and must be given in lower case as documented (e.g., `"srs"`, `"serpentine"`). Previously they were converted to lower case, so values such as `"SRS"` or `"Serpentine"` were accepted. The alternative names `"sys"` (for `"sys_eq"`) and `"seq_pps"` (for `"chromy_pps"`) are still accepted for `method` and are now documented.
* Argument checks now use the checkmate package, giving clearer error messages. Some previously accepted invalid inputs are now errors, such as `NA` for `n`, `outall`, or `naorder` in `serp_sort()` (which previously dropped rows with missing sort values). `n` must now be at least 1 in `srs()`, `sys()`, `sys_pps()`, and `chromy_pps()`, and `select_sample()` checks that `n` does not exceed the number of units in each stratum before sampling (except for `"chromy_pps"`).

# SampleSelectR 1.0.0

* Initial major version.

* Sampling methods include SRS, systematic, systematic PPS, and Chromy's PPS

* Sorting includes nest and serpentine

* Allocation methods include proportional, power, Neyman, and optimal

* Example data includes IPEDS, counties, and PUMAs
