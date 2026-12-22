# SampleSelectR 1.1.0

## Breaking changes

* `sys()` and `select_sample(method = "sys_eq")` now draw the random start from [1, k + 1) instead of [1, k), so every unit has the intended selection probability of n / N. Previously the last unit in each sampling interval could never be the starting unit. As a result, the same seed can give a different systematic sample than in version 1.0.0 (#15).

* All functions now return the same class as their input: a `data.frame` gives a `data.frame`, a tibble gives a tibble, and a `data.table` gives a `data.table`. Previously every function returned a tidytable, so code that relies on data.table or tidytable behavior of the results may need to convert them first. Row names of a `data.frame` input are reset in the output.

* The `method` and `sort_method` arguments of `select_sample()` are now case-sensitive and must be given in lower case as documented (e.g., `"srs"`, `"serpentine"`). Previously values such as `"SRS"` or `"Serpentine"` were accepted.

* The measure of size (`mos`) for `sys_pps()`, `chromy_pps()`, and `select_sample()` must now be greater than 0 for every unit. Previously a value of 0 was allowed, and `chromy_pps()` could select units with a measure of size of 0 when all expected hits were below 1.

* Some other previously accepted invalid inputs are now errors: `NA` for `n` or `outall`, `NA` for `naorder` in `serp_sort()` (which previously dropped rows with missing sort values), and `n` less than 1 in `srs()`, `sys()`, `sys_pps()`, and `chromy_pps()`.

## New features

* New `identify_setaside_certainty()` iteratively identifies units with expected hits at or above a threshold (default 1) to set aside as certainty units before PPS sampling. It returns the frame with a certainty flag, a measure of size to use for sampling, and a new strata variable that puts all certainty units in one stratum, along with an updated sample size table for `select_sample()`.

* The alternative method names `"sys"` (for `"sys_eq"`) and `"seq_pps"` (for `"chromy_pps"`) in `select_sample()` are now documented.

## Minor improvements and bug fixes

* SampleSelectR no longer depends on tidytable or data.table. It now uses base R plus checkmate, rlang, and tibble, and data.table is only suggested. Apart from the `sys()` fix above, the same seed gives the same sample as in version 1.0.0.

* Sampling is much faster, especially with many strata or large frames. For example, `select_sample()` with 500 strata is about 10 to 20 times faster, and `serp_sort()` and `chromy_pps()` are about 7 to 40 times faster.

* Error messages are clearer: argument checks now use the checkmate package and name the problem argument and value. `select_sample()` now checks that `n` does not exceed the number of units in each stratum before sampling (except for `"chromy_pps"`).

* `sys()` documentation no longer lists the NumberHits and ExpectedHits columns, which it does not create.

# SampleSelectR 1.0.0

* Initial major version.

* Sampling methods include SRS, systematic, systematic PPS, and Chromy's PPS

* Sorting includes nest and serpentine

* Allocation methods include proportional, power, Neyman, and optimal

* Example data includes IPEDS, counties, and PUMAs
