# Dev version

* Corrected systematic sampling algorithm start values. [#15](https://github.com/RTIInternational/SampleSelectR/issues/15)
* The measure of size (`mos`) for `sys_pps()`, `chromy_pps()`, and `select_sample()` must now be greater than 0 for every unit. Previously a value of 0 was allowed, and `chromy_pps()` could select units with a measure of size of 0 when all expected hits were below 1.
* Added stochastic tests checking that `srs()`, `sys()`, `sys_pps()`, and `chromy_pps()` select units at their expected rates.
* New function `identify_setaside_certainty()` iteratively identifies units with expected hits at or above a threshold (default 1) to set aside as certainty units before PPS sampling. It returns the frame with a certainty flag, a measure of size to use for sampling, and a new strata variable that puts all certainty units in one stratum, along with an updated sample size table for `select_sample()`.

# SampleSelectR 1.0.0

* Initial major version.

* Sampling methods include SRS, systematic, systematic PPS, and Chromy's PPS

* Sorting includes nest and serpentine

* Allocation methods include proportional, power, Neyman, and optimal

* Example data includes IPEDS, counties, and PUMAs
