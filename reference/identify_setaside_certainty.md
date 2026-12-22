# Identify certainty units to set aside before PPS sampling

In probability proportional to size (PPS) sampling, a unit whose measure
of size (MOS) is large relative to the rest of its stratum can have an
expected number of hits of 1 or more. A common practice is to set these
units aside and select them with certainty, then select the rest of the
sample from the remaining units. Because removing a unit changes the
expected hits of the units left behind, the process is iterative: within
each stratum, the expected hits are recomputed among the remaining units
with the remaining sample size, any unit at or above `threshold` is set
aside, and this repeats until no new units are set aside.

## Usage

``` r
identify_setaside_certainty(
  frame,
  n,
  mos,
  strata = NULL,
  threshold = 1,
  certainty_label = "Certainty",
  flag_var = "Certainty",
  mos_var = "CertaintyMOS",
  strata_var = "CertaintyStratum"
)
```

## Arguments

- frame:

  A `data.frame`, `tibble`, or `data.table` containing the sampling
  frame.

- n:

  The sample size. If `strata` is NULL, a single positive integer. If
  `strata` is not NULL, a data frame with one row per stratum, the
  `strata` variables, and a column named `sample_size`, as in
  [`select_sample()`](https://rtiinternational.github.io/SampleSelectR/reference/select_sample.md).

- mos:

  A character string naming the measure of size variable on the frame.
  Must be numeric, non-missing, and greater than 0.

- strata:

  A vector of character strings naming the strata variables on the
  frame. Default is NULL (no stratification).

- threshold:

  A single positive number. Units with expected hits at or above
  `threshold` are set aside as certainty units. Default is 1.

- certainty_label:

  A character string: the value of `strata_var` for certainty units.
  Must not match any existing stratum. Default is `"Certainty"`.

- flag_var, mos_var, strata_var:

  Character strings: the names of the new columns for the certainty
  flag, the measure of size to use for sampling, and the new strata.
  Must not already be on the frame. Defaults are `"Certainty"`,
  `"CertaintyMOS"`, and `"CertaintyStratum"`.

## Value

A list with two elements:

- frame:

  The frame, in the same class as the input (`data.frame`, `tibble`, or
  `data.table`), with the original columns plus three new columns (names
  shown are the defaults):

  Certainty

  :   TRUE if the unit is set aside as a certainty unit, FALSE
      otherwise.

  CertaintyMOS

  :   The measure of size to use for sampling: the original `mos` for
      non-certainty units and 1 for certainty units.

  CertaintyStratum

  :   The new stratum: `certainty_label` for certainty units. For
      non-certainty units, the original stratum values (joined with
      `"_"` if there are several strata variables), or `"Noncertainty"`
      if `strata` is NULL. A character variable, unless every strata
      variable is a factor: then it is a factor with `certainty_label`
      as the first level, followed by the original levels (one strata
      variable) or by the combinations of levels on the frame in level
      order (several strata variables).

- n:

  A sample size table, in the same class as `frame`, with columns
  `strata_var` and `sample_size`. Non-certainty strata have their sample
  size reduced by the number of certainty units set aside from them, and
  the certainty stratum's sample size is the number of certainty units.
  Strata with no units left are dropped, and the certainty stratum is
  included only if there are certainty units. If the new strata variable
  is a factor, this column is a factor with the same levels, and the
  rows are in level order.

## Details

Certainty units are placed in a single new stratum, labeled
`certainty_label`, so the output can be passed directly to
[`select_sample()`](https://rtiinternational.github.io/SampleSelectR/reference/select_sample.md)
using `strata_var` as the strata and `mos_var` as the measure of size.
In the certainty stratum, every unit has a `mos_var` value of 1 and the
sample size equals the number of units, so every certainty unit is
selected exactly once with a sampling weight of 1.

## Examples

``` r
# Stratified: set aside large counties in each region
sizes <- data.frame(
  Region = c("Northeast", "Midwest", "South", "West"),
  sample_size = 50
)
setaside <- identify_setaside_certainty(
  county_2023,
  n = sizes,
  mos = "Pop_Tot",
  strata = "Region"
)
#> Stratum: Northeast
#> --Certainty units set aside: 9; remaining sample size: 41
#> Stratum: Midwest
#> --Certainty units set aside: 3; remaining sample size: 47
#> Stratum: South
#> --Certainty units set aside: 3; remaining sample size: 47
#> Stratum: West
#> --Certainty units set aside: 13; remaining sample size: 37
setaside$n
#> # A tibble: 5 × 2
#>   CertaintyStratum sample_size
#>   <fct>                  <dbl>
#> 1 Certainty                 28
#> 2 Northeast                 41
#> 3 Midwest                   47
#> 4 South                     47
#> 5 West                      37

# Select the sample using the new strata and measure of size
samp <- select_sample(
  setaside$frame,
  method = "sys_pps",
  n = setaside$n,
  strata = "CertaintyStratum",
  mos = "CertaintyMOS"
)
#> No sorting variables are provided so frame is assumed to be already sorted for systematic sampling.
#> Stratum: CertaintyStratum = South
#> --Frame size: 1419
#> --Sample size: 47
#> --Sampling interval (k): 2501772.78723404
#> --Random start (r): 371581.536877417
#> Stratum: CertaintyStratum = West
#> --Frame size: 436
#> --Sample size: 37
#> --Sampling interval (k): 1112952.48648649
#> --Random start (r): 162387.294067033
#> You are sampling 28 observations from a frame with 28 rows in stratum CertaintyStratum = Certainty
#> Stratum: CertaintyStratum = Certainty
#> --Frame size: 28
#> --Sample size: 28
#> --Sampling interval (k): 1
#> --Random start (r): 0.0911435063462704
#> Stratum: CertaintyStratum = Northeast
#> --Frame size: 209
#> --Sample size: 41
#> --Sampling interval (k): 1020472.26829268
#> --Random start (r): 857446.881063011
#> Stratum: CertaintyStratum = Midwest
#> --Frame size: 1052
#> --Sample size: 47
#> --Sampling interval (k): 1289505.08510638
#> --Random start (r): 1239465.82134031
```
