## R CMD check results

0 errors | 0 warnings | 0 notes

## Reverse dependencies

There are no reverse dependencies on CRAN.

## Changes in this version

This is a minor release. Notable changes:

* The package no longer depends on tidytable or data.table (data.table is now in Suggests). Functions return the same class as their input.
* A fix to the random start in systematic sampling, `sys()`, so every unit has its intended selection probability.
* A new function, `identify_setaside_certainty()`.

## Method References

References for the sampling methods are given in the Description field: Kalton (1983) <doi:10.4135/9781412984683> for systematic sampling and Chromy (1979) <http://www.asasrms.org/Proceedings/papers/1979_081.pdf> for sequential PPS sampling.

The Chromy (1979) reference is a 1979 American Statistical Association proceedings paper and has no DOI. Its URL uses http rather than https because www.asasrms.org does not present a valid TLS certificate; the http URL resolves without redirect.

There are no published references describing the specific allocation adjustment/rounding algorithms implemented in this package.
