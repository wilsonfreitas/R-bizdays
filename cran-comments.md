## R CMD check results

0 errors | 0 warnings | 0 notes

* Checked locally on Linux (R release) with `devtools::check(remote = TRUE, manual = TRUE)`
  and on win-builder (R-devel).

## Reverse dependencies

We checked 3 reverse dependencies (GetTDData, metrosp, rb3), comparing R CMD check
results across CRAN and dev versions of this package.

* We saw 0 new problems
* We failed to check 0 packages

GetTDData and rb3 were checked with revdepcheck. metrosp (bizdays in Suggests) could
not be set up by revdepcheck, so it was checked by hand with R CMD check against the
dev version: Status OK.
