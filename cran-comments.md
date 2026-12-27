## Test environments
* local M2 mac, R 4.6.2
* R CMD CHECK github actions: mac, windows (R-release)
* R CMD CHECK github actions: linux (R-release, R-devel, R-oldrelease)

## R CMD check results
There were no ERRORs, WARNINGs, or NOTEs

## Reverse dependencies
We ran R CMD check on all 5 reverse dependencies on CRAN with this version: MFF, riskutility, SLOS, spect and writeAlizer.

 * We saw 0 new problems
 * We failed to check 0 packages

## Changes
This release fixes errors in resampling, stacking and prediction. Several of them gave wrong results without a warning, so results change for some users.

`caretEnsemble()` now stops if it is given case weights, which it used to ignore.
