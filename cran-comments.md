## Test environments
* local M2 mac, R 4.6.2
* R CMD CHECK github actions: mac (R-release), windows (R-release, R-devel)
* R CMD CHECK github actions: linux (R-release, R-devel, R-oldrelease)

## R CMD check results
There were no ERRORs, WARNINGs, or NOTEs

## Reverse dependencies
We ran R CMD check on all 5 reverse dependencies on CRAN with this version: MFF, riskutility, SLOS, spect and writeAlizer.

 * We saw 0 new problems
 * One example of riskutility needs misc3d, which does not load on our machine (no X11). It stops with caretEnsemble 4.0.2 too. The other examples and the tests pass.

## Changes
This release fixes errors in resampling, stacking and prediction. Several of them gave wrong results without a warning, so results change for some users.

Three calls that used to run now stop:

 * `caretStack()` and `caretEnsemble()`, if the models were scored on different rows. The result was wrong.
 * `caretEnsemble()`, if it is given case weights. It ignored them.
 * `predict(se = TRUE)` on a stack, if its bounds would belong to other rows or another outcome than its predictions.
