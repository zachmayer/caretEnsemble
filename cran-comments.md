## Test environments
* local M2 mac, R 4.6.2
* R CMD CHECK github actions: mac, windows (R-release)
* R CMD CHECK github actions: linux (R-release, R-devel, R-oldrelease)

## R CMD check results
There were no ERRORs, WARNINGs, or NOTEs

## Reverse dependencies
We ran R CMD check on all 5 reverse dependencies on CRAN with this version: MFF, riskutility, SLOS, spect and writeAlizer.

 * We saw 0 new problems
 * One example of riskutility needs misc3d, which does not load on our machine (no X11). It stops with caretEnsemble 4.0.2 too. The other examples and the tests pass.

## Changes
This release fixes errors in resampling, stacking and prediction. Several of them gave wrong results without a warning, so results change for some users.

Four calls that used to run now stop:

 * `caretStack()`, `caretEnsemble()` and `predict()` on a `caretList` without new data, if the models were scored on different rows. The result was wrong.
 * `predict()`, if the new data lacks a column that a model was trained on. Some models gave wrong predictions.
 * `caretEnsemble()`, if it is given case weights. It ignored them.
 * `predict(se = TRUE)` on a stack, if its bounds would belong to other rows or another outcome than its predictions.
