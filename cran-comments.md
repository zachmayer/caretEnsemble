## Test environments
* local M2 mac, R 4.6.2
* R CMD CHECK github actions: mac, windows (R-release)
* R CMD CHECK github actions: linux (R-release, R-devel, R-oldrelease)

## R CMD check results
There were no ERRORs, WARNINGs, or NOTEs

## Reverse dependencies
We ran R CMD check on all 4 reverse dependencies on CRAN with this version: MFF, riskutility, spect and writeAlizer.

 * We saw 0 new problems
 * One example and four tests of riskutility need simPop or clue, which we did not have. They stop with caretEnsemble 4.0.2 too. All tests of `mqs()`, its only function that uses caretEnsemble, pass.

## Changes
This release fixes errors in resampling, stacking and prediction. Several of them gave wrong results without a warning, so results change for some users.

Five calls that used to run now stop:

 * `caretStack()`, `caretEnsemble()` and `predict()` on a `caretList` without new data, if the models were scored on different rows. The result was wrong.
 * `predict()`, if the new data lacks a column that a model was trained on. Some models gave wrong predictions.
 * `caretEnsemble()`, if it is given case weights. It ignored them.
 * `caretStack()`, if its model is a classifier without class probabilities. `predict()` on such a stack already stopped.
 * `predict(se = TRUE)` on a stack, if its bounds would belong to other rows or another outcome than its predictions.
