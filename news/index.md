# Changelog

## caretEnsemble 4.1.0

Version 4.0.2 could give wrong results without a warning, so this
release changes results. Refit your saved stacks to get every fix.

### Major Changes

- [`caretStack()`](http://zachmayer.github.io/caretEnsemble/reference/caretStack.md)
  and
  [`caretEnsemble()`](http://zachmayer.github.io/caretEnsemble/reference/caretEnsemble.md)
  now stop if the models were scored on different rows, and so does
  [`predict()`](https://rdrr.io/r/stats/predict.html) for a `caretList`
  without `newdata`. That can happen if you train them one by one,
  e.g. with `LGOCV`. Scripts that used to run may stop here: their
  results were wrong. Train the models together with
  [`caretList()`](http://zachmayer.github.io/caretEnsemble/reference/caretList.md),
  or give each the same `trainControl(index = ...)`.
- [`caretEnsemble()`](http://zachmayer.github.io/caretEnsemble/reference/caretEnsemble.md)
  now stops if you pass case `weights`. It used to ignore them.
  [`caretStack()`](http://zachmayer.github.io/caretEnsemble/reference/caretStack.md)
  accepts weights if its model does.
- The option `aggregate_resamples` is gone from
  [`caretList()`](http://zachmayer.github.io/caretEnsemble/reference/caretList.md),
  [`caretStack()`](http://zachmayer.github.io/caretEnsemble/reference/caretStack.md)
  and [`predict()`](https://rdrr.io/r/stats/predict.html). If resampling
  scored a row more than once, the stack and
  [`predict()`](https://rdrr.io/r/stats/predict.html) always use the
  mean of its predictions, as they did by default. Remove the option
  from your code: [`predict()`](https://rdrr.io/r/stats/predict.html)
  and some models ignore it now, others stop.
- [`caretStack()`](http://zachmayer.github.io/caretEnsemble/reference/caretStack.md)
  now stops if its model is a classifier that gives no class
  probabilities. [`predict()`](https://rdrr.io/r/stats/predict.html) on
  such a stack already stopped.
- [`caretList()`](http://zachmayer.github.io/caretEnsemble/reference/caretList.md)
  now draws one set of resamples for all models if `trControl` has no
  `index`. A refit with the same seed can give other numbers than
  before.
- [`summary()`](https://rdrr.io/r/base/summary.html),
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html), `autoplot()`
  and
  [`extractMetric()`](http://zachmayer.github.io/caretEnsemble/reference/extractMetric.md)
  now label each model with its name in the `caretList` (e.g. the names
  given in `tuneList`), rather than its caret method
  ([\#443](https://github.com/zachmayer/caretEnsemble/issues/443)). Code
  that looks up `model_name` may need the new names.

### Bug Fixes

- [`predict()`](https://rdrr.io/r/stats/predict.html) now matches the
  columns of new data by name. If they came in another order than in
  training, `glmnet`, `xgbTree`, `gbm`, `knn`, SVMs and some other
  models gave wrong predictions. Models fit with a formula were not
  affected.
  [`permutationImportance()`](http://zachmayer.github.io/caretEnsemble/reference/permutationImportance.md)
  now matches by name too.
- [`predict()`](https://rdrr.io/r/stats/predict.html) now stops if a
  training column is missing from the new data, or its name is
  misspelled. `gbm`, SVMs and some other models could give wrong
  predictions instead.
- A model’s own `x`, `data` or `tuneGrid` in `tuneList` now replaces the
  one given to
  [`caretList()`](http://zachmayer.github.io/caretEnsemble/reference/caretList.md)
  by name. The two data frames were merged: a model with its own `x` was
  also trained on the columns of the shared `x`.
- [`caretEnsemble()`](http://zachmayer.github.io/caretEnsemble/reference/caretEnsemble.md)
  no longer predicts `NaN` for a row if every class gets 0 from the
  models chosen for it. The classes then get equal probabilities.
- [`caretStack()`](http://zachmayer.github.io/caretEnsemble/reference/caretStack.md)
  and
  [`caretEnsemble()`](http://zachmayer.github.io/caretEnsemble/reference/caretEnsemble.md)
  no longer pair predictions with the wrong outcomes. This happened to
  models trained with `LGOCV` (always for a single split), a small
  bootstrap, or a variant of either. Refit such stacks, unless your
  `trainControl()` had an `index`.
- [`defaultControl()`](http://zachmayer.github.io/caretEnsemble/reference/defaultControl.md)
  now uses the resampling `method` you ask for. Any method other than
  `"cv"` got the folds of ordinary CV. With `"timeslice"`, models were
  scored on rows they had been trained on.
- Formula fits now draw their folds from the rows used in training. If
  you imputed missing values with `na.action = "na.pass"`, some rows
  were left out of every training fold. `subset`, or a function as
  `na.action`, could stop the fit.
- `predict(se = TRUE)` now gives bounds for the `level` you ask for. At
  the default level of 0.95, they widen from 1.645 to 1.96 standard
  deviations on either side.
- `predict(se = TRUE)` now measures how much the models disagree about
  each class. It mixed the probabilities of different classes and
  counted original features as models, so even identical models seemed
  to disagree. This affected
  [`caretEnsemble()`](http://zachmayer.github.io/caretEnsemble/reference/caretEnsemble.md)
  for classes,
  [`caretStack()`](http://zachmayer.github.io/caretEnsemble/reference/caretStack.md)
  with three or more classes or no excluded class, and stacks with
  original features. The bounds show disagreement; they are not 95%
  prediction intervals.
- `predict(se = TRUE)` now gives a row the same bounds alone and in any
  batch. It weighs the models by their importance, which is now worked
  out once, when the stack is trained, instead of anew on each batch, so
  training takes longer, above all with many original features.
  [`summary()`](https://rdrr.io/r/base/summary.html), and `varImp()`
  without `newdata`, show the same importance.
- Without `newdata`, `predict(se = TRUE)` could give a prediction the
  bounds of another row, for example if the stack’s own `trControl` was
  `LGOCV`. This is fixed, but a stack trained on `new_X`, or saved by an
  earlier version, now needs `newdata`. `predict(se = TRUE)` also stops
  if the models don’t predict the outcome of the stack.
- `autoplot()` now plots each residual against its own row of
  `training_data`. After `LGOCV`, `"timeslice"` or a small bootstrap, it
  took other rows. Its panel “Model Disagreement” now shows the median
  fitted value of the models, instead of the first model’s.
- [`wtd.sd()`](http://zachmayer.github.io/caretEnsemble/reference/wtd.sd.md)
  with `na.rm = TRUE` no longer counts the weights of missing values.
- [`predict()`](https://rdrr.io/r/stats/predict.html) now works for a
  `caretStack` with a single original feature, instead of stopping.
- [`caretList()`](http://zachmayer.github.io/caretEnsemble/reference/caretList.md)
  now works with `method = "none"` in the training control, instead of
  stopping.

### Improvements

- `Suggests` no longer lists 13 developer tools, so
  `install.packages("caretEnsemble", dependencies = TRUE)` installs
  about 50 packages fewer.

## caretEnsemble 4.0.2

CRAN release: 2026-07-01

### New Features

- Add option to keep resamples for each repeated fold in `caretStack`
  and `caretList`, rather than aggregating to one resample per row in
  the original data. This can give your stacking model more variance to
  work with, but can lead to a lot more issues with aligning predictions
  from different models, particularly ones that use different resampling
  strategies.
- Add an option to include original features from the raw data in the
  stack, if stacking on a new dataset rather than on stacked
  predictions.
- Add
  [`plot_variable_importance()`](http://zachmayer.github.io/caretEnsemble/reference/plot_variable_importance.md)
  to visualize variable importance for `caretStack` and `caretEnsemble`
  models.

## caretEnsemble 4.0.1

CRAN release: 2024-09-12

### Improvements

- Added `aggregate_resamples` option to `caretStack` and related
  functions to control whether resamples are aggregated.
- Speed up the example for `autoplot` so it runs in \<1 second on most
  platforms.

## caretEnsemble 4.0.0

CRAN release: 2024-08-17

### Major Changes

- Multiclass support! `caretList`, `caretStack`, and `caretEnsemble`.
- The greedy optimizer is back! `caretEnsemble` now uses a greedy
  optimizer by default. This optimizer can never be worse than the worst
  single model. `caretStack` still supports all caret models, including
  `glm`.

### Internal Changes

- Refactored some internals for scalability (e.g. `data.table` for
  predictions, trim some un-needed data by default).
- Moved all the S3 methods to `caretStack`, which now supports `print`,
  `summary`, `plot`, `dotplot`, and `autoplot`. `caretEnsemble` inherits
  from `caretStack`, and therefore also supports all of these methods.
- Allow ensembling of mixed lists of classification and regression
  models.
- Allow ensemble of models with different resampling strategies, so long
  as they were trained on the same data.
- Allow transfer learning for ensembling models trained on different
  datasets.
- Added permutation importance as the default importance method for
  `caretLists` and `caretStacks`.
- Add a default `trainControl` constructor to make it easier to build
  good controls for training `caretLists` for stacking with
  `caretStack`.
- Expanded test coverage to 100%.
- Sped up test suite (unit tests now run in 20 seconds).
- Delinted codebase: now conforms with all available linters save the
  object name linter.
- Added a makefile for easier local package development.
- Fixed badges in the readme.
- Added a pkgdown site.
- Switched to GitHub Actions (from Travis) for CI.
- Internal refactoring, optimization, and bug fixes.

## caretEnsemble 2.0.3

CRAN release: 2023-09-20

### Bug Fixes

- Fix broken package documentation with new roxygen2.
- Replace deprecated linters with the new versions.

## caretEnsemble 2.0.2

CRAN release: 2023-02-09

### Bug Fixes

- Fix broken tests on r-devel.

## caretEnsemble 2.0.1

CRAN release: 2019-12-12

### Minor Fixes

- Minor fixes to support R 4.0.

## caretEnsemble 2.0.0

CRAN release: 2016-02-07

### Major Changes

- `caretEnsemble` now inherits from `caretStack`.
- Removed the optimizers and now use a `glm` for `caretEnsemble`
  (optimizers will be added back as `caret.train` models in a future
  release).
- Cleaned up namespace (all dependencies are explicit imports, rather
  than implicit imports or dependencies).
- Removed S3 functions that are not really S3 functions (e.g. `autoplot`
  and `fortify`). We will either make those true S3 classes, or inherit
  from the packages that define them in a future release.
- Fixed the build on Travis and locally.

## caretEnsemble 1.0.5

### Improvements

- Change output for predict functions to better align with other predict
  methods in R (`predict.caretEnsemble` and `predict.caretStack`).
- Update documentation for predict methods to better explain the model
  disagreement calculation.
- Speed and memory improvements by switching to `data.table` for some
  internals.
- Modified the formula for a weighted standard deviation in the model
  disagreement calculation.

## caretEnsemble 1.0 - First CRAN release

### Introduction

- `caretEnsemble` is a new package for making ensembles of
  [caret](https://CRAN.R-project.org/package=caret/) models.
