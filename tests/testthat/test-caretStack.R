# Load data and create models
utils::data(models.reg)
utils::data(X.reg)
utils::data(Y.reg)
utils::data(models.class)
utils::data(X.class)
utils::data(Y.class)
utils::data(iris)

models_multiclass <- caretList(
  x = iris[, -5L],
  y = iris[, 5L],
  methodList = c("rpart", "glmnet")
)

ens.class <- caretStack(models.class, preProcess = "pca", method = "glm", metric = "ROC")

ens.reg <- caretStack(models.reg, preProcess = "pca", method = "lm")

# Helper functions
expect_all_finite <- function(x) {
  testthat::expect_true(all(vapply(x, function(col) all(is.finite(col)), logical(1L))))
}

######################################################################
testthat::context("caretStack")
######################################################################

testthat::test_that("caretStack creates valid ensemble models", {
  testthat::expect_s3_class(ens.class, "caretStack")
  testthat::expect_s3_class(ens.reg, "caretStack")

  testthat::expect_s3_class(summary(ens.class), "summary.caretStack")
  testthat::expect_s3_class(plot(ens.class), "ggplot")
  testthat::expect_output(print(ens.class), "The following models were ensembled: rf, glm, rpart, treebag")
})

testthat::test_that("predict works for classification and regression ensembles", {
  ens_list <- list(class = ens.class, reg = ens.reg)
  X_list <- list(class = X.class, reg = X.reg)

  for (model_name in names(ens_list)) {
    ens <- ens_list[[model_name]]
    X <- X_list[[model_name]]

    param_grid <- expand.grid(
      se = c(TRUE, FALSE),
      newdata = c(TRUE, FALSE)
    )

    for (i in seq_len(nrow(param_grid))) {
      params <- param_grid[i, ]
      newdata <- if (params$newdata) X[1L:50L, ] else NULL
      expected_rows <- if (params$newdata) 50L else nrow(X)

      pred <- predict(ens, newdata = newdata, se = params$se)
      testthat::expect_s3_class(pred, "data.table")
      testthat::expect_identical(nrow(pred), expected_rows)
      expect_all_finite(pred)
    }
  }
})

testthat::test_that("Classification predictions return correct output", {
  pred.class <- predict(ens.class, X.class, return_class_only = TRUE)
  testthat::expect_s3_class(pred.class, "factor")
  testthat::expect_length(pred.class, nrow(X.class))

  testthat::expect_named(
    predict(ens.class, X.class, se = TRUE, excluded_class_id = 1L),
    c("pred", "lwr", "upr")
  )

  testthat::expect_named(
    predict(ens.class, X.class, se = TRUE, excluded_class_id = 0L),
    c("pred.No", "pred.Yes", "lwr.No", "lwr.Yes", "upr.No", "upr.Yes")
  )
})

testthat::test_that("Regression predictions return correct output", {
  testthat::expect_named(
    predict(ens.reg, X.reg, se = TRUE, excluded_class_id = 0L),
    c("pred", "lwr", "upr")
  )
})

testthat::test_that("Predictions are reproducible", {
  p1 <- predict(ens.class, X.class, se = TRUE, level = 0.8)
  p2 <- predict(ens.class, X.class, se = TRUE, level = 0.8)

  testthat::expect_equivalent(p1, p2)
})

testthat::test_that("caretStack handles missing data correctly", {
  ens.reg.subset <- caretEnsemble::caretStack(models.reg[2L:3L], method = "lm")

  X_reg_na <- X.reg
  X_reg_na[sample.int(nrow(X_reg_na), 20L), "Petal.Length"] <- NA

  pred.reg <- predict(ens.reg.subset, newdata = X_reg_na)
  testthat::expect_identical(nrow(pred.reg), nrow(X_reg_na))
  expect_all_finite(varImp(ens.reg.subset, X_reg_na))
})

testthat::test_that("caretStack handles multiclass problems", {
  meta_model <- caretEnsemble::caretStack(models_multiclass, method = "rpart", excluded_class_id = 4L)
  pred <- predict(meta_model, newdata = iris)
  testthat::expect_identical(nrow(pred), 150L)
  testthat::expect_identical(ncol(pred), 3L)
  expect_all_finite(pred)
})

testthat::test_that("caretStack works with different stacking algorithms", {
  stack_methods <- c("glm", "rf", "gbm", "glmnet")

  for (method in stack_methods) {
    for (model_list in list(models.reg, models.class)) {
      stack <- if (method == "gbm") {
        caretEnsemble::caretStack(model_list, method = method, verbose = FALSE)
      } else {
        caretEnsemble::caretStack(model_list, method = method)
      }

      testthat::expect_s3_class(stack, "caretStack")
      testthat::expect_identical(stack$ens_model$method, method)

      predictions <- predict(stack, newdata = if (identical(model_list, models.reg)) X.reg else X.class)
      testthat::expect_identical(nrow(predictions), nrow(if (identical(model_list, models.reg)) X.reg else X.class))
    }
  }
})

testthat::test_that("caretStack handles custom preprocessing", {
  preprocess <- c("center", "scale", "pca")
  for (model_list in list(models.class, models.reg)) {
    stack <- caretEnsemble::caretStack(model_list, method = "glm", preProcess = preprocess)
    testthat::expect_s3_class(stack, "caretStack")
    testthat::expect_named(stack$ens_model$preProcess$method, c(preprocess, "ignore"))
  }
})

testthat::test_that("caretStack handles custom performance function", {
  custom_summary <- function(data, lev = NULL, model = NULL) {
    c(default = mean(data$obs == data$pred))
  }

  for (model_list in list(models.class, models.reg)) {
    stack <- caretEnsemble::caretStack(
      model_list,
      method = "glm",
      metric = "default",
      trControl = caret::trainControl(method = "cv", number = 3L, summaryFunction = custom_summary)
    )

    testthat::expect_s3_class(stack, "caretStack")
    testthat::expect_true("default" %in% names(stack$ens_model$results))
  }
})

testthat::test_that("caretStack handles new data correctly", {
  set.seed(42L)
  N <- 50L
  idx <- sample.int(nrow(X.reg), N)

  stack_class <- caretStack(
    models.class,
    metric = "ROC",
    method = "rpart",
    new_X = X.class[idx, ],
    new_y = Y.class[idx]
  )

  stack_reg <- caretStack(
    models.reg,
    method = "glm",
    new_X = X.reg[idx, ],
    new_y = Y.reg[idx]
  )

  testthat::expect_s3_class(stack_class, "caretStack")
  testthat::expect_s3_class(stack_reg, "caretStack")

  pred_class <- predict(stack_class, X.class)
  pred_reg <- predict(stack_reg, X.reg)

  testthat::expect_s3_class(pred_class, "data.table")
  testthat::expect_s3_class(pred_reg, "data.table")

  testthat::expect_identical(nrow(pred_class), nrow(X.class))
  testthat::expect_identical(nrow(pred_reg), nrow(X.reg))

  testthat::expect_identical(ncol(pred_class), 2L)
  testthat::expect_identical(ncol(pred_reg), 1L)
})

testthat::test_that("caretStack handles original features correctly", {
  model_stack_1 <- caretStack(
    models.class,
    method = "glmnet",
    new_X = X.class,
    new_y = Y.class,
    original_features = colnames(X.class)
  )

  # Check that the internal variable is correctly set
  testthat::expect_identical(model_stack_1$original_features, colnames(X.class))

  # Check we can predict
  pred_1 <- predict(model_stack_1, newdata = X.class)
  testthat::expect_s3_class(pred_1, "data.table")
  testthat::expect_identical(nrow(pred_1), nrow(X.class))
  expect_all_finite(pred_1)

  # Do not specify original features
  model_stack_2 <- caretStack(
    models.class,
    method = "glmnet",
    new_X = X.class,
    new_y = Y.class,
    original_features = NULL
  )

  # Check that all columns are used
  testthat::expect_null(model_stack_2$original_features, NULL)
})

testthat::test_that("caretStack handles a subset of original features given its names", {
  model_stack <- caretStack(
    models.class,
    method = "glmnet",
    new_X = X.class,
    new_y = Y.class,
    original_features = c("Sepal.Width", "Petal.Length")
  )

  # Check that the internal variable is correctly set
  testthat::expect_identical(model_stack$original_features, c("Sepal.Width", "Petal.Length"))

  # Check we can predict
  pred <- predict(model_stack, newdata = X.class)
  testthat::expect_s3_class(pred, "data.table")
  testthat::expect_identical(nrow(pred), nrow(X.class))
  expect_all_finite(pred)
})

testthat::test_that("We can get variable importance when we use original features", {
  model_stack <- caretStack(
    models.class,
    method = "glmnet",
    new_X = X.class,
    new_y = Y.class,
    original_features = c("Sepal.Width", "Petal.Length")
  )
  imp <- caret::varImp(model_stack, normalize = TRUE, newdata = X.class)

  testthat::expect_named(imp, c("rf", "glm", "rpart", "treebag", "Sepal.Width", "Petal.Length"))
})

testthat::test_that("caretStack coerces lists to caretLists", {
  models <- list(
    models.class[[1L]],
    models.class[[2L]]
  )
  testthat::expect_warning(
    caretStack(models, method = "glm", tuneLength = 1L),
    "Attempting to coerce all.models to a caretList."
  )
})

testthat::test_that("caretStack errors if new_X is provided but not new_y", {
  testthat::expect_error(
    caretStack(models.class, new_X = X.class),
    "Both new_X and new_y must be NULL, or neither."
  )
})

testthat::test_that("caretStack errors if new_y is provided but not new_X", {
  testthat::expect_error(
    caretStack(models.class, new_y = Y.class),
    "Both new_X and new_y must be NULL, or neither."
  )
})

testthat::test_that("caretStack errors if original features is provided, but new_X or newdata is NULL", {
  testthat::expect_error(
    caretStack(models.class, original_features = colnames(X.class)),
    "original_features was specified, but new_X is not provided. Please provide new_X to use original features."
  )

  # Train a model with all original_features
  stack_model <- caretStack(
    models.class,
    new_X = X.class, new_y = Y.class,
    original_features = colnames(X.class)
  )
  # Predict without newdata
  testthat::expect_error(
    predict(stack_model),
    "original_features was specified, but newdata is not provided. Please provide newdata to use original features."
  )
  # Variable importance comes from the data that trained the stack, so it doesn't need newdata
  testthat::expect_named(caret::varImp(stack_model), c(names(models.class), colnames(X.class)))
})

testthat::test_that("caretStack errors when original_features contains non-existent columns", {
  # Train a model with a bad argument value for original_features
  testthat::expect_error(
    caretStack(
      models.class,
      new_X = X.class, new_y = Y.class,
      original_features = c("Sepal.Width", "Petal.Length", "NonExistentColumn1", "NonExistentColumn2")
    ),
    paste0(
      "Not all variables in original_features are present in new_X. Missing columns: ",
      "NonExistentColumn1, NonExistentColumn2."
    )
  )

  # Train a model with all original_features
  stack_model <- caretStack(
    models.class,
    new_X = X.class, new_y = Y.class,
    original_features = colnames(X.class)
  )
  newdata <- X.class
  colnames(newdata) <- c(
    "(Intercept)", "NonExistentColumn1", "NonExistentColumn2", "Petal.Width", "Speciesversicolor", "Speciesvirginica"
  )
  # Predict with bad colnames for newdata
  testthat::expect_error(
    predict(stack_model, newdata = newdata),
    paste0(
      "Not all variables in original_features are present in newdata. Missing columns: ",
      "Sepal.Width, Petal.Length."
    )
  )
  # Calculate variable importance with bad colnames for newdata
  testthat::expect_error(
    caret::varImp(stack_model, newdata = newdata),
    paste0(
      "Not all variables in original_features are present in newdata. Missing columns: ",
      "Sepal.Width, Petal.Length."
    )
  )
})

testthat::test_that("caretStack errors when original features is not a character vector or NULL", {
  testthat::expect_error(
    caretStack(
      models.class,
      new_X = X.class, new_y = Y.class,
      original_features = list("Sepal.Width", "Petal.Length")
    ),
    paste0(
      "original_features must be a character vector with the names of the features to include,",
      " or NULL to not include any features."
    )
  )
})

######################################################################
testthat::context("S3 methods for caretStack")
######################################################################

testthat::test_that("print", {
  for (ens in list(ens.class, ens.reg)) {
    testthat::expect_output(print(ens), "The following models were ensembled: rf, glm, rpart, treebag")
    testthat::expect_output(print(ens), "Linear")
    testthat::expect_output(print(ens), "Resampling: Cross-Validated (5 fold)", fixed = TRUE)
  }
})

testthat::test_that("summary", {
  for (ens in list(ens.class, ens.reg)) {
    s <- summary(ens)
    testthat::expect_s3_class(s, "summary.caretStack")
    testthat::expect_output(print(s), "The following models were ensembled: rf, glm, rpart, treebag")
    testthat::expect_output(print(s), "Model Importance:")
    testthat::expect_output(print(s), "Model accuracy:")
  }
})

testthat::test_that("plot", {
  for (ens in list(ens.class, ens.reg)) {
    p <- plot(ens)
    testthat::expect_s3_class(p, "ggplot")
  }
})

testthat::test_that("dotplot", {
  for (ens in list(ens.class, ens.reg)) {
    p <- lattice::dotplot(ens)
    testthat::expect_s3_class(p, "trellis")
  }
})

testthat::test_that("autoplot", {
  for (ens in list(ens.class, ens.reg)) {
    p <- ggplot2::autoplot(ens, X.reg)
    testthat::expect_s3_class(p, "ggplot")
  }
})

######################################################################
testthat::context("varImp")
######################################################################

testthat::test_that("varImp works for classification and regression", {
  for (ens in list(ens.class, ens.reg)) {
    imp <- caret::varImp(ens)
    testthat::expect_type(imp, "double")
    testthat::expect_named(imp, names(ens$models))
    testthat::expect_equal(sum(imp), 1.0, tolerance = 1e-6)

    imp_new_data <- caret::varImp(ens, if (identical(ens, ens.class)) X.class else X.reg)
    testthat::expect_type(imp_new_data, "double")
    testthat::expect_named(imp_new_data, names(ens$models))
    testthat::expect_equal(sum(imp_new_data), 1.0, tolerance = 1e-6)
    testthat::expect_equal(imp, imp_new_data, tolerance = 0.2)
  }
})

######################################################################
testthat::context("wtd.sd")
######################################################################

testthat::test_that("wtd.sd calculates weighted standard deviation correctly", {
  x <- c(1L, 2L, 3L, 4L, 5L)
  w <- c(1L, 1L, 1L, 1L, 1L)
  testthat::expect_equal(caretEnsemble::wtd.sd(x, w), stats::sd(x), tolerance = 0.001)

  w_uneven <- c(2L, 1L, 1L, 1L, 1L)
  testthat::expect_false(isTRUE(all.equal(caretEnsemble::wtd.sd(x, w_uneven), stats::sd(x))))

  x_na <- c(1L, 2L, NA, 4L, 5L)
  testthat::expect_true(is.na(caretEnsemble::wtd.sd(x_na, w)))
  testthat::expect_equal(caretEnsemble::wtd.sd(x_na, w, na.rm = TRUE), stats::sd(x_na, na.rm = TRUE), tolerance = 1e-10)
  testthat::expect_identical(caretEnsemble::wtd.sd(c(0.1, NA), c(0.1, 1.0), na.rm = TRUE), 0.0) # not Inf, by rounding

  testthat::expect_error(caretEnsemble::wtd.sd(x, w[-1L]), "'x' and 'w' must have the same length")
  testthat::expect_error(caretEnsemble::wtd.sd(c(1L, NA), 1L, na.rm = TRUE), "'x' and 'w' must have the same length")

  x3 <- c(10L, 10L, 10L, 20L)
  w1 <- c(0.1, 0.1, 0.1, 0.7)
  testthat::expect_equal(caretEnsemble::wtd.sd(x3, w = w1), 5.291503, tolerance = 0.001)
  testthat::expect_equal(caretEnsemble::wtd.sd(x3, w = w1 * 100L), caretEnsemble::wtd.sd(x3, w = w1), tolerance = 0.001)
})

######################################################################
testthat::context("set_excluded_class_id")
######################################################################

testthat::test_that("set_excluded_class_id warning if unset", {
  old_ensemble <- ens.class
  old_ensemble$excluded_class_id <- NULL

  is_class <- isClassifier(old_ensemble)
  new_ensemble <- expect_warning(
    set_excluded_class_id(old_ensemble, is_class),
    "No excluded_class_id set. Setting to 1L."
  )

  testthat::expect_identical(new_ensemble$excluded_class_id, 1L)
})

######################################################################
testthat::context("Aggregate resamples")
######################################################################

testthat::test_that("repeated CV gives one prediction per row: the mean of its repeats", {
  set.seed(42L)
  control <- caret::trainControl(method = "repeatedcv", number = 5L, repeats = 3L, savePredictions = "final")
  model <- caret::train(iris[1L:3L], iris$Petal.Width, method = "lm", trControl = control)
  repeats <- tapply(model$pred$pred, model$pred$rowIndex, mean)
  testthat::expect_equal(caretPredict(model)$pred, as.vector(repeats), tolerance = 1e-6)
})

testthat::test_that("caretList handles aggregate_resamples correctly", {
  set.seed(42L)

  xvars <- colnames(iris)[2L:5L]
  yvar <- colnames(iris)[1L]

  repeats <- 5L

  models_agg <- caretList(
    x = iris[, xvars],
    y = iris[, yvar],
    methodList = c("glm", "lm"),
    trControl = caret::trainControl(method = "repeatedcv", number = 5L, repeats = repeats),
    aggregate_resamples = TRUE
  )

  models_no_agg <- caretList(
    x = iris[, xvars],
    y = iris[, yvar],
    methodList = c("glm", "lm"),
    trControl = caret::trainControl(method = "repeatedcv", number = 5L, repeats = repeats),
    aggregate_resamples = FALSE
  )

  # Test stacked predictionswith aggregate_resamples = TRUE
  pred_agg <- predict(models_agg, aggregate_resamples = TRUE)
  pred_no_agg <- predict(models_no_agg, aggregate_resamples = FALSE)

  # Aggregated stacked predictions should have the same number of rows as the input data:
  testthat::expect_identical(nrow(pred_agg), nrow(iris))

  # Non-aggregated stacked predictions should input rows X repeats rows
  testthat::expect_identical(nrow(pred_no_agg), nrow(iris) * repeats)

  # Both stacks should have one column per model
  testthat::expect_identical(ncol(pred_agg), 2L)
  testthat::expect_identical(ncol(pred_no_agg), 2L)
})

testthat::test_that("caretStack keeps one outcome per unaggregated prediction", {
  set.seed(42L)
  y <- iris$Petal.Width
  models <- caretList(
    iris[1L:3L], y, methodList = "lm", aggregate_resamples = FALSE,
    trControl = caret::trainControl(method = "repeatedcv", number = 3L, repeats = 2L)
  )
  stack <- caretStack(models, method = "lm", aggregate_resamples = FALSE)
  testthat::expect_identical(extractBestPreds(stack$ens_model)$obs, rep(y, each = 2L))

  # Both predictions of a row are in the same fold: no fold is scored on rows it was trained on
  rows <- rep(seq_along(y), each = 2L)
  for (fold in stack$ens_model$control$index) {
    testthat::expect_length(intersect(rows[fold], rows[-fold]), 0L)
  }
})

testthat::test_that("prediction keeps the name of a single original feature", {
  set.seed(42L)
  x <- iris[1L:3L]
  y <- iris$Petal.Width
  models <- caretList(x[1L:2L], y, methodList = "lm")
  stack <- caretStack(models, x, y, method = "lm", original_features = "Petal.Length")
  inputs <- cbind(predict(models, x), x["Petal.Length"])
  expected <- unname(predict(stack$ens_model, inputs))
  for (dat in list(x, as.matrix(x), data.table::as.data.table(x))) {
    testthat::expect_identical(predict(stack, dat)$pred, expected)
  }
})

testthat::test_that("prediction bounds use both tails of the normal distribution", {
  spread <- apply(predict(models.reg, X.reg), 1L, wtd.sd, w = caret::varImp(ens.reg))
  p <- predict(ens.reg, X.reg, se = TRUE, level = 0.95)
  testthat::expect_equal(p$upr - p$pred, stats::qnorm(0.975) * spread, tolerance = 1e-10)
  testthat::expect_equal(p$pred - p$lwr, stats::qnorm(0.975) * spread, tolerance = 1e-10)
})

testthat::test_that("prediction bounds compare the models class by class", {
  x <- iris[1L:4L]
  for (y in list(iris$Species, factor(iris$Species == "virginica", labels = c("no", "yes")))) {
    set.seed(42L)
    models <- caretList(x, y, methodList = c("lda", "rpart"), tuneLength = 3L)
    ens <- caretEnsemble(models)
    imp <- varImp(ens)
    model_weights <- tapply(imp, sub("_.*", "", names(imp)), sum)
    p <- predict(ens, x, se = TRUE)
    for (class in levels(y)) {
      probs <- vapply(models, function(m) predict(m, x, type = "prob")[[class]], numeric(nrow(x)))
      spread <- stats::qnorm(0.975) * apply(probs, 1L, wtd.sd, w = model_weights[names(models)])
      pred <- p[[paste0("pred.", class)]]
      testthat::expect_equal(p[[paste0("upr.", class)]] - pred, spread, tolerance = 1e-10)
      testthat::expect_equal(pred - p[[paste0("lwr.", class)]], spread, tolerance = 1e-10)
    }
  }
})

testthat::test_that("prediction bounds have no width if the models agree", {
  x <- iris[1L:3L]
  set.seed(42L)
  models <- caretList(x, iris$Species, tuneList = list(a = caretModelSpec("lda"), b = caretModelSpec("lda")))
  stacks <- list(
    caretEnsemble(models),
    caretEnsemble(models[1L]),
    caretStack(models, x, iris$Species, method = "knn", original_features = "Sepal.Width")
  )
  for (stack in stacks) {
    p <- as.matrix(predict(stack, x, se = TRUE))
    width <- p[, startsWith(colnames(p), "upr")] - p[, startsWith(colnames(p), "lwr")]
    testthat::expect_equal(max(abs(width)), 0.0)
  }

  # Models that predict classes can't disagree about a number
  stack <- caretStack(models, x, iris$Petal.Width, method = "knn")
  testthat::expect_error(predict(stack, x, se = TRUE), "don't predict the outcome")
})

testthat::test_that("prediction bounds without new data belong to the row of the prediction", {
  x <- iris[1L:3L]
  y <- iris$Petal.Width
  set.seed(42L)
  models <- caretList(x, y, methodList = c("lm", "knn"), tuneLength = 1L)
  split <- caret::trainControl("LGOCV", number = 1L, savePredictions = "final")
  stack <- caretStack(models, method = "lm", trControl = split)
  p <- predict(stack, se = TRUE)

  # For two models, the spread is proportional to the gap between them
  gap <- abs(predict(models)$lm - predict(models)$knn)[extractBestPreds(stack$ens_model)$rowIndex]
  testthat::expect_lt(nrow(p), nrow(x))
  ratio <- (p$upr - p$pred) / gap
  testthat::expect_equal(ratio, rep(ratio[1L], nrow(p)), tolerance = 1e-10)

  stack <- caretStack(models, x, y, method = "lm")
  testthat::expect_error(predict(stack, se = TRUE), "provide newdata")
})

testthat::test_that("prediction bounds of a row don't depend on the other rows", {
  p <- predict(ens.reg, X.reg, se = TRUE)
  testthat::expect_equal(predict(ens.reg, X.reg[7L, , drop = FALSE], se = TRUE), p[7L], tolerance = 1e-10)
})

testthat::test_that("a stack can be trained if a model lacks a prediction", {
  models <- models.reg[c("glm", "rpart")]
  models$glm$pred$pred[7L] <- NA
  testthat::expect_named(varImp(caretStack(models, method = "lm")), names(models))
})

testthat::test_that("a stack can be trained if it can't predict a row with a missing value", {
  svm <- caret::getModelInfo("lm", regex = FALSE)[["lm"]]
  svm$predict <- function(modelFit, newdata, submodels = NULL) {
    stopifnot(!anyNA(newdata)) # kernlab's do the same
    stats::predict(modelFit, newdata)
  }
  x <- iris[1L:3L]
  models <- caretList(x[2L:3L], iris$Petal.Width, methodList = c("lm", "knn"))
  x$Sepal.Length[7L] <- NA
  stack <- suppressWarnings( # caret warns about the fold with that row
    caretStack(models, new_X = x, new_y = iris$Petal.Width, method = svm, original_features = "Sepal.Length")
  )
  expect_all_finite(varImp(stack))
})

testthat::test_that("a stack can be trained if original features are missing", {
  x <- iris[1L:3L]
  models <- caretList(x["Petal.Length"], iris$Petal.Width, methodList = c("lm", "knn"))
  x$Sepal.Length[c(TRUE, FALSE)] <- NA
  x$Sepal.Width[c(FALSE, TRUE)] <- NA
  x[1L, ] <- iris[1L, 1L:3L] # So one row is complete
  stack <- caretStack(
    models,
    new_X = x,
    new_y = iris$Petal.Width,
    method = "lm",
    preProcess = "medianImpute",
    original_features = c("Sepal.Length", "Sepal.Width")
  )
  testthat::expect_gt(varImp(stack)[["knn"]], 0.5) # From that row alone, all four would be equal
})

testthat::test_that("stacks saved by an earlier version still work", {
  old <- ens.reg
  old[c("importance", "rows")] <- NULL
  testthat::expect_named(summary(old)$imp, names(models.reg))
  expect_all_finite(predict(old, X.reg, se = TRUE))
  testthat::expect_s3_class(ggplot2::autoplot(old, X.reg), "ggplot")

  # One with original features needs its importance from the new data
  old <- caretStack(models.reg, X.reg, Y.reg, method = "lm", original_features = "Sepal.Width")
  old[c("importance", "rows")] <- NULL
  expect_all_finite(predict(old, X.reg, se = TRUE))
})

testthat::test_that("autoplot pairs each residual with its own row", {
  set.seed(42L)
  split <- caret::trainControl("LGOCV", number = 1L)
  models <- caretList(iris[1L:3L], iris$Petal.Width, methodList = c("lm", "knn"), tuneLength = 1L, trControl = split)
  p <- ggplot2::autoplot(caretStack(models, method = "lm"), iris, xvars = c("Petal.Width", "Sepal.Width"))
  residuals <- p[[3L]][[1L]]$data
  testthat::expect_identical(residuals$Petal.Width, residuals$obs) # The outcome is in the training data too

  # The disagreement is plotted at the median of the models: the mean, if there are two
  testthat::expect_equal(p[[2L]][[2L]]$data$yhat, rowMeans(predict(models)), tolerance = 1e-10)
})

testthat::test_that("models scored on different rows can't be stacked", {
  x <- iris[1L:3L]
  y <- iris$Petal.Width
  for (method in c("boot", "LGOCV")) { # boot also scores another number of rows for each model
    ctrl <- caret::trainControl(method = method, number = 1L, savePredictions = "final")
    set.seed(42L)
    models <- c(
      caret::train(x, y, method = "lm", trControl = ctrl),
      caret::train(x, y, method = "knn", tuneLength = 1L, trControl = ctrl)
    )
    testthat::expect_error(caretStack(models, method = "lm"), "scored on different rows")
    testthat::expect_error(predict(models), "scored on different rows")
  }

  # Those rows don't matter to a stack that is trained on new data
  stack <- caretStack(models, new_X = x, new_y = y, method = "lm")
  testthat::expect_named(varImp(stack), names(models))
})
