# Model pipelines: preprocessing fitted on training rows, a learner, and a log1p target wrapper.
#
# fe_fit_pipeline() log-transforms the target for fitting and fe_predict_pipeline() inverts it with expm1,
# so predictions (and therefore every metric) are in US dollars. This is the R counterpart of scikit-learn's
# TransformedTargetRegressor. Needs glmnet, ranger, xgboost, and gbm.

FE_LINEAR_KINDS <- c("ols", "ridge", "lasso", "elasticnet")
FE_TREE_KINDS <- c("rf", "gbm", "xgboost")
FE_THREADS <- 4L

# Settings used when a model is not tuned; tuning (scripts/run_tuning.R) searches around them.
FE_DEFAULT_PARAMS <- list(
  rf = list(num.trees = 300, min.node.size = 3, mtry_frac = 0.5),
  gbm = list(n.trees = 500, interaction.depth = 4, shrinkage = 0.05, n.minobsinnode = 10, bag.fraction = 0.8),
  xgboost = list(nrounds = 500, eta = 0.03, max_depth = 4, subsample = 0.8, colsample_bytree = 0.8, min_child_weight = 3, lambda = 2))

# The feature set with the lowest cross-validated RMSE on log1p price in the feature-engineering results.
fe_choose_feature_set <- function(output_dir, fallback = "E") {
  file <- file.path(output_dir, "feature_engineering", "fe_ablation.csv")
  if (!file.exists(file)) return(fallback)
  ablation <- utils::read.csv(file, colClasses = c(feature_set = "character"))
  ablation <- ablation[ablation$model != "Median price", ]
  ablation$feature_set[which.min(ablation$rmse_log1p)]
}

fe_numeric_columns <- function(feature_set) {
  if (feature_set == "A") FE_RAW_NUMERIC
  else if (feature_set == "E") c(FE_RAW_NUMERIC, FE_ENGINEERED, FE_GEO)
  else c(FE_RAW_NUMERIC, FE_ENGINEERED)
}

# ----------------------------------------------------------------------------- preprocessing
fe_prep_fit <- function(feature_set, train, y, scale) {
  columns <- fe_numeric_columns(feature_set)
  prep <- list(feature_set = feature_set, columns = columns, scale = scale,
               medians = vapply(train[columns], stats::median, numeric(1), na.rm = TRUE))
  if (feature_set %in% c("C", "D", "E")) prep$te <- fe_zip_stats("te", train$zip, y)
  if (feature_set == "D") prep$tier <- fe_tier_fit(train$zip, y)
  prep
}

# With ``y`` (training rows) the ZIP encodings are cross-fitted; without it (new rows) they use the fitted statistics.
fe_prep_matrix <- function(prep, data, y = NULL) {
  X <- as.matrix(data[prep$columns])
  for (j in seq_along(prep$columns)) {
    missing <- is.na(X[, j])
    if (any(missing)) X[missing, j] <- prep$medians[[j]]
  }
  extra <- list()
  if (!is.null(prep$te)) extra$zip_te <- if (is.null(y)) fe_zip_apply(prep$te, data$zip) else fe_zip_crossfit("te", data$zip, y)
  X <- cbind(X, do.call(cbind, extra))
  if (!is.null(prep$tier)) X <- cbind(X, fe_tier_apply(prep$tier, data$zip))
  X
}

fe_scale_apply <- function(prep, X) sweep(sweep(X, 2L, prep$center, "-"), 2L, prep$spread, "/")

# ----------------------------------------------------------------------------- learners
fe_fit_glmnet <- function(X, y, alphas) {
  foldid <- fe_with_seed(0L, sample(rep_len(1:5, nrow(X))))
  best <- NULL
  for (alpha in alphas) {
    cv <- glmnet::cv.glmnet(X, y, alpha = alpha, foldid = foldid, standardize = FALSE)
    score <- min(cv$cvm)
    if (is.null(best) || score < best$score) best <- list(score = score, alpha = alpha, cv = cv)
  }
  list(fit = best$cv$glmnet.fit, lambda = best$cv$lambda.min, alpha = best$alpha)
}

fe_fit_learner <- function(kind, X, y, params = NULL) {
  p <- if (kind %in% names(FE_DEFAULT_PARAMS)) utils::modifyList(FE_DEFAULT_PARAMS[[kind]], as.list(params)) else NULL
  switch(kind,
    ols = {
      beta <- qr.coef(qr(cbind(1, X)), y)
      beta[is.na(beta)] <- 0            # exactly dependent columns get a zero coefficient
      list(beta = beta)
    },
    ridge = fe_fit_glmnet(X, y, 0),
    lasso = fe_fit_glmnet(X, y, 1),
    elasticnet = fe_fit_glmnet(X, y, c(0.1, 0.5, 0.9, 1)),
    rf = ranger::ranger(x = X, y = y, num.trees = p$num.trees, min.node.size = p$min.node.size,
                        mtry = max(1L, floor(p$mtry_frac * ncol(X))), num.threads = FE_THREADS, seed = 0L),
    gbm = fe_with_seed(0L, gbm::gbm.fit(x = as.data.frame(X), y = y, distribution = "gaussian", n.trees = p$n.trees,
                                        interaction.depth = p$interaction.depth, shrinkage = p$shrinkage,
                                        n.minobsinnode = p$n.minobsinnode, bag.fraction = p$bag.fraction,
                                        verbose = FALSE, keep.data = FALSE)),
    xgboost = xgboost::xgb.train(
      params = list(objective = "reg:squarederror", eta = p$eta, max_depth = p$max_depth, subsample = p$subsample,
                    colsample_bytree = p$colsample_bytree, min_child_weight = p$min_child_weight, lambda = p$lambda,
                    tree_method = "hist", nthread = FE_THREADS, seed = 0L),
      data = xgboost::xgb.DMatrix(X, label = y), nrounds = p$nrounds, verbose = 0),
    stop("Unknown model: ", kind))
}

fe_predict_learner <- function(kind, model, X) {
  switch(kind,
    ols = drop(cbind(1, X) %*% model$beta),
    ridge = , lasso = , elasticnet = as.numeric(stats::predict(model$fit, newx = X, s = model$lambda)),
    rf = stats::predict(model, data = X, num.threads = FE_THREADS)$predictions,
    gbm = as.numeric(stats::predict(model, newdata = as.data.frame(X), n.trees = model$n.trees)),
    xgboost = as.numeric(stats::predict(model, X)),
    stop("Unknown model: ", kind))
}

# ----------------------------------------------------------------------------- pipeline
fe_fit_pipeline <- function(kind, feature_set, train, price, params = NULL) {
  y <- log1p(price)
  prep <- fe_prep_fit(feature_set, train, y, scale = kind %in% FE_LINEAR_KINDS)
  X <- fe_prep_matrix(prep, train, y = y)
  if (prep$scale) {     # linear models need inputs on a common scale; statistics come from the training rows
    prep$center <- colMeans(X)
    prep$spread <- sqrt(colMeans(sweep(X, 2L, prep$center, "-")^2))
    prep$spread[prep$spread == 0] <- 1
    X <- fe_scale_apply(prep, X)
  }
  list(kind = kind, prep = prep, model = fe_fit_learner(kind, X, y, params))
}

fe_predict_pipeline <- function(pipeline, data) {
  X <- fe_prep_matrix(pipeline$prep, data)
  if (pipeline$prep$scale) X <- fe_scale_apply(pipeline$prep, X)
  expm1(fe_predict_learner(pipeline$kind, pipeline$model, X))
}

# Fit on ``train`` (outlier band learned from it) and predict ``test``; returns USD predictions and timings.
fe_fit_predict_timed <- function(kind, feature_set, features, price, ppsf, train, test, trim = TRUE, params = NULL) {
  band <- fe_trim_band(ppsf[train])
  fit_rows <- if (trim) train[fe_in_band(ppsf[train], band)] else train
  started <- proc.time()[["elapsed"]]
  pipeline <- fe_fit_pipeline(kind, feature_set, features[fit_rows, , drop = FALSE], price[fit_rows], params)
  fit_seconds <- proc.time()[["elapsed"]] - started
  started <- proc.time()[["elapsed"]]
  pred <- fe_predict_pipeline(pipeline, features[test, , drop = FALSE])
  predict_seconds <- proc.time()[["elapsed"]] - started
  # The clock resolves about a millisecond, so fast predictions are timed over repeated calls.
  repeats <- max(1L, min(50L, floor(0.2 / max(predict_seconds, 1e-4))))
  if (repeats > 1L) {
    started <- proc.time()[["elapsed"]]
    for (i in seq_len(repeats)) fe_predict_pipeline(pipeline, features[test, , drop = FALSE])
    predict_seconds <- (proc.time()[["elapsed"]] - started) / repeats
  }
  list(pred = pred, fit_seconds = fit_seconds, predict_seconds = predict_seconds,
       trimmed = length(train) - length(fit_rows), pipeline = pipeline)
}

# Out-of-fold USD predictions; the band is learned per fold and only removes rows from fitting.
fe_cross_validate <- function(features, price, ppsf, folds, kind, feature_set, trim = TRUE, params = NULL) {
  pred <- numeric(length(price))
  bands <- vector("list", length(folds))
  for (i in seq_along(folds)) {
    fold <- folds[[i]]
    result <- fe_fit_predict_timed(kind, feature_set, features, price, ppsf, fold$train, fold$test, trim, params)
    pred[fold$test] <- result$pred
    band <- fe_trim_band(ppsf[fold$train])
    bands[[i]] <- data.frame(fold = i, train_rows = length(fold$train), trimmed_rows = result$trimmed,
                             band_low = band[1], band_high = band[2])
  }
  list(pred = pred, bands = do.call(rbind, bands))
}
