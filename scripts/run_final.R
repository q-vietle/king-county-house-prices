#!/usr/bin/env Rscript
# Final model: diagnostics on the test rows, learning curve, feature importance, and SHAP values.
# The model is the tree model with the lowest tuned cross-validated RMSE on log1p price (scripts/run_tuning.R).
# Importance and SHAP come from the tuned XGBoost model (tree SHAP is exact for it). Writes CSVs to <output>/final/.
script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (!length(script_arg)) stop("Run this entry point using Rscript.")
project_root <- dirname(dirname(normalizePath(sub("^--file=", "", script_arg[[1]]), mustWork = TRUE)))
for (file in c("data.R", "features.R", "models.R")) source(file.path(project_root, "R", file))

read_params <- function(best, kind) {
  rows <- best[best$model == kind, ]
  setNames(as.list(rows$tuned), rows$parameter)
}

shap_values <- function(model, X) {
  contrib <- stats::predict(model, X, predcontrib = TRUE)
  contrib <- as.matrix(contrib)
  last <- ncol(contrib)     # the last column is the bias term (named BIAS or (Intercept) depending on the version)
  list(shap = contrib[, -last, drop = FALSE], bias = contrib[1, last])
}

main <- function(args) {
  data_path <- file.path(project_root, "data.csv")
  output_dir <- file.path(project_root, "outputs")
  seed <- 42L
  if (length(args) %% 2 != 0) stop("Options require a value.")
  for (i in 2L * seq_len(length(args) / 2) - 1L) {
    switch(args[[i]], "--data" = data_path <- args[[i + 1L]], "--output" = output_dir <- args[[i + 1L]],
           "--seed" = seed <- as.integer(args[[i + 1L]]), stop("Unknown option: ", args[[i]]))
  }
  tune_dir <- file.path(output_dir, "tuning")
  if (!file.exists(file.path(tune_dir, "tune_best.csv"))) stop("Run scripts/run_tuning.R first.")
  best <- utils::read.csv(file.path(tune_dir, "tune_best.csv"))
  compare <- utils::read.csv(file.path(tune_dir, "tune_compare.csv"))
  feature_set <- fe_choose_feature_set(output_dir)
  out <- file.path(output_dir, "final")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  write_csv <- function(frame, name) write.csv(frame, file.path(out, name), row.names = FALSE)

  tuned <- compare[compare$version == "tuned", ]
  kind <- tuned$model[which.min(tuned$cv_rmse_log1p)]
  params <- read_params(best, kind)
  cat("final model:", kind, " feature set:", feature_set, "\n")

  records <- read_housing_data(data_path)$data
  features <- fe_features(records)
  price <- records$price
  ppsf <- price / records$sqft_living
  groups <- records$property_id
  split <- fe_holdout_split(groups, 0.2, seed)
  train <- split$train
  test <- split$test
  band <- fe_trim_band(ppsf[train])
  fit_rows <- train[fe_in_band(ppsf[train], band)]

  # ---- diagnostics on the test rows
  pipeline <- fe_fit_pipeline(kind, feature_set, features[fit_rows, , drop = FALSE], price[fit_rows], params)
  predicted <- fe_predict_pipeline(pipeline, features[test, , drop = FALSE])
  actual <- price[test]
  pct_error <- 100 * (predicted - actual) / actual
  predictions <- data.frame(row_id = records$row_id[test], zipcode = records$zipcode[test], grade = records$grade[test],
                            waterfront = records$waterfront[test], sale_date = format(records$sale_date[test], "%Y-%m-%d"),
                            sqft_living = records$sqft_living[test], price = actual, predicted = predicted,
                            residual = predicted - actual, pct_error = pct_error, abs_pct_error = abs(pct_error))
  write_csv(predictions, "final_predictions.csv")
  baseline <- rep(stats::median(price[train]), length(test))
  metrics <- rbind(data.frame(model = "Median price", as.list(fe_metrics(actual, baseline)), stringsAsFactors = FALSE),
                   data.frame(model = kind, as.list(fe_metrics(actual, predicted)), stringsAsFactors = FALSE))
  write_csv(metrics, "final_metrics.csv")

  decile <- cut(rank(actual, ties.method = "first"), breaks = quantile(rank(actual, ties.method = "first"), 0:10 / 10), include.lowest = TRUE, labels = FALSE)
  segment_rows <- function(variable, level, mask) {
    data.frame(variable = variable, level = level, n = sum(mask), price_low = min(actual[mask]), price_high = max(actual[mask]),
               mdape_pct = stats::median(abs(pct_error[mask])), bias_pct = stats::median(pct_error[mask]),
               within20_pct = 100 * mean(abs(pct_error[mask]) <= 20), stringsAsFactors = FALSE)
  }
  segments <- do.call(rbind, c(
    lapply(1:10, function(d) segment_rows("price_decile", as.character(d), decile == d)),
    lapply(sort(unique(records$grade[test])), function(g) if (sum(records$grade[test] == g) >= 20) segment_rows("grade", as.character(g), records$grade[test] == g)),
    lapply(c(0, 1), function(w) if (sum(records$waterfront[test] == w) >= 20) segment_rows("waterfront", as.character(w), records$waterfront[test] == w))))
  write_csv(segments, "final_segments.csv")

  # ---- learning curve: fit on growing shares of the training properties, score on the test rows
  fractions <- c(0.1, 0.2, 0.3, 0.5, 0.7, 0.85, 1)
  repeats <- 3L
  train_groups <- unique(groups[train])
  curve <- list()
  for (f in fractions) {
    for (rep in seq_len(repeats)) {
      chosen <- if (f >= 1) train_groups else fe_with_seed(seed + rep, sample(train_groups, round(f * length(train_groups))))
      rows <- train[groups[train] %in% chosen]
      rows <- rows[fe_in_band(ppsf[rows], band)]
      pl <- fe_fit_pipeline(kind, feature_set, features[rows, , drop = FALSE], price[rows], params)
      p_fit <- fe_predict_pipeline(pl, features[rows, , drop = FALSE])
      p_test <- fe_predict_pipeline(pl, features[test, , drop = FALSE])
      m_fit <- fe_metrics(price[rows], p_fit)
      m_test <- fe_metrics(actual, p_test)
      curve[[length(curve) + 1L]] <- data.frame(fraction = f, repeat_id = rep, train_rows = length(rows),
                                                train_rmse_log1p = m_fit[["rmse_log1p"]], test_rmse_log1p = m_test[["rmse_log1p"]],
                                                train_medae_usd = m_fit[["medae_usd"]], test_medae_usd = m_test[["medae_usd"]])
    }
    cat("learning curve fraction", f, "done\n")
  }
  curve <- do.call(rbind, curve)
  write_csv(aggregate(cbind(train_rows, train_rmse_log1p, test_rmse_log1p, train_medae_usd, test_medae_usd) ~ fraction, curve, mean), "final_learning_curve.csv")
  spread <- aggregate(cbind(test_rmse_log1p, test_medae_usd) ~ fraction, curve, stats::sd)
  names(spread)[-1] <- c("test_rmse_log1p_sd", "test_medae_usd_sd")
  lc <- read.csv(file.path(out, "final_learning_curve.csv"))
  write_csv(merge(lc, spread, by = "fraction"), "final_learning_curve.csv")

  # ---- importance and SHAP from the tuned XGBoost model
  xgb_params <- read_params(best, "xgboost")
  xgb_pipeline <- if (kind == "xgboost") pipeline else fe_fit_pipeline("xgboost", feature_set, features[fit_rows, , drop = FALSE], price[fit_rows], xgb_params)
  X_test <- fe_prep_matrix(xgb_pipeline$prep, features[test, , drop = FALSE])
  gain <- as.data.frame(xgboost::xgb.importance(model = xgb_pipeline$model))
  sv <- shap_values(xgb_pipeline$model, X_test)
  margin <- as.numeric(stats::predict(xgb_pipeline$model, X_test))
  shap_check <- max(abs(rowSums(sv$shap) + sv$bias - margin))
  mean_abs <- colMeans(abs(sv$shap))
  summary_table <- data.frame(feature = names(mean_abs), mean_abs_shap = unname(mean_abs), stringsAsFactors = FALSE)
  summary_table$share_pct <- 100 * summary_table$mean_abs_shap / sum(summary_table$mean_abs_shap)
  summary_table$gain_pct <- 100 * gain$Gain[match(summary_table$feature, gain$Feature)]
  summary_table$gain_pct[is.na(summary_table$gain_pct)] <- 0
  summary_table <- summary_table[order(-summary_table$mean_abs_shap), ]
  write_csv(summary_table, "final_shap_summary.csv")
  sample_rows <- fe_with_seed(seed, sample(nrow(X_test), min(1500L, nrow(X_test))))
  value_rank <- apply(X_test, 2L, function(v) if (length(unique(v)) > 1L) (rank(v, ties.method = "average") - 1) / (length(v) - 1) else rep(0.5, length(v)))
  points <- do.call(rbind, lapply(colnames(sv$shap), function(feature) data.frame(
    feature = feature, row = sample_rows, value = X_test[sample_rows, feature], value_rank = value_rank[sample_rows, feature],
    shap = sv$shap[sample_rows, feature], stringsAsFactors = FALSE)))
  write_csv(points, "final_shap_points.csv")

  write_csv(data.frame(
    key = c("final_model", "feature_set", "feature_set_label", "params", "train_rows", "fit_rows", "test_rows", "interpretation_model",
            "shap_rows", "shap_bias_log1p", "shap_additivity_max_error", "learning_curve_repeats", "seed", "r_version", "xgboost_version"),
    value = c(kind, feature_set, FE_FEATURE_SETS[[feature_set]], paste(names(params), unlist(params), sep = "=", collapse = "; "), length(train),
              length(fit_rows), length(test), "xgboost", nrow(X_test), sv$bias, shap_check, repeats, seed, as.character(getRversion()),
              as.character(utils::packageVersion("xgboost"))), stringsAsFactors = FALSE), "final_meta.csv")
  cat(sprintf("test MdAPE %.1f%%  SHAP additivity error %.2e\n", stats::median(abs(pct_error)), shap_check))
  cat("wrote", out, "\n")
  invisible(NULL)
}

main(commandArgs(trailingOnly = TRUE))
