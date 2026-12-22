#!/usr/bin/env Rscript
# Split the data, cross-validate and test several model families, and write CSVs for the report.
# Output goes to <output>/modeling/. Needs glmnet, ranger, xgboost, and gbm. Run scripts/run_eda.R afterwards.
script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (!length(script_arg)) stop("Run this entry point using Rscript.")
project_root <- dirname(dirname(normalizePath(sub("^--file=", "", script_arg[[1]]), mustWork = TRUE)))
for (file in c("data.R", "features.R", "models.R")) source(file.path(project_root, "R", file))

MODELS <- data.frame(
  model = c("ols", "ridge", "lasso", "elasticnet", "rf", "gbm", "xgboost"),
  label = c("Linear regression (OLS)", "Ridge", "Lasso", "Elastic net", "Random forest", "Gradient boosting (gbm)", "XGBoost"),
  family = c("Linear", "Linear, L2 penalty", "Linear, L1 penalty", "Linear, L1 + L2 penalty", "Bagged trees", "Boosting", "Boosting"),
  scaled = c("yes", "yes", "yes", "yes", "no", "no", "no"),
  tuning = c("None", "Penalty strength chosen by 5-fold CV inside each fit", "Penalty strength chosen by 5-fold CV inside each fit",
             "Strength and L1 share chosen by 5-fold CV inside each fit",
             "Fixed: 300 trees, at least 3 rows per leaf, half the features per split",
             "Fixed: 500 trees, depth 4, learning rate 0.05, 80% row sampling",
             "Fixed: 500 trees, depth 4, learning rate 0.03"),
  stringsAsFactors = FALSE)
CV_METRICS <- c("rmse_usd", "mae_usd", "r2_usd", "mape_pct", "medae_usd")

evaluate_scenario <- function(scenario, features, price, ppsf, groups, train, test, repeats) {
  folds <- fe_repeated_group_folds(groups[train], 5L, repeats)
  cv_rows <- list()
  test_rows <- list()
  for (m in seq_len(nrow(MODELS))) {
    kind <- MODELS$model[m]
    scores <- NULL
    fit_times <- numeric()
    predict_times <- numeric()
    for (fold in folds) {
      inner_train <- train[fold$train]
      inner_test <- train[fold$test]
      result <- fe_fit_predict_timed(kind, FEATURE_SET, features, price, ppsf, inner_train, inner_test)
      scores <- rbind(scores, fe_metrics(price[inner_test], result$pred))
      fit_times <- c(fit_times, result$fit_seconds)
      predict_times <- c(predict_times, result$predict_seconds)
    }
    row <- data.frame(scenario = scenario, model = kind, n_folds = length(folds), stringsAsFactors = FALSE)
    for (metric in CV_METRICS) {
      row[[paste0(metric, "_mean")]] <- mean(scores[, metric])
      row[[paste0(metric, "_std")]] <- stats::sd(scores[, metric])
    }
    row$fit_seconds_mean <- mean(fit_times)
    row$fit_seconds_std <- stats::sd(fit_times)
    row$predict_seconds_mean <- mean(predict_times)
    cv_rows[[m]] <- row
    final <- fe_fit_predict_timed(kind, FEATURE_SET, features, price, ppsf, train, test)
    scored <- fe_metrics(price[test], final$pred)
    keep <- price[test] < max(price[test])
    test_rows[[m]] <- data.frame(
      scenario = scenario, model = kind, as.list(scored[CV_METRICS]), train_seconds = final$fit_seconds, predict_seconds = final$predict_seconds,
      predict_ms_per_1000 = 1000 * 1000 * final$predict_seconds / length(test), test_rows = length(test), trimmed_rows = final$trimmed,
      r2_usd_without_largest_sale = unname(fe_metrics(price[test][keep], final$pred[keep])["r2_usd"]), stringsAsFactors = FALSE)
    cat(sprintf("%-6s %-26s CV MedAE $%s  test MedAE $%s  train %.2fs  predict %.3fs\n", scenario, MODELS$label[m],
                formatC(row$medae_usd_mean, format = "d", big.mark = ","), formatC(scored[["medae_usd"]], format = "d", big.mark = ","),
                final$fit_seconds, final$predict_seconds))
  }
  list(cv = do.call(rbind, cv_rows), test = do.call(rbind, test_rows))
}

main <- function(args) {
  data_path <- file.path(project_root, "data.csv")
  output_dir <- file.path(project_root, "outputs")
  seed <- 42L
  repeats <- 3L
  if (length(args) %% 2 != 0) stop("Options require a value.")
  for (i in 2L * seq_len(length(args) / 2) - 1L) {
    switch(args[[i]], "--data" = data_path <- args[[i + 1L]], "--output" = output_dir <- args[[i + 1L]],
           "--seed" = seed <- as.integer(args[[i + 1L]]), "--repeats" = repeats <- as.integer(args[[i + 1L]]),
           stop("Unknown option: ", args[[i]]))
  }
  FEATURE_SET <<- fe_choose_feature_set(output_dir)
  out <- file.path(output_dir, "modeling")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  write_csv <- function(frame, name) write.csv(frame, file.path(out, name), row.names = FALSE)

  loaded <- read_housing_data(data_path)
  records <- loaded$data
  features <- fe_features(records)
  price <- records$price
  ppsf <- price / records$sqft_living
  groups <- records$property_id
  days <- records$sale_date

  random <- fe_holdout_split(groups, 0.2, seed)
  timed <- fe_time_split(records$sale_date, 0.2)
  shared <- sum(groups[timed$test] %in% groups[timed$train])
  iso <- function(x) format(x, "%Y-%m-%d")
  design <- data.frame(
    key = c("seed", "cv_splits", "cv_repeats", "feature_set", "feature_set_label", "r_version", "random_train_rows", "random_test_rows",
            "time_train_rows", "time_test_rows", "time_cut_day", "time_train_start", "time_train_end", "time_test_start", "time_test_end",
            "time_test_rows_sharing_property_with_train", "first_sale", "last_sale", "random_test_max_price", "time_test_max_price", "time_train_max_price"),
    value = c(seed, 5, repeats, FEATURE_SET, FE_FEATURE_SETS[[FEATURE_SET]], as.character(getRversion()), length(random$train), length(random$test),
              length(timed$train), length(timed$test), iso(timed$cut_day), iso(min(days[timed$train])), iso(max(days[timed$train])),
              iso(min(days[timed$test])), iso(max(days[timed$test])), shared, iso(min(days)), iso(max(days)),
              max(price[random$test]), max(price[timed$test]), max(price[timed$train])),
    stringsAsFactors = FALSE)
  write_csv(design, "ev_design.csv")
  write_csv(MODELS, "ev_models.csv")

  random_result <- evaluate_scenario("random", features, price, ppsf, groups, random$train, random$test, repeats)
  time_result <- evaluate_scenario("time", features, price, ppsf, groups, timed$train, timed$test, repeats)
  write_csv(rbind(random_result$cv, time_result$cv), "ev_cv.csv")
  write_csv(rbind(random_result$test, time_result$test), "ev_test.csv")
  cat("wrote", out, "\n")
  invisible(NULL)
}

main(commandArgs(trailingOnly = TRUE))
