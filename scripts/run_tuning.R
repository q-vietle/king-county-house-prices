#!/usr/bin/env Rscript
# Random-search tuning of the three tree models (random forest, gbm, XGBoost) on the training rows of the random split.
# Candidates are scored by 5-fold cross-validation grouped by property; the test rows are used only once at the end,
# to compare each tuned model with its default settings. Writes CSVs to <output>/tuning/.
# Needs glmnet, ranger, xgboost, and gbm. Run scripts/run_final.R and scripts/run_eda.R afterwards.
script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (!length(script_arg)) stop("Run this entry point using Rscript.")
project_root <- dirname(dirname(normalizePath(sub("^--file=", "", script_arg[[1]]), mustWork = TRUE)))
for (file in c("data.R", "features.R", "models.R")) source(file.path(project_root, "R", file))

TUNED_MODELS <- c("rf", "gbm", "xgboost")
MODEL_LABELS <- c(rf = "Random forest", gbm = "Gradient boosting (gbm)", xgboost = "XGBoost")

# One random draw from each model's search space (values are drawn from short lists so results are easy to read).
draw_params <- function(kind) {
  pick <- function(values) values[sample.int(length(values), 1L)]
  switch(kind,
    rf = list(num.trees = pick(c(300, 500)), min.node.size = pick(c(1, 3, 5, 10)), mtry_frac = pick(c(0.3, 0.4, 0.5, 0.7, 0.9))),
    gbm = list(n.trees = pick(c(300, 500, 800)), interaction.depth = pick(3:7), shrinkage = pick(c(0.02, 0.03, 0.05, 0.08)),
               n.minobsinnode = pick(c(5, 10, 20)), bag.fraction = pick(c(0.6, 0.7, 0.8, 1))),
    xgboost = list(nrounds = pick(c(300, 500, 800)), eta = pick(c(0.02, 0.03, 0.05, 0.08, 0.1)), max_depth = pick(3:8),
                   subsample = pick(c(0.6, 0.7, 0.8, 1)), colsample_bytree = pick(c(0.5, 0.7, 0.8, 1)),
                   min_child_weight = pick(c(1, 3, 5, 10)), lambda = pick(c(0.5, 1, 2, 5, 10))))
}
params_text <- function(p) paste(names(p), unlist(p), sep = "=", collapse = "; ")

main <- function(args) {
  data_path <- file.path(project_root, "data.csv")
  output_dir <- file.path(project_root, "outputs")
  seed <- 42L
  trials <- 20L
  if (length(args) %% 2 != 0) stop("Options require a value.")
  for (i in 2L * seq_len(length(args) / 2) - 1L) {
    switch(args[[i]], "--data" = data_path <- args[[i + 1L]], "--output" = output_dir <- args[[i + 1L]],
           "--seed" = seed <- as.integer(args[[i + 1L]]), "--trials" = trials <- as.integer(args[[i + 1L]]),
           stop("Unknown option: ", args[[i]]))
  }
  feature_set <- fe_choose_feature_set(output_dir)
  out <- file.path(output_dir, "tuning")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  write_csv <- function(frame, name) write.csv(frame, file.path(out, name), row.names = FALSE)

  records <- read_housing_data(data_path)$data
  features <- fe_features(records)
  price <- records$price
  ppsf <- price / records$sqft_living
  groups <- records$property_id
  split <- fe_holdout_split(groups, 0.2, seed)
  train <- split$train
  test <- split$test
  f_train <- features[train, , drop = FALSE]
  p_train <- price[train]
  q_train <- ppsf[train]
  folds <- fe_group_folds(groups[train], 5L)

  score_config <- function(kind, params) {
    started <- proc.time()[["elapsed"]]
    oof <- fe_cross_validate(f_train, p_train, q_train, folds, kind, feature_set, TRUE, params)$pred
    m <- fe_metrics(p_train, oof)
    list(rmse_log1p = m[["rmse_log1p"]], medae_usd = m[["medae_usd"]], mdape_pct = m[["mdape_pct"]],
         seconds = proc.time()[["elapsed"]] - started)
  }

  history <- list()
  best_rows <- list()
  compare <- list()
  for (kind in TUNED_MODELS) {
    candidates <- c(list(FE_DEFAULT_PARAMS[[kind]]), lapply(seq_len(trials), function(t) fe_with_seed(seed * 1000L + t, draw_params(kind))))
    scores <- lapply(candidates, function(p) score_config(kind, p))
    rmse <- vapply(scores, `[[`, numeric(1), "rmse_log1p")
    best <- which.min(rmse)
    best_so_far <- cummin(rmse)
    history[[kind]] <- data.frame(
      model = kind, trial = seq_along(candidates) - 1L, is_default = seq_along(candidates) == 1L, params = vapply(candidates, params_text, ""),
      cv_rmse_log1p = rmse, cv_medae_usd = vapply(scores, `[[`, numeric(1), "medae_usd"), cv_mdape_pct = vapply(scores, `[[`, numeric(1), "mdape_pct"),
      seconds = vapply(scores, `[[`, numeric(1), "seconds"), best_so_far = best_so_far, is_best = seq_along(candidates) == best)
    cat(sprintf("%-8s default CV RMSE log1p %.4f, best %.4f (trial %d)\n", kind, rmse[1], rmse[best], best - 1L))
    best_params <- candidates[[best]]
    best_rows[[kind]] <- data.frame(model = kind, parameter = names(best_params), tuned = unlist(best_params),
                                    default = unlist(FE_DEFAULT_PARAMS[[kind]][names(best_params)]), row.names = NULL)
    versions <- list(default = FE_DEFAULT_PARAMS[[kind]], tuned = best_params)
    for (version in names(versions)) {
      result <- fe_fit_predict_timed(kind, feature_set, features, price, ppsf, train, test, TRUE, versions[[version]])
      cv_index <- if (version == "default") 1L else best
      compare[[paste(kind, version)]] <- data.frame(
        model = kind, version = version, cv_rmse_log1p = rmse[cv_index], cv_medae_usd = scores[[cv_index]]$medae_usd,
        as.list(fe_metrics(price[test], result$pred)), train_seconds = result$fit_seconds, predict_seconds = result$predict_seconds,
        stringsAsFactors = FALSE)
    }
  }
  write_csv(do.call(rbind, history), "tune_history.csv")
  write_csv(do.call(rbind, best_rows), "tune_best.csv")
  write_csv(do.call(rbind, compare), "tune_compare.csv")
  write_csv(data.frame(key = c("seed", "trials_per_model", "cv_splits", "cv_repeats", "feature_set", "feature_set_label", "selection_metric",
                               "train_rows", "test_rows", "r_version"),
                       value = c(seed, trials, 5, 1, feature_set, FE_FEATURE_SETS[[feature_set]], "rmse_log1p", length(train), length(test),
                                 as.character(getRversion())), stringsAsFactors = FALSE), "tune_meta.csv")
  cat("wrote", out, "\n")
  invisible(NULL)
}

main(commandArgs(trailingOnly = TRUE))
