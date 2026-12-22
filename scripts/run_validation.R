#!/usr/bin/env Rscript
# Validation of the final model: a table of four models on both splits, a check of refitting schedules on the
# later sales, and out-of-fold predictions for every sale. Writes CSVs to <output>/validation/.
#
# For the later-sales test, the random forest and XGBoost settings are chosen again with sales before the cut day
# only: the candidate settings listed in tune_history.csv are re-scored by 5-fold cross-validation grouped by property.
# Reads <output>/tuning/ when scripts/run_tuning.R has been run, and the snapshot in reports/latest/tuning/ otherwise.
# Needs ranger and xgboost. Scoring the candidate settings takes about 35 minutes on two cores; a finished
# later_tuning.csv in the output folder is reused, and the rest takes about two minutes.
script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (!length(script_arg)) stop("Run this entry point using Rscript.")
project_root <- dirname(dirname(normalizePath(sub("^--file=", "", script_arg[[1]]), mustWork = TRUE)))
for (file in c("data.R", "features.R", "models.R")) source(file.path(project_root, "R", file))

MODELS <- c(median = "Median price", ols = "Linear regression (OLS)", rf = "Random forest", xgboost = "XGBoost")
TUNED <- c("rf", "xgboost")
BOOTSTRAP <- 2000L

# "nrounds=300; eta=0.05" -> list(nrounds = 300, eta = 0.05)
parse_params <- function(text) {
  parts <- strsplit(strsplit(text, "; ", fixed = TRUE)[[1]], "=", fixed = TRUE)
  setNames(lapply(parts, function(p) as.numeric(p[2])), vapply(parts, `[`, "", 1L))
}
params_text <- function(p) paste(names(p), unlist(p), sep = "=", collapse = "; ")

# Sale date as one more numeric input. fe_numeric_columns() reads FE_GEO, so the name is added for one call only.
with_sale_day <- function(expr) {
  saved <- FE_GEO
  on.exit(assign("FE_GEO", saved, envir = globalenv()))
  assign("FE_GEO", c(saved, "sale_day"), envir = globalenv())
  expr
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
  if (!file.exists(file.path(tune_dir, "tune_history.csv"))) tune_dir <- file.path(project_root, "reports", "latest", "tuning")
  history <- utils::read.csv(file.path(tune_dir, "tune_history.csv"))
  out <- file.path(output_dir, "validation")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  write_csv <- function(frame, name) write.csv(frame, file.path(out, name), row.names = FALSE)

  records <- read_housing_data(data_path)$data
  day <- records$sale_date
  features <- fe_features(records)
  features$sale_day <- as.numeric(day - min(day))
  price <- records$price
  ppsf <- price / records$sqft_living
  groups <- records$property_id
  feature_set <- "E"
  random <- fe_holdout_split(groups, 0.2, seed)
  later <- fe_time_split(day, 0.2)

  # R/models.R passes seed = 0 to ranger, which ranger reads as "draw a new seed". The forest is fitted here with a
  # fixed seed so that a second run gives the same numbers.
  fit_forest <- function(train, test, p) {
    rows <- train[fe_in_band(ppsf[train], fe_trim_band(ppsf[train]))]
    y <- log1p(price[rows])
    prep <- fe_prep_fit(feature_set, features[rows, , drop = FALSE], y, scale = FALSE)
    X <- fe_prep_matrix(prep, features[rows, , drop = FALSE], y = y)
    model <- ranger::ranger(x = X, y = y, num.trees = p$num.trees, min.node.size = p$min.node.size,
                            mtry = max(1L, floor(p$mtry_frac * ncol(X))), num.threads = FE_THREADS, seed = seed, verbose = FALSE)
    expm1(stats::predict(model, data = fe_prep_matrix(prep, features[test, , drop = FALSE]), num.threads = FE_THREADS)$predictions)
  }
  fit_predict <- function(kind, train, test, params = NULL) {
    if (kind == "median") return(rep(stats::median(price[train]), length(test)))
    if (kind == "rf") return(fit_forest(train, test, params))
    fe_fit_predict_timed(kind, feature_set, features, price, ppsf, train, test, TRUE, params)$pred
  }

  # ---- settings for each split
  random_params <- lapply(setNames(TUNED, TUNED), function(kind) {
    rows <- history[history$model == kind, ]
    parse_params(rows$params[which.min(rows$cv_rmse_log1p)])
  })
  tr <- later$train
  folds <- fe_group_folds(groups[tr], 5L)
  tuning_file <- file.path(out, "later_tuning.csv")
  if (!file.exists(tuning_file)) write_csv(do.call(rbind, lapply(TUNED, function(kind) {
    rows <- history[history$model == kind, c("model", "trial", "params")]
    rows$cv_rmse_log1p <- vapply(rows$params, function(text) {
      oof <- numeric(length(tr))
      for (fold in folds) oof[fold$test] <- fit_predict(kind, tr[fold$train], tr[fold$test], parse_params(text))
      fe_metrics(price[tr], oof)[["rmse_log1p"]]
    }, numeric(1))
    cat(kind, "settings scored on earlier sales, best", rows$params[which.min(rows$cv_rmse_log1p)], "\n")
    rows$is_best <- seq_len(nrow(rows)) == which.min(rows$cv_rmse_log1p)
    rows
  })), "later_tuning.csv")
  tuning <- utils::read.csv(tuning_file)
  later_params <- lapply(setNames(TUNED, TUNED), function(kind) parse_params(tuning$params[tuning$model == kind & tuning$is_best]))

  # ---- four models on both splits; intervals resample properties
  splits <- list(random = list(random, random_params), later = list(later, later_params))
  scores <- list()
  contrasts <- list()
  saved <- list()
  q <- function(v) unname(stats::quantile(v, c(0.025, 0.975)))
  for (name in names(splits)) {
    split <- splits[[name]][[1]]
    params <- splits[[name]][[2]]
    actual <- price[split$test]
    pred <- vapply(names(MODELS), function(kind) fit_predict(kind, split$train, split$test, params[[kind]]), numeric(length(actual)))
    saved[[name]] <- data.frame(split = name, row_id = records$row_id[split$test], sale_date = format(day[split$test]), price = actual, round(pred, 2))
    abs_error <- abs(pred - actual)
    ape <- 100 * abs_error / actual
    rows_of <- split(seq_along(actual), groups[split$test])
    boot <- fe_with_seed(seed, lapply(seq_len(BOOTSTRAP), function(b) {
      i <- unlist(rows_of[sample.int(length(rows_of), replace = TRUE)], use.names = FALSE)
      rbind(mae = colMeans(abs_error[i, ]), mdape = apply(ape[i, ], 2L, stats::median), within20 = 100 * colMeans(ape[i, ] <= 20))
    }))
    boot <- simplify2array(boot)
    for (kind in names(MODELS)) {
      m <- fe_metrics(actual, pred[, kind])
      ci <- lapply(c("mae", "mdape", "within20"), function(k) q(boot[k, kind, ]))
      scores[[length(scores) + 1L]] <- data.frame(
        split = name, model = kind, label = MODELS[[kind]], train_rows = length(split$train), test_rows = length(actual),
        mae_usd = m[["mae_usd"]], mae_low = ci[[1]][1], mae_high = ci[[1]][2], mdape_pct = m[["mdape_pct"]], mdape_low = ci[[2]][1], mdape_high = ci[[2]][2],
        within20_pct = m[["within20_pct"]], within20_low = ci[[3]][1], within20_high = ci[[3]][2], rmse_usd = m[["rmse_usd"]], r2_usd = m[["r2_usd"]],
        params = if (kind %in% TUNED) params_text(params[[kind]]) else "")
    }
    for (kind in setdiff(names(MODELS), "xgboost")) {
      reduction <- function(mae) 100 * (1 - mae["xgboost"] / mae[kind])
      ci <- q(apply(boot["mae", , ], 2L, reduction))
      contrasts[[length(contrasts) + 1L]] <- data.frame(split = name, compared_with = kind, mae_reduction_pct = unname(reduction(colMeans(abs_error))), low = ci[1], high = ci[2])
    }
    cat(name, "split scored\n")
  }
  write_csv(do.call(rbind, scores), "split_scores.csv")
  write_csv(do.call(rbind, contrasts), "split_contrasts.csv")
  write_csv(do.call(rbind, saved), "split_predictions.csv")

  # ---- how to keep the model current: signed error (sale price against prediction) for March, April and May 2015
  starts <- pmax(as.Date(c("2015-03-01", "2015-04-01", "2015-05-01")), later$cut_day)
  ends <- as.Date(c("2015-04-01", "2015-05-01", "2015-06-01"))
  before <- function(date, months) seq(date, by = paste0("-", months, " months"), length.out = 2L)[2L]
  schedules <- list(
    fit_once = function(kind, s, test) fit_predict(kind, later$train, test, later_params[[kind]]),
    monthly_all = function(kind, s, test) fit_predict(kind, which(day < s), test, later_params[[kind]]),
    monthly_last3 = function(kind, s, test) fit_predict(kind, which(day < s & day >= before(s, 3L)), test, later_params[[kind]]),
    monthly_all_date = function(kind, s, test) with_sale_day(fit_predict(kind, which(day < s), test, later_params[[kind]])))
  tests <- lapply(seq_along(starts), function(i) which(day >= starts[i] & day < ends[i]))
  refit_error <- list()
  refit <- do.call(rbind, lapply(c("ols", "xgboost"), function(kind) do.call(rbind, lapply(names(schedules), function(schedule) {
    pred <- lapply(seq_along(starts), function(i) schedules[[schedule]](kind, starts[i], tests[[i]]))
    refit_error[[kind]][[schedule]] <<- abs(unlist(pred) - price[unlist(tests)])
    periods <- c(setNames(seq_along(starts), format(starts, "%Y-%m")), list(all = seq_along(starts)))
    do.call(rbind, lapply(names(periods), function(period) {
      actual <- price[unlist(tests[periods[[period]]])]
      p <- unlist(pred[periods[[period]]])
      signed <- 100 * (actual / p - 1)
      draws <- fe_with_seed(seed, replicate(BOOTSTRAP, { i <- sample.int(length(p), replace = TRUE); c(stats::median(signed[i]), mean(abs(p - actual)[i])) }))
      ci <- apply(draws, 1L, stats::quantile, c(0.025, 0.975))
      data.frame(model = kind, schedule = schedule, period = period, sales = length(p), signed_error_pct = stats::median(signed), signed_low = ci[1, 1], signed_high = ci[2, 1],
                 mae_usd = mean(abs(p - actual)), mae_low = ci[1, 2], mae_high = ci[2, 2], mdape_pct = 100 * stats::median(abs(p / actual - 1)))
    }))
  }))))
  write_csv(refit, "refit_check.csv")
  # Change in mean absolute error against fitting once, on the same resampled sales.
  write_csv(do.call(rbind, lapply(names(refit_error), function(kind) do.call(rbind, lapply(names(schedules)[-1], function(schedule) {
    once <- refit_error[[kind]]$fit_once
    e <- refit_error[[kind]][[schedule]]
    draws <- fe_with_seed(seed, replicate(BOOTSTRAP, { i <- sample.int(length(e), replace = TRUE); 100 * (mean(e[i]) / mean(once[i]) - 1) }))
    data.frame(model = kind, schedule = schedule, mae_change_pct = 100 * (mean(e) / mean(once) - 1), low = q(draws)[1], high = q(draws)[2])
  })))), "refit_contrasts.csv")
  cat("refitting schedules scored\n")

  # ---- out-of-fold predictions for every sale, all sales of a house in one fold
  fold_of <- integer(length(price))
  oof <- numeric(length(price))
  all_folds <- fe_repeated_group_folds(groups, 5L, 1L, seed)
  for (k in seq_along(all_folds)) {
    fold <- all_folds[[k]]
    fold_of[fold$test] <- k
    oof[fold$test] <- fit_predict("xgboost", fold$train, fold$test, random_params$xgboost)
  }
  write_csv(data.frame(row_id = records$row_id, sale_date = format(day), fold = fold_of, price = price, predicted = round(oof, 2)), "cv_predictions.csv")
  write_csv(data.frame(key = c("seed", "bootstrap_draws", "feature_set", "cut_day", "later_rows_with_property_in_training", "r_version", "xgboost_version", "ranger_version"),
                       value = c(seed, BOOTSTRAP, feature_set, format(later$cut_day), sum(groups[later$test] %in% groups[later$train]), as.character(getRversion()),
                                 as.character(utils::packageVersion("xgboost")), as.character(utils::packageVersion("ranger")))), "validation_meta.csv")
  cat("wrote", out, "\n")
  invisible(NULL)
}

main(commandArgs(trailingOnly = TRUE))
