#!/usr/bin/env Rscript
# Feature-engineering comparison. Writes CSVs to <output>/feature_engineering/ for the report.
# Needs the packages glmnet, ranger, xgboost, and gbm. Run scripts/run_eda.R afterwards to rebuild the report.
script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (!length(script_arg)) stop("Run this entry point using Rscript.")
project_root <- dirname(dirname(normalizePath(sub("^--file=", "", script_arg[[1]]), mustWork = TRUE)))
for (file in c("data.R", "features.R", "models.R")) source(file.path(project_root, "R", file))

FEATURE_TABLE <- data.frame(
  feature = c("log_living, log_lot", "has_basement, renovated", "age", "last_update_year", "bath_per_bed", "ZIP target encoding",
              "zip_hot", "zip_tier", "lat, long, dist_seattle_km, dist_bellevue_km", "Scaling"),
  how = c("Natural log of living and lot area", "1 if basement area or renovation year is above zero", "Sale year minus build year (negative for homes sold before completion)",
          "The later of the build year and the renovation year (a new column)", "Bathrooms divided by bedrooms (bedrooms floored at 1)",
          "Smoothed mean log1p price of the ZIP's training sales, shrunk toward the overall mean for small ZIPs; cross-fitted so a training row never sees its own price",
          "1 if the ZIP is in the top fifth of ZIPs (at least 10 training sales) by mean log1p price",
          "Price quartile (0 to 3) of the ZIP's training mean; unseen or rare ZIPs get the overall mean's tier",
          "Coordinates as recorded, plus great-circle (haversine) distance in km to downtown Seattle and downtown Bellevue",
          "Numeric inputs standardized with training-fold mean and spread"),
  fitted = c(rep("Row-wise (no fitting)", 5), rep("Fitted on training rows of each fold", 3), "Row-wise (no fitting)", "Fitted on training rows of each fold"),
  used_in = c(rep("B, C, D, E", 5), "C, D, E", "D", "D", "E", "Ridge only"),
  why = c("Areas are right-skewed; logs make their effect closer to proportional", "Turns zero-means-none codes into explicit flags",
          "Easier to read than a calendar year", "Resolves renovation years that precede the build year",
          "Captures amenity level independent of size", "Turns 70 ZIP codes into one informative number",
          "Marks the expensive core areas", "Coarse, robust location ranking",
          "Prices fall with distance from the job centres, and ZIP codes are coarse; row-wise, so no leakage", "Linear models need comparable scales; trees do not"),
  stringsAsFactors = FALSE)

main <- function(args) {
  data_path <- file.path(project_root, "data.csv")
  output_dir <- file.path(project_root, "outputs")
  seed <- 42L
  if (length(args) %% 2 != 0) stop("Options require a value.")
  for (i in 2L * seq_len(length(args) / 2) - 1L) {
    switch(args[[i]], "--data" = data_path <- args[[i + 1L]], "--output" = output_dir <- args[[i + 1L]],
           "--seed" = seed <- as.integer(args[[i + 1L]]), stop("Unknown option: ", args[[i]]))
  }
  out <- file.path(output_dir, "feature_engineering")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  write_csv <- function(frame, name) write.csv(frame, file.path(out, name), row.names = FALSE)

  loaded <- read_housing_data(data_path)
  records <- loaded$data
  features <- fe_features(records)
  price <- records$price
  ppsf <- price / records$sqft_living
  groups <- records$property_id
  write_csv(fe_quality_rules(loaded$raw, records), "fe_quality_rules.csv")

  split <- fe_holdout_split(groups, 0.2, seed)
  dev <- split$train
  hold <- split$test
  f_dev <- features[dev, , drop = FALSE]
  p_dev <- price[dev]
  q_dev <- ppsf[dev]
  folds <- fe_group_folds(groups[dev], 5L)

  metric_row <- function(model, feature_set, label, trim, actual, predicted) {
    data.frame(model = model, feature_set = feature_set, feature_set_label = label, trim = trim,
               as.list(fe_metrics(actual, predicted)), stringsAsFactors = FALSE)
  }
  baseline <- numeric(length(dev))
  for (fold in folds) baseline[fold$test] <- stats::median(p_dev[fold$train])
  rows <- list(metric_row("Median price", "-", "Predict the training median", "-", p_dev, baseline))
  plan <- c(unlist(lapply(c("ridge", "xgboost"), function(kind) lapply(strsplit("ABCDE", "")[[1]], function(fs) list(kind, fs, TRUE))), recursive = FALSE),
            list(list("ridge", "D", FALSE), list("xgboost", "D", FALSE)))
  bands <- NULL
  for (item in plan) {
    result <- fe_cross_validate(f_dev, p_dev, q_dev, folds, item[[1]], item[[2]], item[[3]])
    if (item[[3]] && is.null(bands)) bands <- result$bands
    rows[[length(rows) + 1L]] <- metric_row(item[[1]], item[[2]], FE_FEATURE_SETS[[item[[2]]]], if (item[[3]]) "yes" else "no", p_dev, result$pred)
    last <- rows[[length(rows)]]
    cat(sprintf("cv %-8s set %s trim=%-5s: MdAPE %.1f%%  RMSE log %.4f\n", item[[1]], item[[2]], item[[3]], last$mdape_pct, last$rmse_log1p))
  }
  ablation <- do.call(rbind, rows)
  write_csv(ablation, "fe_ablation.csv")
  write_csv(bands, "fe_outlier_band.csv")

  # Selection rule fixed in advance: lowest cross-validated RMSE on log1p price among all pipelines.
  candidates <- ablation[ablation$model != "Median price", ]
  best <- candidates[which.min(candidates$rmse_log1p), ]
  band <- fe_trim_band(q_dev)
  f_hold <- features[hold, , drop = FALSE]
  p_hold <- price[hold]
  fit_dev <- function(kind, feature_set, trim) {
    rows_used <- if (trim) which(fe_in_band(q_dev, band)) else seq_along(dev)
    list(pipeline = fe_fit_pipeline(kind, feature_set, f_dev[rows_used, , drop = FALSE], p_dev[rows_used]), rows = rows_used)
  }
  final <- fit_dev(best$model, best$feature_set, best$trim == "yes")
  hold_row <- function(stage, model, feature_set, trim, predicted) {
    data.frame(stage = stage, model = model, feature_set = feature_set, trim = trim, n_rows = length(hold),
               as.list(fe_metrics(p_hold, predicted)), stringsAsFactors = FALSE)
  }
  holdout <- rbind(
    hold_row("Hold-out, median baseline", "Median price", "-", "-", rep(stats::median(p_dev), length(hold))),
    hold_row("Hold-out, chosen pipeline", best$model, best$feature_set, best$trim, fe_predict_pipeline(final$pipeline, f_hold)))
  write_csv(holdout, "fe_holdout.csv")
  print(holdout[, c("stage", "model", "feature_set", "mdape_pct", "within20_pct", "rmse_usd")])

  # ZIP groups and encodings as fitted on the development rows (every fold refits its own).
  zip_groups <- split(seq_along(dev), f_dev$zip)
  logged <- log1p(p_dev)
  tier <- fe_tier_fit(f_dev$zip[final$rows], log1p(p_dev[final$rows]))
  table <- data.frame(zip = names(zip_groups), n = vapply(zip_groups, length, numeric(1)),
                      mean_log1p_price = vapply(zip_groups, function(ix) mean(logged[ix]), numeric(1)), stringsAsFactors = FALSE)
  flags <- fe_tier_apply(tier, table$zip)
  table$hot <- as.integer(flags[, "zip_hot"])
  table$tier <- as.integer(flags[, "zip_tier"])
  table$typical_price <- expm1(table$mean_log1p_price)
  table <- table[order(-table$mean_log1p_price), c("zip", "n", "mean_log1p_price", "hot", "tier", "typical_price")]
  write_csv(table, "fe_zip_groups.csv")

  prep <- final$pipeline$prep
  stats <- prep$te
  zip_file <- file.path(out, "fe_zip_encoding.csv")
  if (is.null(stats)) {
    unlink(zip_file)
  } else {
    used <- table(f_dev$zip[final$rows])
    encoding <- data.frame(zip = names(stats$encoding), encoded_log1p = unname(stats$encoding), stringsAsFactors = FALSE)
    encoding$n <- as.numeric(used[encoding$zip])
    encoding$rule <- "smoothed mean"
    encoding$typical_price <- expm1(encoding$encoded_log1p)
    encoding <- encoding[order(-encoding$encoded_log1p), c("zip", "n", "rule", "encoded_log1p", "typical_price")]
    write_csv(encoding, "fe_zip_encoding.csv")
  }

  write_csv(FEATURE_TABLE, "fe_features.csv")
  write_csv(data.frame(key = c("source_rows", "retained_rows", "excluded_rows", "development_rows", "holdout_rows", "holdout_groups", "seed",
                               "r_version", "trim_low_percentile", "trim_high_percentile", "zip_min_sales", "dev_max_price", "holdout_max_price"),
                       value = c(nrow(loaded$raw), nrow(records), nrow(loaded$exclusions), length(dev), length(hold), length(unique(groups[hold])), seed,
                                 as.character(getRversion()), FE_TRIM_PERCENTILES[1], FE_TRIM_PERCENTILES[2], FE_ZIP_MIN_SALES, max(p_dev), max(p_hold)),
                       stringsAsFactors = FALSE), "fe_meta.csv")
  cat("wrote", out, "\n")
  invisible(NULL)
}

main(commandArgs(trailingOnly = TRUE))
