# Leakage and contract checks for R/features.R and R/models.R (called from tests/run_tests.R).
run_feature_tests <- function(project_root, check, assert_close) {
  source(file.path(project_root, "R", "features.R"), local = TRUE)
  source(file.path(project_root, "R", "models.R"), local = TRUE)
  loaded <- read_housing_data(file.path(project_root, "data.csv"))
  records <- loaded$data
  features <- fe_features(records)
  price <- records$price
  ppsf <- price / records$sqft_living
  groups <- records$property_id

  check("Row-wise features depend only on their own row", {
    permutation <- sample(nrow(records))
    shuffled <- fe_features(records[permutation, ])[order(permutation), ]        # shuffle the rows, compute, put them back
    for (column in FE_ENGINEERED) stopifnot(isTRUE(all.equal(unname(shuffled[[column]]), unname(features[[column]]))))
    stopifnot(all(features$last_update_year >= records$yr_built),
              all(features$last_update_year == pmax(records$yr_built, records$yr_renovated)))
  })

  check("Geographic distances are great-circle kilometres computed from each row's own coordinates", {
    assert_close(fe_haversine_km(47.6062, -122.3321, FE_LANDMARKS$seattle), 0)
    between <- fe_haversine_km(FE_LANDMARKS$seattle[["lat"]], FE_LANDMARKS$seattle[["long"]], FE_LANDMARKS$bellevue)
    stopifnot(between > 9, between < 12, all(features$dist_seattle_km >= 0), identical(names(features)[names(features) %in% FE_GEO], FE_GEO))
  })

  check("ZIP grouping learns from training rows only and handles unseen ZIPs", {
    zip <- c(rep("a", 12), rep("b", 12), rep("c", 12), rep("d", 12), rep("rare", 2))
    y <- c(rep(1, 12), rep(2, 12), rep(3, 12), rep(10, 12), 50, 50)
    out <- fe_tier_apply(fe_tier_fit(zip, y), c("d", "a", "rare", "never seen"))
    stopifnot(out[1, "zip_hot"] == 1, out[2, "zip_hot"] == 0, out[3, "zip_hot"] == 0, out[4, "zip_hot"] == 0,
              out[3, "zip_tier"] == out[4, "zip_tier"], out[1, "zip_tier"] > out[2, "zip_tier"])
  })

  check("ZIP target encoding is smoothed and cross-fitted", {
    set.seed(3)
    zip <- c(sample(letters[1:8], 400, replace = TRUE), "tiny", "tiny")
    y <- c(rnorm(400), 7, 9)    # two sales with different prices, so the ZIP has within-ZIP variance
    stats <- fe_zip_stats("te", zip, y)
    mean_tiny <- mean(y[zip == "tiny"])
    stopifnot(abs(stats$encoding[["tiny"]] - mean(y)) < abs(mean_tiny - mean(y)))        # small ZIPs shrink toward the overall mean
    in_sample <- ave(y, zip)
    crossfit <- fe_zip_crossfit("te", zip, y)
    stopifnot(max(abs(crossfit - in_sample)) > 1e-3,                                     # training rows do not see their own price
              fe_zip_apply(stats, "never seen") == stats$global)
  })

  check("Folds and splits keep each property on one side and train on the past", {
    band <- fe_trim_band(ppsf)
    assert_close(band, unname(quantile(ppsf, c(0.01, 0.99))))
    folds <- fe_group_folds(groups, 5L)
    stopifnot(identical(sort(unlist(lapply(folds, `[[`, "test"))), seq_len(nrow(records))),
              all(vapply(folds, function(f) !length(intersect(groups[f$train], groups[f$test])), logical(1))))
    repeated <- fe_repeated_group_folds(groups, 5L, 3L)
    stopifnot(length(repeated) == 15L,
              identical(sort(unlist(lapply(repeated[1:5], `[[`, "test"))), seq_len(nrow(records))),
              all(vapply(repeated, function(f) !length(intersect(groups[f$train], groups[f$test])), logical(1))),
              !identical(repeated[[1]]$test, repeated[[6]]$test))
    holdout <- fe_holdout_split(groups, 0.2, 42L)
    stopifnot(!length(intersect(groups[holdout$train], groups[holdout$test])),
              length(holdout$test) / nrow(records) > 0.15, length(holdout$test) / nrow(records) < 0.25,
              identical(fe_holdout_split(groups, 0.2, 42L), holdout))                        # fixed seed gives the same split
    timed <- fe_time_split(records$sale_date, 0.2)
    stopifnot(max(records$sale_date[timed$train]) < timed$cut_day, timed$cut_day <= min(records$sale_date[timed$test]),
              length(timed$train) + length(timed$test) == nrow(records))
  })

  check("Metrics are computed in dollars", {
    m <- fe_metrics(c(100, 200, 400), c(110, 180, 400))
    assert_close(m[["mae_usd"]], 10)
    assert_close(m[["rmse_usd"]], sqrt((100 + 400) / 3))
    assert_close(m[["mdape_pct"]], 10)
    assert_close(m[["within20_pct"]], 100)
    assert_close(m[["mape_pct"]], 100 * (0.1 + 0.1 + 0) / 3)
    assert_close(m[["medae_usd"]], 10)
  })

  packages <- c("glmnet", "ranger", "xgboost", "gbm")
  if (!all(vapply(packages, requireNamespace, logical(1), quietly = TRUE))) {
    cat("SKIP     model-fitting checks need the packages:", paste(packages, collapse = ", "), "\n")
    return(invisible(NULL))
  }

  check("Every model family predicts in USD, scales only the linear ones, and reports timings", {
    for (kind in c(FE_LINEAR_KINDS, FE_TREE_KINDS)) {
      result <- fe_fit_predict_timed(kind, "C", features, price, ppsf, 1:700, 701:800)
      stopifnot(length(result$pred) == 100L, median(result$pred) > 5e4, median(result$pred) < 3e6,
                identical(result$pipeline$prep$scale, kind %in% FE_LINEAR_KINDS),
                result$fit_seconds >= 0, result$predict_seconds >= 0, result$trimmed >= 0L)   # the clock resolves about 1 ms
    }
  })

  check("Encodings inside a pipeline are fitted on the rows it is given", {
    train <- features[1:500, ]
    pipeline <- fe_fit_pipeline("ridge", "C", train, price[1:500])
    stopifnot(setequal(names(pipeline$prep$te$encoding), unique(train$zip)))             # only training ZIPs are known
  })
}
