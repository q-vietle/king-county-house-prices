# Report sections built from the tuning and final-model CSVs (scripts/run_tuning.R and scripts/run_final.R).
# Every number and sentence comes from those files; a section is omitted when its CSVs are missing.
# `h` carries the report's HTML helpers: escape, html_table, bullets, chart.
report_model_parts <- function(output_dir, eda, fe, ev, h) {
  read_set <- function(folder, names) {
    dir <- file.path(output_dir, folder)
    if (!all(file.exists(file.path(dir, paste0(names, ".csv"))))) return(NULL)
    setNames(lapply(names, function(f) suppressWarnings(utils::read.csv(file.path(dir, paste0(f, ".csv")), stringsAsFactors = FALSE,
                                                                       check.names = FALSE, colClasses = c(zipcode = "character", feature_set = "character")))), names)
  }
  tu <- read_set("tuning", c("tune_history", "tune_best", "tune_compare", "tune_meta"))
  fi <- read_set("final", c("final_meta", "final_metrics", "final_segments", "final_learning_curve", "final_shap_summary", "final_shap_points", "final_predictions"))
  usd <- function(x) ifelse(x < 0, paste0("-$", formatC(round(-x), big.mark = ",", format = "d")), paste0("$", formatC(round(x), big.mark = ",", format = "d")))
  pct <- function(x, d = 1) paste0(formatC(x, digits = d, format = "f"), "%")
  num <- function(x, d = 2) formatC(x, digits = d, format = "f")
  count <- function(x) formatC(x, big.mark = ",", format = "d")
  lab3 <- c(rf = "Random forest", gbm = "Gradient boosting (gbm)", xgboost = "XGBoost")
  out <- list(groups = list(), html = list(), summary_cards = "", summary_bullets = list(), limits = list(), next_steps = list(), tu = tu, fi = fi)

  # ------------------------------------------------------------------ tuning
  if (!is.null(tu)) {
    th <- tu$tune_history
    tb <- tu$tune_best
    tc <- tu$tune_compare
    tm <- setNames(as.character(tu$tune_meta$value), tu$tune_meta$key)
    models <- unique(th$model)
    parse_params <- function(text) {
      parts <- strsplit(strsplit(text, "; ", fixed = TRUE)[[1]], "=", fixed = TRUE)
      setNames(as.numeric(vapply(parts, `[`, "", 2)), vapply(parts, `[`, "", 1))
    }
    space_df <- do.call(rbind, lapply(models, function(k) {
      candidates <- lapply(th$params[th$model == k], parse_params)
      names_k <- names(candidates[[1]])
      data.frame(Model = lab3[[k]], Parameter = names_k, `Values tried` = unname(vapply(names_k, function(p)
        paste(sort(unique(vapply(candidates, `[[`, 0, p))), collapse = ", "), "")), check.names = FALSE, stringsAsFactors = FALSE)
    }))
    shown <- function(x) vapply(x, function(v) format(v, trim = TRUE), "")
    best_df <- data.frame(Model = unname(lab3[tb$model]), Parameter = tb$parameter, Default = shown(tb$default), Tuned = shown(tb$tuned),
                          check.names = FALSE, stringsAsFactors = FALSE)
    best_mark <- matrix(FALSE, nrow(best_df), ncol(best_df))
    best_mark[, 4] <- tb$tuned != tb$default
    top_trials <- do.call(rbind, lapply(models, function(k) {
      d <- th[th$model == k, ]
      d <- head(d[order(d$cv_rmse_log1p), ], 3L)
      data.frame(Model = lab3[[k]], Trial = ifelse(d$is_default, "default", d$trial), Settings = d$params, `CV RMSE log1p` = num(d$cv_rmse_log1p, 4),
                 `CV median abs. error` = usd(d$cv_medae_usd), `Seconds for 5 folds` = num(d$seconds, 0), check.names = FALSE, stringsAsFactors = FALSE)
    }))
    ver <- c(default = "Default", tuned = "Tuned")
    compare_df <- data.frame(Model = unname(lab3[tc$model]), Settings = unname(ver[tc$version]), `CV RMSE log1p` = num(tc$cv_rmse_log1p, 4),
                             `Test RMSE (USD)` = usd(tc$rmse_usd), `Test MAE (USD)` = usd(tc$mae_usd), `Test median abs. error` = usd(tc$medae_usd),
                             `Test median % error` = pct(tc$mdape_pct), `Test within 20%` = pct(tc$within20_pct), `Test R-squared` = num(tc$r2_usd),
                             `Train time (s)` = num(tc$train_seconds, 2), check.names = FALSE, stringsAsFactors = FALSE)
    is_best <- function(x, high = FALSE) abs(x - (if (high) max else min)(x)) < 1e-9
    compare_mark <- matrix(FALSE, nrow(compare_df), ncol(compare_df))
    for (j in list(c(3, "cv_rmse_log1p", FALSE), c(4, "rmse_usd", FALSE), c(5, "mae_usd", FALSE), c(6, "medae_usd", FALSE), c(7, "mdape_pct", FALSE),
                   c(8, "within20_pct", TRUE), c(9, "r2_usd", TRUE))) compare_mark[, as.integer(j[1])] <- is_best(tc[[j[2]]], j[3] == "TRUE")
    tuned <- tc[tc$version == "tuned", ]
    default <- tc[tc$version == "default", ]
    default <- default[match(tuned$model, default$model), ]
    winner <- tuned$model[which.min(tuned$cv_rmse_log1p)]
    cv_gain <- 100 * (default$cv_rmse_log1p - tuned$cv_rmse_log1p) / default$cv_rmse_log1p
    per_model <- paste0(lab3[tuned$model], " ", pct(default$mdape_pct), " to ", pct(tuned$mdape_pct), collapse = "; ")
    tuned_best_trial <- vapply(models, function(k) th$trial[th$model == k & th$is_best], 0L)
    setup_note <- paste0("Each tree model gets a random search of ", tm[["trials_per_model"]], " settings drawn from the ranges below, with its default settings as trial 0. ",
                         "Every candidate is scored by ", tm[["cv_splits"]], "-fold cross-validation grouped by property on the ", count(as.numeric(tm[["train_rows"]])),
                         " training rows of the random split, using feature set ", tm[["feature_set"]], " (", tm[["feature_set_label"]], "). The setting with the lowest cross-validated RMSE of log1p price is kept. ",
                         "The ", count(as.numeric(tm[["test_rows"]])), " test rows play no part in the search. Tuned settings that differ from the default are highlighted in the second table.")
    history_note <- paste0("Each dot is one candidate; the orange line is the best score found so far. ",
                           paste0(lab3[models], " improves its cross-validated RMSE by ", num(cv_gain[match(models, tuned$model)], 1), "% over its default (best at trial ",
                                  tuned_best_trial, ")", collapse = "; "),
                           ". Flat stretches mean that most candidates did not beat the best one, which suggests the search has reached the area where the model is no longer sensitive to these settings.")
    compare_note <- paste0("Median percentage error on the test rows, default to tuned: ", per_model, ". ",
                           "The final model is ", lab3[[winner]], ", the tuned model with the lowest cross-validated RMSE of log1p price. ",
                           "Selecting the best of ", tm[["trials_per_model"]], " candidates on the same folds makes its cross-validation score slightly optimistic, which is why the test rows, untouched by the search, give the fair comparison. ",
                           "A small gain on one test set should be read with care.")
    out$groups$tuning <- list(id = "tuning", title = "Tuning", purpose = "Hyperparameter search for the tree models",
      note = "Random search with grouped cross-validation for the three tree-based models. Numbers come from scripts/run_tuning.R.",
      sections = list(
        list(id = "tune-setup", title = "Search setup and best parameters", purpose = "What was searched and what won", note = setup_note, plots = NULL),
        list(id = "tune-history", title = "Optimization history", purpose = "How the search progressed", note = history_note, plots = NULL),
        list(id = "tune-compare", title = "Default versus tuned", purpose = "Effect of tuning on the test rows", note = compare_note, plots = NULL)))
    out$html[["tune-setup"]] <- paste0('<p class="note">Search space (values tried across all candidates):</p>', h$html_table(space_df, "dt text"),
                                       '<p class="note">Best parameters found (highlighted where they differ from the default):</p>', h$html_table(best_df, "dt text", best_mark))
    out$html[["tune-history"]] <- paste0(h$chart("tune-history"), '<p class="note">The three best candidates for each model:</p>', h$html_table(top_trials, "dt text"))
    out$html[["tune-compare"]] <- h$html_table(compare_df, "dt sortable", compare_mark)
  }

  # ------------------------------------------------------------------ final model and interpretation
  if (!is.null(fi)) {
    fm <- setNames(as.character(fi$final_meta$value), fi$final_meta$key)
    kind <- fm[["final_model"]]
    kind_label <- if (kind %in% names(lab3)) lab3[[kind]] else kind
    fmx <- fi$final_metrics
    base <- fmx[fmx$model == "Median price", ]
    fin <- fmx[fmx$model == kind, ]
    pred <- fi$final_predictions
    seg <- fi$final_segments
    metrics_df <- data.frame(Model = c("Median-price baseline", kind_label), `RMSE (USD)` = usd(c(base$rmse_usd, fin$rmse_usd)),
                             `MAE (USD)` = usd(c(base$mae_usd, fin$mae_usd)), `Median abs. error` = usd(c(base$medae_usd, fin$medae_usd)),
                             `Median % error` = pct(c(base$mdape_pct, fin$mdape_pct)), `Within 20%` = pct(c(base$within20_pct, fin$within20_pct)),
                             `R-squared (USD)` = num(c(base$r2_usd, fin$r2_usd)), MAPE = pct(c(base$mape_pct, fin$mape_pct)), check.names = FALSE, stringsAsFactors = FALSE)
    dec <- seg[seg$variable == "price_decile", ]
    worst <- dec[which.max(dec$mdape_pct), ]
    best_dec <- dec[which.min(dec$mdape_pct), ]
    seg_show <- seg[seg$variable %in% c("grade", "waterfront"), ]
    seg_df <- data.frame(Segment = ifelse(seg_show$variable == "grade", paste("Grade", seg_show$level), ifelse(seg_show$level == "1", "Waterfront", "Not waterfront")),
                         Sales = count(seg_show$n), `Median % error` = pct(seg_show$mdape_pct), `Median signed % error` = sprintf("%+.1f%%", seg_show$bias_pct),
                         `Within 20%` = pct(seg_show$within20_pct), check.names = FALSE, stringsAsFactors = FALSE)
    bias_all <- stats::median(pred$pct_error)
    beyond <- sum(abs(pred$pct_error) > 60)
    low_bias <- dec$bias_pct[dec$level == "1"]
    high_bias <- dec$bias_pct[dec$level == "10"]
    diag_note <- paste0("On the ", count(nrow(pred)), " test sales the final ", kind_label, " has a median error of ", pct(fin$mdape_pct), " (", usd(fin$medae_usd), " in dollars), with ",
                        pct(fin$within20_pct), " of predictions within 20% of the sale price, against ", pct(base$mdape_pct), " for the median-price baseline. ",
                        "The median signed error is ", sprintf("%+.1f%%", bias_all), ", so the model is ", if (abs(bias_all) < 1) "essentially unbiased overall" else if (bias_all > 0) "slightly high on average" else "slightly low on average",
                        ". Error is not uniform: it is lowest in price decile ", best_dec$level, " (", pct(best_dec$mdape_pct), ") and highest in decile ", worst$level, " (", pct(worst$mdape_pct),
                        "). The cheapest decile has a median signed error of ", sprintf("%+.1f%%", low_bias), " and the most expensive ", sprintf("%+.1f%%", high_bias),
                        if (low_bias > 5 && high_bias < -2) ", the usual pattern of a model that shrinks extremes toward the middle" else "",
                        ". ", count(beyond), " sales (", pct(100 * beyond / nrow(pred)), ") are off by more than 60% and are cut from the histogram, not from the scores.")
    lc <- fi$final_learning_curve[order(fi$final_learning_curve$fraction), ]
    n_lc <- nrow(lc)
    last_step <- 100 * (lc$test_rmse_log1p[n_lc - 1L] - lc$test_rmse_log1p[n_lc]) / lc$test_rmse_log1p[n_lc - 1L]
    lc_note <- paste0("Test RMSE of log1p price falls from ", num(lc$test_rmse_log1p[1], 3), " with ", count(round(lc$train_rows[1])), " training rows to ", num(lc$test_rmse_log1p[n_lc], 3),
                      " with all ", count(round(lc$train_rows[n_lc])), ". The last step, from ", count(round(lc$train_rows[n_lc - 1L])), " to ", count(round(lc$train_rows[n_lc])), " rows, improves it by ",
                      num(last_step, 1), "%, so ", if (last_step < 2) "the curve is close to flat: more rows of the same kind would help little, and gains must come from better features or other data. "
                      else "the curve is still falling: more rows would likely help. ",
                      "On the fitted rows the error is ", num(lc$train_rmse_log1p[n_lc], 3), " against ", num(lc$test_rmse_log1p[n_lc], 3), " on test rows, a ",
                      if (lc$test_rmse_log1p[n_lc] / lc$train_rmse_log1p[n_lc] > 1.5) "wide gap that signals overfitting to the training rows" else "moderate gap",
                      " (a ratio of ", num(lc$test_rmse_log1p[n_lc] / lc$train_rmse_log1p[n_lc], 2), ").")
    out$groups$final <- list(id = "final", title = "Final model", purpose = "Diagnostics on the test rows",
      note = paste0("The final model is the ", kind_label, " with tuned settings and feature set ", fm[["feature_set"]], " (", fm[["feature_set_label"]], "), refitted on all ",
                    count(as.numeric(fm[["train_rows"]])), " training rows (", count(as.numeric(fm[["fit_rows"]])), " after the outlier rule) and scored once on the test rows. Numbers come from scripts/run_final.R."),
      sections = list(
        list(id = "final-diag", title = "Diagnostics and residuals", purpose = "Where the model is accurate and where it is not", note = diag_note, plots = NULL),
        list(id = "final-learning", title = "Learning curve", purpose = "Would more data help?", note = lc_note, plots = NULL)))
    out$html[["final-diag"]] <- paste0(h$html_table(metrics_df, "dt"), h$chart("final-diag"), '<p class="note">Error by grade and waterfront (segments with at least 20 test sales):</p>', h$html_table(seg_df, "dt sortable"))
    out$html[["final-learning"]] <- h$chart("final-learning")

    sh <- fi$final_shap_summary
    pts <- fi$final_shap_points
    direction <- vapply(sh$feature, function(f) {
      p <- pts[pts$feature == f, ]
      r <- suppressWarnings(stats::cor(p$value_rank, p$shap, method = "spearman"))
      if (is.na(r) || abs(r) < 0.2) "mixed or non-monotone" else if (r > 0) "higher value raises price" else "higher value lowers price"
    }, "")
    describe <- c(zip_te = "ZIP code, as the smoothed average price of its training sales", zip_hot = "Flag for the most expensive ZIP codes", zip_tier = "Price tier of the ZIP code",
                  lat = "Latitude", long = "Longitude", dist_seattle_km = "Distance to downtown Seattle (km)", dist_bellevue_km = "Distance to downtown Bellevue (km)",
                  sqft_living = "Living area (sq ft)", log_living = "Log of living area", grade = "Grade of construction and finish", age = "Age at sale (years)",
                  sqft_lot = "Lot area (sq ft)", yr_built = "Year built", last_update_year = "Later of build and renovation year", condition = "Condition rating",
                  view = "View rating", waterfront = "Waterfront", bathrooms = "Bathrooms", bedrooms = "Bedrooms", floors = "Floors",
                  sqft_above = "Above-ground area", sqft_basement = "Basement area", sqft_living15 = "Living area of the 15 nearest neighbours",
                  sqft_lot15 = "Lot area of the 15 nearest neighbours", bath_per_bed = "Bathrooms per bedroom", has_basement = "Has a basement",
                  renovated = "Was renovated", log_lot = "Log of lot area", yr_renovated = "Renovation year")
    top <- head(sh, 12L)
    shap_df <- data.frame(Feature = top$feature, Meaning = ifelse(top$feature %in% names(describe), describe[top$feature], ""), `Mean absolute SHAP` = num(top$mean_abs_shap, 3),
                          `Share of total` = pct(top$share_pct), `Gain importance` = pct(top$gain_pct), Direction = unname(direction[seq_len(nrow(top))]),
                          check.names = FALSE, stringsAsFactors = FALSE)
    location <- c("zip_te", "zip_hot", "zip_tier", "lat", "long", "dist_seattle_km", "dist_bellevue_km")
    loc_share <- sum(sh$share_pct[sh$feature %in% location])
    size <- c("sqft_living", "log_living", "sqft_above", "sqft_basement", "sqft_lot", "log_lot", "bedrooms", "bathrooms", "floors", "sqft_living15", "sqft_lot15", "bath_per_bed")
    size_share <- sum(sh$share_pct[sh$feature %in% size])
    shap_note <- paste0("SHAP splits each prediction into one additive contribution per feature, measured in log1p price units, so positive values raise the predicted price and negative values lower it. ",
                        "The top three features are ", paste0(top$feature[1:3], " (", pct(top$share_pct[1:3]), ")", collapse = ", "), " of the total mean absolute SHAP. ",
                        "Location features (ZIP encoding, coordinates and distances) together account for ", pct(loc_share), ", size features for ", pct(size_share),
                        ", and grade for ", pct(sh$share_pct[sh$feature == "grade"]), ". Gain importance (orange diamonds) comes from the trees' split statistics and can rank features differently from SHAP because it favours features used in early splits. ",
                        "SHAP values were computed on the ", count(as.numeric(fm[["shap_rows"]])), " test rows from the tuned XGBoost model", if (kind != "xgboost") paste0(" (the final model is the ", kind_label, ", which has no exact tree SHAP here)") else "",
                        "; the contributions plus the baseline reproduce the model output to within ", formatC(as.numeric(fm[["shap_additivity_max_error"]]), format = "e", digits = 1), ". The beeswarm shows ", count(length(unique(pts$row))),
                        " sampled test sales. Importance describes what the model uses, not what causes prices: correlated features such as the coordinates, the distances and the ZIP encoding share credit.")
    out$groups$interp <- list(id = "interp", title = "Model interpretation", purpose = "What drives the predictions",
      note = "Global feature importance and SHAP values for the tuned XGBoost model on the test rows.",
      sections = list(list(id = "interp-shap", title = "Feature importance and SHAP", purpose = "Which inputs move the prediction", note = shap_note, plots = NULL)))
    out$html[["interp-shap"]] <- paste0(h$chart("final-importance"), h$chart("final-shap"), '<p class="note">The twelve most influential features:</p>', h$html_table(shap_df, "dt text"))

    out$summary_cards <- paste0(
      '<div class="kpis">',
      paste0(vapply(list(
        c(usd(fin$medae_usd), "Typical error (median absolute)", paste0("on ", count(nrow(pred)), " unseen sales")),
        c(pct(fin$mdape_pct), "Median error as a share of price", paste0("baseline: ", pct(base$mdape_pct))),
        c(pct(fin$within20_pct, 0), "Predictions within 20%", paste0("baseline: ", pct(base$within20_pct, 0))),
        c(num(fin$r2_usd), "R-squared (USD)", paste0("RMSE ", usd(fin$rmse_usd))),
        c(kind_label, "Final model", paste0("feature set ", fm[["feature_set"]]))),
        function(k) paste0('<div class="kpi"><div class="kpi-value">', h$escape(k[1]), '</div><div class="kpi-label">', h$escape(k[2]), '</div><div class="kpi-sub">', h$escape(k[3]), '</div></div>'), ""), collapse = ""),
      '</div>')
    bullets <- list(
      c("Result.", paste0("The final ", kind_label, " predicts a sale price with a median error of ", pct(fin$mdape_pct), " (", usd(fin$medae_usd), ") and is within 20% for ", pct(fin$within20_pct, 0),
                          " of unseen sales; RMSE is ", usd(fin$rmse_usd), " because a few large sales dominate it. The median-price baseline has a median error of ", pct(base$mdape_pct), ".")),
      c("Drivers.", paste0("Location features account for ", pct(loc_share, 0), " of the model's attributions, size for ", pct(size_share, 0), ", and grade for ", pct(sh$share_pct[sh$feature == "grade"], 0),
                           ". The three most influential features are ", paste(top$feature[1:3], collapse = ", "), ".")),
      c("Where it is weaker.", paste0("Error is highest for the ", if (worst$level == "1") "cheapest" else if (worst$level == "10") "most expensive" else paste0("decile ", worst$level), " homes (median ", pct(worst$mdape_pct), ") and lowest in decile ", best_dec$level, " (", pct(best_dec$mdape_pct), ")."))
    )
    if (!is.null(tu)) bullets <- c(bullets, list(c("Tuning.", paste0("Tuning the three tree models by random search (", tm[["trials_per_model"]], " settings each) gave test median errors of ",
                                                                      per_model, " (default to tuned); ", lab3[[winner]], " won on cross-validated RMSE of log1p price."))))
    if (!is.null(ev)) {
      cvr <- ev$ev_cv[ev$ev_cv$scenario == "random", ]
      cvr <- cvr[order(cvr$medae_usd_mean), ]
      lab_all <- setNames(ev$ev_models$label, ev$ev_models$model)
      bullets <- c(bullets, list(c("Model families.", paste0("With default settings, ", lab_all[[cvr$model[1]]], " had the lowest cross-validated median absolute error (", usd(cvr$medae_usd_mean[1]), ") and ",
                                                             lab_all[[tail(cvr$model, 1)]], " the highest (", usd(tail(cvr$medae_usd_mean, 1)), "). The best tree-based model reaches ", usd(min(cvr$medae_usd_mean[cvr$model %in% c("rf", "gbm", "xgboost")])), " and the best linear model ", usd(min(cvr$medae_usd_mean[cvr$model %in% c("ols", "ridge", "lasso", "elasticnet")])), "."))))
    }
    out$summary_bullets <- bullets
  }

  # ------------------------------------------------------------------ limitations and directions for improvement
  # Every number below is computed from the report's own inputs; a row appears only when the evidence for it exists.
  recs <- eda$data
  dates <- range(recs$sale_date)
  day_text <- function(d) sub("^0", "", format(d, "%d %B %Y"))
  n_months <- round(as.numeric(diff(dates)) / 30.4)
  join_list <- function(x) if (length(x) <= 1L) x else paste0(paste(x[-length(x)], collapse = ", "), " and ", x[length(x)])
  signed <- function(x, d = 1) sprintf(paste0("%+.", d, "f%%"), x)
  boot_interval <- function(values, statistic, B = 1000L, seed = 1L) {
    had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    if (had_seed) saved <- get(".Random.seed", envir = globalenv())
    on.exit({
      if (had_seed) assign(".Random.seed", saved, envir = globalenv())
      else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
    }, add = TRUE)
    set.seed(seed)
    draws <- vapply(seq_len(B), function(b) statistic(values[sample.int(length(values), length(values), replace = TRUE)]), numeric(1))
    unname(stats::quantile(draws, c(0.025, 0.975)))
  }
  seg_label <- function(variable, level) unname(mapply(function(v, l) {
    l <- as.character(l)
    switch(v, price_decile = if (l == "1") "the cheapest price decile" else if (l == "10") "the most expensive price decile" else paste("price decile", l),
           grade = paste("grade", l), waterfront = if (l == "1") "waterfront homes" else "homes off the waterfront", paste(v, l))
  }, variable, level))
  lin_models <- c("ols", "ridge", "lasso", "elasticnet")
  tree_models <- c("rf", "gbm", "xgboost")
  resale_share <- 100 * mean(duplicated(recs$property_id) | duplicated(recs$property_id, fromLast = TRUE))
  n_resold <- sum(table(recs$property_id) > 1L)
  dz <- if (!is.null(ev)) setNames(as.character(ev$ev_design$value), ev$ev_design$key) else NULL

  # evidence from the time-based split
  time_line <- NULL
  period_line <- NULL
  if (!is.null(ev)) {
    rt <- ev$ev_test[ev$ev_test$scenario == "random", ]
    tt <- ev$ev_test[ev$ev_test$scenario == "time", ]
    ev_labels <- setNames(ev$ev_models$label, ev$ev_models$model)
    ev_kind <- if (!is.null(fi) && fm[["final_model"]] %in% rt$model) fm[["final_model"]] else rt$model[which.min(rt$medae_usd)]
    change_of <- function(m) 100 * (tt$medae_usd[match(m, tt$model)] / rt$medae_usd[match(m, rt$model)] - 1)
    lin_present <- intersect(lin_models, rt$model)
    time_line <- paste0("On the time-based split (train on the earliest sales, test on the latest) the median absolute error of ", ev_labels[[ev_kind]], " with default settings rises from ",
                        usd(rt$medae_usd[rt$model == ev_kind]), " to ", usd(tt$medae_usd[tt$model == ev_kind]), " (", signed(change_of(ev_kind), 0), ")",
                        if (length(lin_present)) paste0(", and by ", signed(mean(change_of(lin_present)), 0), " on average for the linear models") else "", ".")
    if (!is.null(fi) && "time_cut_day" %in% names(dz)) {
      cut_day <- as.Date(dz[["time_cut_day"]])
      later <- as.Date(pred$sale_date) >= cut_day
      if (sum(later) >= 30L && sum(!later) >= 30L) {
        late_bias <- stats::median(pred$pct_error[later])
        early_bias <- stats::median(pred$pct_error[!later])
        drift <- 100 * (stats::median(recs$price[recs$sale_date >= cut_day]) / stats::median(recs$price[recs$sale_date < cut_day]) - 1)
        period_line <- paste0("The later sales are somewhat harder even for the final model, which has seen that period: on the random split its median error is ", pct(stats::median(abs(pred$pct_error[later]))),
                              " for the ", count(sum(later)), " test sales after ", day_text(cut_day), " against ", pct(stats::median(abs(pred$pct_error[!later]))), " before, and its median signed error is ",
                              signed(late_bias), " after against ", signed(early_bias), " before. The median price differs by ", signed(drift), " between the two periods. ",
                              "The report does not separate how much of the rise comes from the later period being harder and how much from the model not having seen it.")
      }
    }
  }

  # evidence from the final model
  if (!is.null(fi)) {
    ci_mdape <- boot_interval(abs(pred$pct_error), stats::median)
    ci_within <- boot_interval(abs(pred$pct_error), function(v) 100 * mean(v <= 20))
    half_width <- (ci_mdape[2] - ci_mdape[1]) / 2
    weak <- seg[seg$n >= 30L & !(seg$variable == "waterfront" & seg$level == 0), ]
    weak <- head(weak[order(-weak$mdape_pct), ], 3L)
    weak_text <- paste0(seg_label(weak$variable, weak$level), " (", weak$n, " test sales, median error ", pct(weak$mdape_pct), ")", collapse = ", ")
    grade_share <- sh$share_pct[sh$feature == "grade"]
    n_trimmed <- as.numeric(fm[["train_rows"]]) - as.numeric(fm[["fit_rows"]])
  }

  limits <- list()
  add_limit <- function(area, what, effect) limits[[length(limits) + 1L]] <<- c(area, what, effect)
  # Data
  add_limit("Data", paste0("**One county and about ", n_months, " months.** The sales run from ", day_text(dates[1]), " to ", day_text(dates[2]), ", all in King County."),
            "The results describe this market in this period. They do not show how the model would do in another county, or in a market with different conditions.")
  add_limit("Data", "**Thin field documentation.** Neither the file nor its OpenML description says when ratings such as grade, condition and view were assigned, how the neighbour areas (sqft_living15, sqft_lot15) were measured, or whether a sale was at market price.",
            paste0("A field recorded after the sale could carry price information into the features, and a non-market sale (for example between relatives) can look like an unusually cheap sale. The report cannot rule either out",
                   if (!is.null(fi)) paste0("; grade alone carries ", pct(grade_share), " of the model's attributions") else "", "."))
  n_wf <- sum(recs$waterfront == 1)
  n_hi <- sum(recs$grade >= 11)
  add_limit("Data", paste0("**Few sales in the extreme groups.** Only ", count(n_wf), " of ", count(nrow(recs)), " sales (", pct(100 * n_wf / nrow(recs)), ") are on the waterfront and ", count(n_hi), " have grade 11 or higher."),
            if (!is.null(fi)) paste0("The least accurate groups on the test rows are ", weak_text, ", against ", pct(fin$mdape_pct), " overall. Scores for groups this small are imprecise, so differences between them should not be over-read.")
            else "Any model has little to learn from for these groups, so expect less reliable predictions there.")
  # Validation
  if (!is.null(time_line)) {
    time_change <- change_of(ev_kind)
    trend_text <- if (time_change > 2) " Sales that come after the training period should therefore be expected to have a larger error than the headline."
                  else if (time_change < -2) " The later sales are scored better than the random split, so the headline does not look optimistic on this evidence."
                  else " The error is about the same, so the headline does not look optimistic on this evidence."
    add_limit("Validation", paste0("**The headline error comes from a random split.** ", if (!is.null(fi)) paste0("The ", pct(fin$mdape_pct), " median error is measured") else "The scores are measured", " on test sales drawn at random from the whole period."),
              paste0(time_line, trend_text, if (!is.null(period_line)) paste0(" ", period_line) else ""))
  }
  if (!is.null(ev) || !is.null(fe) || !is.null(tu)) {
    add_limit("Validation", "**Folds are grouped by property, not by area.** In cross-validation and the random split, a house never appears in both training and test, but other homes from the same neighbourhood do. In the time-based split, some later sales are of a house that was also sold earlier (section 5.1).",
              paste0("The scores describe valuing a home in an area that already has sales in the data, which is the usual case inside the county. They do not measure areas with no nearby sales, such as a new development or another county",
                     if (!is.null(fi)) paste0("; location features carry ", pct(loc_share), " of the model's attributions, so that case matters") else "", ". This has not been tested here."))
    seen <- c(if (!is.null(fe)) "{{fe-leakage}}", if (!is.null(ev)) "{{ev-test}}", if (!is.null(tu)) "{{tune-compare}}", if (!is.null(fi)) "{{final-diag}}")
    n_test <- if (!is.null(fi)) nrow(pred) else if (!is.null(ev)) as.numeric(dz[["random_test_rows"]]) else as.numeric(setNames(as.character(fe$fe_meta$value), fe$fe_meta$key)[["holdout_rows"]])
    add_limit("Validation", paste0("**The test rows are used in several sections.** The same ", count(n_test), " test sales are scored in section", if (length(seen) > 1L) "s " else " ", join_list(seen), "."),
              "Choices made by the pipeline (feature set, tuned settings, final model) use cross-validation on the training rows, not test scores, so selection has not inflated these numbers. Any change made after reading them would turn the test rows into validation data; a final unbiased estimate needs sales that no decision has seen, such as later months.")
  }
  # Modeling
  if (!is.null(tu)) {
    edge_items <- unlist(lapply(models, function(k) {
      candidates <- lapply(th$params[th$model == k], parse_params)
      best_values <- setNames(tb$tuned[tb$model == k], tb$parameter[tb$model == k])
      items <- character()
      for (p in names(best_values)) {
        if (!p %in% names(candidates[[1]])) next
        tried <- vapply(candidates, `[[`, 0, p)
        if (length(unique(tried)) >= 3L && best_values[[p]] %in% range(tried)) {
          items <- c(items, paste0(p, " = ", format(best_values[[p]], trim = TRUE), " (", if (best_values[[p]] == max(tried)) "largest" else "smallest", " tried)"))
        }
      }
      if (length(items)) paste0(lab3[[k]], ": ", paste(items, collapse = ", ")) else NULL
    }))
    near <- vapply(models, function(k) {
      r <- th$cv_rmse_log1p[th$model == k]
      paste0(lab3[[k]], " ", sum(r <= min(r) * 1.005), " of ", length(r))
    }, "")
    final_tc <- if (!is.null(fi)) tc[tc$model == kind, ] else NULL
    add_limit("Modeling", paste0("**The tuning budget is small and the ranges are fixed.** Each tree model was given ", tm[["trials_per_model"]], " random settings plus its default, all scored on the same folds."),
              paste0(if (length(edge_items)) paste0("The best setting sits at the edge of the values tried for ", paste(edge_items, collapse = "; "), ", so a better setting may lie outside the ranges. ") else "No best setting sits at the edge of the values tried. ",
                     "Candidates within 0.5% of the best cross-validated score: ", paste(near, collapse = "; "), " (many means the model is insensitive to these settings; few means more search could still help). ",
                     "The chosen setting is the best of its group on the same folds that score it, so its cross-validated score is mildly optimistic",
                     if (!is.null(final_tc) && nrow(final_tc) == 2L) paste0("; on the test rows the median error moves from ", pct(final_tc$mdape_pct[final_tc$version == "default"]), " to ", pct(final_tc$mdape_pct[final_tc$version == "tuned"]), " for ", lab3[[kind]]) else "", "."))
  }
  if (!is.null(ev)) {
    cvr <- ev$ev_cv[ev$ev_cv$scenario == "random", ]
    best_lin <- min(cvr$medae_usd_mean[cvr$model %in% lin_models])
    best_tree <- min(cvr$medae_usd_mean[cvr$model %in% tree_models])
    add_limit("Modeling", paste0("**The model families are not compared like for like.** ", if (!is.null(tu)) "Section {{ev-cv}} compares the trees at default settings and section {{tune-setup}} tunes them. " else "",
                                 "Ridge, Lasso and Elastic net tune only their penalty, on inner folds that are not grouped by property (this touches the ", pct(resale_share), " of rows that are resales), and every linear model receives location only as the ZIP encoding and raw coordinates."),
              paste0("With default settings the best linear model has a cross-validated median absolute error of ", usd(best_lin), " against ", usd(best_tree), " for the best tree model. The gap may reflect both the model class and the way features are supplied; the report does not test whether splines or interactions would close part of it."))
  }
  if (!is.null(tu) && !is.null(fi) && nrow(tuned) >= 2L) {
    by_cv <- tuned[order(tuned$cv_rmse_log1p), ]
    test_gap <- by_cv$mdape_pct[2] - by_cv$mdape_pct[1]
    cv_gap <- 100 * (by_cv$cv_rmse_log1p[2] - by_cv$cv_rmse_log1p[1]) / by_cv$cv_rmse_log1p[1]
    add_limit("Modeling", paste0("**The two best tuned models are close.** ", lab3[[by_cv$model[1]]], " was chosen on cross-validated RMSE of log1p price; ", lab3[[by_cv$model[2]]], " follows."),
              paste0("They differ by ", num(abs(test_gap), 2), " points of median error on the test rows (", if (test_gap >= 0) "in favour of the chosen model" else "in favour of the runner-up", ") and by ", num(cv_gap, 1), "% in cross-validated RMSE. The 95% sampling interval for one model's median error is about +/- ", num(half_width, 2),
                     " points, so ", if (abs(test_gap) < half_width) "the test rows alone do not separate them and they should be treated as practically tied." else "the gap on the test rows is larger than that interval."))
  }
  if (!is.null(fe) && "fe_ablation" %in% names(fe)) {
    ab <- fe$fe_ablation
    md <- function(model, trim) ab$mdape_pct[ab$model == model & ab$feature_set == "D" & ab$trim == trim]
    if (all(lengths(list(md("xgboost", "yes"), md("xgboost", "no"), md("ridge", "yes"), md("ridge", "no"))) == 1L)) {
      trim_meta <- setNames(as.character(fe$fe_meta$value), fe$fe_meta$key)
      trim_low <- if ("trim_low_percentile" %in% names(trim_meta)) trim_meta[["trim_low_percentile"]] else "1"
      trim_high <- if ("trim_high_percentile" %in% names(trim_meta)) 100 - as.numeric(trim_meta[["trim_high_percentile"]]) else 1
      helped <- c(md("xgboost", "yes") < md("xgboost", "no"), md("ridge", "yes") < md("ridge", "no"))
      verdict <- if (!any(helped)) "did not favour it" else if (all(helped)) "favoured it" else "was mixed"
      add_limit("Modeling", paste0("**An outlier rule is applied everywhere.** Rows whose price per square foot is in the lowest ", trim_low, "% or highest ", trim_high, "% of a fold's training rows are left out of fitting",
                                   if (!is.null(fi)) paste0(" (", count(n_trimmed), " of ", count(as.numeric(fm[["train_rows"]])), " training rows, ", pct(100 * n_trimmed / as.numeric(fm[["train_rows"]])), ", in the final fit)") else "", "."),
                paste0("The comparison in section {{fe-target}} ", verdict, ": with feature set D the median error is ", pct(md("xgboost", "yes")), " with the rule and ", pct(md("xgboost", "no")), " without for XGBoost, and ", pct(md("ridge", "yes")), " against ", pct(md("ridge", "no")),
                       " for Ridge. Only two models and one feature set were compared, and the rule was kept for all of them. Test rows are never trimmed, so the scores still cover every sale."))
    }
  }
  # Measurement
  if (!is.null(fi)) {
    add_limit("Measurement", paste0("**Scores are estimates from one sample.** With ", count(nrow(pred)), " test sales the median error of ", pct(fin$mdape_pct), " has a 95% bootstrap interval of ", pct(ci_mdape[1]), " to ", pct(ci_mdape[2]),
                                    ", and the share within 20% (", pct(fin$within20_pct), ") of ", pct(ci_within[1]), " to ", pct(ci_within[2]), "."),
              paste0("The model returns one number per sale, and ", pct(100 - fin$within20_pct, 0), " of test sales are off by more than 20% and ", count(beyond), " by more than 60%, so a single estimate can miss by a wide margin; quote ranges rather than one figure. The interval is for one model; two models scored on the same sales are compared more precisely than it suggests, because their errors are correlated, but this report does not test such differences."))
    add_limit("Measurement", paste0("**Dollar RMSE and R-squared follow a few sales.** The final model's RMSE (", usd(fin$rmse_usd), ") is ", num(fin$rmse_usd / fin$medae_usd, 1), " times its median absolute error (", usd(fin$medae_usd), "), and the largest test sale is ", usd(max(pred$price)), "."),
              "Squared errors let a handful of expensive sales dominate, and MAPE is inflated at the cheap end because it divides by the price. Use the median error and the share within 20% as the main measures, and RMSE and R-squared only to compare models on the same rows.")
  }
  if (!is.null(ev) || !is.null(tu)) {
    add_limit("Measurement", "**Timings depend on the machine.** Times are wall-clock on one machine, with 4 threads for random forest and XGBoost; training time is one fit per fold or per model and prediction time is averaged over repeated calls.",
              "Differences of a fraction of a second are noise, and every time depends on the machine and on what else is running.")
  }
  add_limit("Measurement", if (!is.null(fi)) "**The model is described, not explained.** SHAP values and importance show how the model uses its inputs, and the exploratory comparisons are associations in this sample."
            else "**The exploration is descriptive.** The comparisons are associations in this sample.",
            if (!is.null(fi)) "Correlated inputs (coordinates, distances to two centres, the ZIP encoding) share credit, and neither analysis shows that a feature causes a higher price, so a feature's share should not be read as a causal effect."
            else "They do not show that a feature causes a higher price.")
  limits_area <- vapply(limits, `[`, "", 1)
  limits_df <- data.frame(Area = ifelse(duplicated(limits_area), "", limits_area), Limitation = vapply(limits, `[`, "", 2),
                          `What it means for the results` = vapply(limits, `[`, "", 3), check.names = FALSE, stringsAsFactors = FALSE)

  nexts <- list()
  add_next <- function(direction, why, how) nexts[[length(nexts) + 1L]] <<- c(direction, why, how)
  if (!is.null(ev) || !is.null(fe) || !is.null(tu)) {
    add_next("**Validate by area.**", paste0("Folds are grouped by property, not by area", if (!is.null(fi)) paste0(", and location features carry ", pct(loc_share), " of the model's attributions") else "", "."),
             "Group the cross-validation folds by blocks of a coordinate grid, and by ZIP code, and compare the error with the current cross-validation. A large gap would show that the location features lean on nearby sales.")
  }
  if (!is.null(time_line)) {
    add_next("**Add time information and validate on later sales.**", paste0(time_line, " The pipeline has no sale-date feature (age uses only the sale year)", if (!is.null(period_line)) paste0("; the final model's median signed error is ", signed(late_bias), " after ", day_text(cut_day), " against ", signed(early_bias), " before") else "", "."),
             "Add the sale month or a local price index estimated from earlier sales only, score by rolling-origin validation (train on earlier months, test on the next), and add more years of sales if they can be had.")
  }
  add_next("**Check the data fields.**", paste0("Neither the file nor its OpenML description says when ratings were assigned or whether a sale was at market price", if (!is.null(fi)) paste0("; grade carries ", pct(grade_share), " of the attributions") else "", "."),
           "Ask the data owner for field definitions, refit without the rating fields (grade, condition, view) to see how much the score depends on them, and review the sales that sit far from their predicted price for non-market transfers.")
  if (!is.null(fi)) {
    add_next("**Improve the location features.**", paste0("Location features carry ", pct(loc_share), " of the attributions, and the least accurate groups are ", weak_text, "."),
             "Add the median price per square foot of the nearest training sales (computed inside each fold, excluding the sale itself and other sales of the same property), distance to the shoreline, parks and transit, and school data. Keep a feature only if the grouped cross-validated error improves.")
    add_next("**Look at the price extremes.**", paste0("Median error is ", pct(worst$mdape_pct), " in price decile ", worst$level, " against ", pct(best_dec$mdape_pct), " in decile ", best_dec$level,
                                                      "; the cheapest decile has a median signed error of ", signed(low_bias), " and the most expensive ", signed(high_bias), "."),
             paste0("Inspect the largest over-predictions among the cheapest sales; the ", count(n_resold), " properties sold twice in the file show whether a very cheap sale was followed by a much higher resale, which would point to a non-market transfer. Then try recalibrating predictions with a monotone fit on out-of-fold predictions only, and check the decile table again."))
    add_next("**Give each estimate a range.**", paste0(pct(100 - fin$within20_pct, 0), " of test sales are off by more than 20%, and ", count(beyond), " by more than 60%."),
             "Use conformal prediction or quantile regression, then check on the test rows that an 80% interval covers about 80% of sales, separately by price band.")
  }
  if (!is.null(tu)) {
    add_next("**Combine models.**", paste0("The tuned ", join_list(unname(lab3[tuned$model])), " score within ", num(diff(range(tuned$mdape_pct)), 1), " points of each other on the test rows (", pct(min(tuned$mdape_pct)), " to ", pct(max(tuned$mdape_pct)), "), so none dominates; whether their errors differ enough for a blend to help has not been checked."),
             "Average, or stack, their out-of-fold predictions, and keep the blend only if the grouped cross-validated error improves by more than the fold-to-fold spread.")
    add_next("**Tune further, where it can pay.**", paste0(if (!is.null(final_tc) && nrow(final_tc) == 2L) paste0("Tuning moved ", lab3[[kind]], "'s median error from ", pct(final_tc$mdape_pct[final_tc$version == "default"]), " to ", pct(final_tc$mdape_pct[final_tc$version == "tuned"]), ". ") else "",
                                                         if (length(edge_items)) paste0("Settings at the edge of the tried ranges: ", paste(edge_items, collapse = "; "), ".") else "No best setting sits at the edge of the tried ranges, so a wider search is unlikely to pay much."),
             "Extend only the ranges that bind (for example more trees with early stopping, or smaller regularisation), use repeated cross-validation so differences within the fold-to-fold spread are not chased, and stop when the top candidates tie.")
  }
  next_df <- data.frame(Priority = seq_along(nexts), Direction = vapply(nexts, `[`, "", 1), `Why: evidence in this report` = vapply(nexts, `[`, "", 2),
                        `How to check it` = vapply(nexts, `[`, "", 3), check.names = FALSE, stringsAsFactors = FALSE)
  out$limits_df <- limits_df
  out$next_df <- next_df
  out
}
