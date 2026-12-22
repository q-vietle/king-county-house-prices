# Figures for the model sections of the report (comparison, tuning, final-model diagnostics, interpretation).
# Each figure is drawn only if the CSVs it needs exist. Base R graphics.
write_model_figures <- function(output_dir) {
  figure_dir <- file.path(output_dir, "figures")
  dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)
  navy <- "#173e59"; teal <- "#27827c"; orange <- "#d87932"; cream <- "#fffdf8"; muted <- "#60717c"; grid <- "#e4e7e6"
  read <- function(folder, file) {
    path <- file.path(output_dir, folder, paste0(file, ".csv"))
    if (file.exists(path)) suppressWarnings(utils::read.csv(path, stringsAsFactors = FALSE, colClasses = c(zipcode = "character", feature_set = "character"))) else NULL
  }
  usd_axis <- function(x) ifelse(x >= 1e6, paste0("$", signif(x / 1e6, 3), "m"), ifelse(x >= 1e3, paste0("$", signif(x / 1e3, 3), "k"), paste0("$", signif(x, 3))))
  save <- function(name, draw, width = 1800, height = 1100, footer = "") {
    grDevices::png(file.path(figure_dir, paste0("eda-", name, ".png")), width = width, height = height, res = 160, pointsize = 14, bg = cream)
    on.exit(grDevices::dev.off(), add = TRUE)
    graphics::par(family = "sans", col = navy, col.axis = muted, col.lab = navy, col.main = navy, bty = "l", las = 1,
                  mar = c(4.6, 5.6, 3.6, 1.6), oma = c(1.8, 0.3, 0.2, 0.3), mgp = c(3, 0.8, 0), tcl = -0.25, cex.main = 1.15, cex.lab = 1)
    draw()
    graphics::mtext(footer, side = 1, outer = TRUE, line = 0.4, cex = 0.8, col = muted)
  }
  panel_title <- function(x) graphics::title(main = x, line = 1, font.main = 2, cex.main = 1.05)

  # ---- model comparison from cross-validation on the random split
  cv <- read("modeling", "ev_cv")
  models <- read("modeling", "ev_models")
  if (!is.null(cv) && !is.null(models)) {
    d <- cv[cv$scenario == "random", ]
    d$label <- models$label[match(d$model, models$model)]
    d$linear <- d$model %in% c("ols", "ridge", "lasso", "elasticnet")
    d <- d[order(-d$rmse_usd_mean), ]
    save("model-compare", function() {
      graphics::par(mfrow = c(1, 3), mar = c(4.6, 11.5, 3.6, 1.4))
      bars <- function(mean, sd, main, labels_fn, xlab, higher_better = FALSE) {
        ord <- if (higher_better) order(mean) else order(-mean)
        m <- mean[ord]; s <- sd[ord]; cols <- ifelse(d$linear[ord], orange, teal)
        upper <- max(m + s)
        mids <- graphics::barplot(m, horiz = TRUE, names.arg = d$label[ord], col = cols, border = NA, xlim = c(0, upper * 1.25), axes = FALSE, las = 1, cex.names = 0.8)
        graphics::segments(pmax(m - s, 0), mids, m + s, mids, col = navy, lwd = 1.4)
        graphics::text(m + s, mids, labels_fn(m), pos = 4, cex = 0.72, col = navy, xpd = NA)
        graphics::axis(1, tick = FALSE, cex.axis = 0.8)
        graphics::title(xlab = xlab, cex.lab = 0.9)
        panel_title(main)
      }
      bars(d$rmse_usd_mean, d$rmse_usd_std, "RMSE (lower is better)", usd_axis, "US dollars")
      bars(d$r2_usd_mean, d$r2_usd_std, "R-squared (higher is better)", function(x) formatC(x, digits = 2, format = "f"), "R-squared in USD", TRUE)
      bars(d$fit_seconds_mean, d$fit_seconds_std, "Training time per fold", function(x) paste0(formatC(x, digits = 2, format = "f"), " s"), "Seconds")
    }, height = 900, footer = paste0("Cross-validation on the training rows of the random split  |  bars: mean, whiskers: +/- 1 SD over ", d$n_folds[1], " folds  |  orange = linear, teal = tree-based"))
  }

  # ---- tuning history
  history <- read("tuning", "tune_history")
  if (!is.null(history)) {
    labels <- c(rf = "Random forest", gbm = "Gradient boosting (gbm)", xgboost = "XGBoost")
    save("tune-history", function() {
      graphics::par(mfrow = c(1, 3), mar = c(4.6, 5.2, 3.6, 1.2))
      for (kind in intersect(names(labels), unique(history$model))) {
        h <- history[history$model == kind, ]
        ylim <- range(h$cv_rmse_log1p)
        graphics::plot(h$trial, h$cv_rmse_log1p, type = "n", xlab = "Search trial (0 = default settings)", ylab = "Cross-validated RMSE of log1p price",
                       ylim = ylim + c(-0.1, 0.1) * diff(ylim), axes = FALSE)
        graphics::abline(h = h$cv_rmse_log1p[h$is_default], col = muted, lty = 2)
        graphics::points(h$trial, h$cv_rmse_log1p, pch = 16, col = grDevices::adjustcolor(teal, 0.55), cex = 1.1)
        graphics::lines(h$trial, h$best_so_far, type = "s", col = orange, lwd = 2.4)
        graphics::points(h$trial[h$is_best], h$cv_rmse_log1p[h$is_best], pch = 8, col = navy, cex = 1.7, lwd = 2)
        graphics::axis(1, tick = FALSE, cex.axis = 0.85); graphics::axis(2, tick = FALSE, cex.axis = 0.85); graphics::box(col = "#cfdad7")
        panel_title(labels[[kind]])
      }
    }, height = 760, footer = "dots: each candidate  |  orange line: best so far  |  dashed line: default settings  |  star: chosen setting  |  lower is better")
  }

  # ---- final-model diagnostics
  pred <- read("final", "final_predictions")
  segments <- read("final", "final_segments")
  if (!is.null(pred) && !is.null(segments)) {
    save("final-diag", function() {
      graphics::par(mfrow = c(2, 2), mar = c(4.8, 5.4, 3.4, 1.4))
      lim <- range(c(pred$price, pred$predicted))
      ticks <- c(1e5, 3e5, 1e6, 3e6)
      graphics::plot(pred$price, pred$predicted, log = "xy", pch = 16, cex = 0.45, col = grDevices::adjustcolor(teal, 0.35), axes = FALSE,
                     xlab = "Actual price", ylab = "Predicted price", xlim = lim, ylim = lim)
      graphics::abline(0, 1, col = navy, lwd = 1.6)
      graphics::abline(log10(1.2), 1, col = orange, lty = 2); graphics::abline(log10(0.8), 1, col = orange, lty = 2)
      graphics::axis(1, at = ticks, labels = usd_axis(ticks), tick = FALSE, cex.axis = 0.85)
      graphics::axis(2, at = ticks, labels = usd_axis(ticks), tick = FALSE, cex.axis = 0.85); graphics::box(col = "#cfdad7")
      panel_title("Predicted against actual (dashed: +/- 20%)")
      clip <- pmax(pmin(pred$pct_error, 100), -100)
      graphics::plot(pred$predicted, clip, log = "x", pch = 16, cex = 0.45, col = grDevices::adjustcolor(teal, 0.35), axes = FALSE,
                     xlab = "Predicted price", ylab = "Prediction error (% of actual)")
      graphics::abline(h = 0, col = navy, lwd = 1.4); graphics::abline(h = c(-20, 20), col = orange, lty = 2)
      smooth <- stats::lowess(log(pred$predicted), pred$pct_error, f = 0.3)
      graphics::lines(exp(smooth$x), smooth$y, col = orange, lwd = 2.4)
      graphics::axis(1, at = ticks, labels = usd_axis(ticks), tick = FALSE, cex.axis = 0.85); graphics::axis(2, tick = FALSE, cex.axis = 0.85); graphics::box(col = "#cfdad7")
      panel_title("Residuals by predicted price (orange: smooth trend)")
      inside <- pred$pct_error[pred$pct_error > -60 & pred$pct_error < 60]
      graphics::hist(inside, breaks = seq(-60, 60, by = 4), col = teal, border = cream, main = "", xlab = "Prediction error (% of actual)", ylab = "Test sales", axes = FALSE)
      graphics::abline(v = c(-20, 0, 20), col = c(orange, navy, orange), lty = c(2, 1, 2), lwd = c(1.6, 1.6, 1.6))
      graphics::axis(1, tick = FALSE, cex.axis = 0.85); graphics::axis(2, tick = FALSE, cex.axis = 0.85)
      panel_title(paste0("Error distribution (", sum(abs(pred$pct_error) >= 60), " sales beyond +/- 60% not shown)"))
      dec <- segments[segments$variable == "price_decile", ]
      mids <- graphics::barplot(dec$mdape_pct, names.arg = dec$level, col = teal, border = NA, axes = FALSE, xlab = "Price decile of the actual sale price (1 = cheapest)",
                                ylab = "Median absolute % error", ylim = c(0, max(dec$mdape_pct) * 1.2))
      graphics::text(mids, dec$mdape_pct, paste0(formatC(dec$mdape_pct, digits = 1, format = "f"), "%"), pos = 3, cex = 0.7, col = navy, xpd = NA)
      graphics::axis(2, tick = FALSE, cex.axis = 0.85)
      panel_title("Error by price decile")
    }, height = 1500, footer = paste0("Test rows of the random split (", formatC(nrow(pred), big.mark = ","), " sales)  |  final tuned model"))
  }

  # ---- learning curve
  curve <- read("final", "final_learning_curve")
  if (!is.null(curve)) {
    save("final-learning", function() {
      graphics::par(mar = c(4.8, 5.8, 3.6, 1.6))
      ylim <- range(c(curve$train_rmse_log1p, curve$test_rmse_log1p, curve$test_rmse_log1p + curve$test_rmse_log1p_sd))
      graphics::plot(curve$train_rows, curve$test_rmse_log1p, type = "n", ylim = ylim * c(0.9, 1.05), xlab = "Training rows", ylab = "RMSE of log1p price", axes = FALSE)
      graphics::polygon(c(curve$train_rows, rev(curve$train_rows)), c(curve$test_rmse_log1p - curve$test_rmse_log1p_sd, rev(curve$test_rmse_log1p + curve$test_rmse_log1p_sd)),
                        col = grDevices::adjustcolor(orange, 0.2), border = NA)
      graphics::lines(curve$train_rows, curve$train_rmse_log1p, type = "b", pch = 16, col = teal, lwd = 2.4)
      graphics::lines(curve$train_rows, curve$test_rmse_log1p, type = "b", pch = 16, col = orange, lwd = 2.4)
      graphics::axis(1, tick = FALSE); graphics::axis(2, tick = FALSE); graphics::box(col = "#cfdad7")
      graphics::legend("topright", c("Training rows (fit)", "Test rows"), col = c(teal, orange), lwd = 2.4, pch = 16, bty = "n")
      graphics::title(main = "Learning curve", line = 1.6)
    }, height = 850, footer = "Each point: model refit on a random share of the training properties (mean of repeated draws; band: +/- 1 SD of the test curve)  |  lower is better")
  }

  # ---- importance and SHAP
  shap <- read("final", "final_shap_summary")
  points <- read("final", "final_shap_points")
  if (!is.null(shap)) {
    top <- head(shap, 15L)
    save("final-importance", function() {
      graphics::par(mar = c(4.6, 9.4, 3.6, 1.6))
      rev_top <- top[rev(seq_len(nrow(top))), ]
      mids <- graphics::barplot(rev_top$share_pct, horiz = TRUE, names.arg = rev_top$feature, col = teal, border = NA, axes = FALSE, las = 1,
                                xlim = c(0, max(c(rev_top$share_pct, rev_top$gain_pct)) * 1.15), cex.names = 0.85)
      graphics::points(rev_top$gain_pct, mids, pch = 18, col = orange, cex = 1.7)
      graphics::text(rev_top$share_pct, mids, paste0(formatC(rev_top$share_pct, digits = 1, format = "f"), "%"), pos = 4, cex = 0.7, col = navy, xpd = NA)
      graphics::axis(1, tick = FALSE, cex.axis = 0.85)
      graphics::title(xlab = "Share of total (%)")
      graphics::legend("bottomright", c("Mean absolute SHAP", "Gain importance"), pch = c(15, 18), col = c(teal, orange), bty = "n", cex = 0.85)
      graphics::title(main = "Which features move the prediction most", line = 1.6)
    }, height = 1000, footer = "Tuned XGBoost on the test rows  |  SHAP in log1p units; bars show each feature's share of the total mean absolute SHAP")
  }
  if (!is.null(shap) && !is.null(points)) {
    top <- head(shap$feature, 12L)
    ramp <- grDevices::colorRampPalette(c("#2b6f9e", "#c9c4d6", "#b8421f"))(100)
    save("final-shap", function() {
      graphics::par(mar = c(4.6, 9.4, 3.6, 5.2))
      p <- points[points$feature %in% top, ]
      xr <- range(p$shap)
      graphics::plot(NA, xlim = xr, ylim = c(0.5, length(top) + 0.5), axes = FALSE, xlab = "SHAP value (effect on log1p price)", ylab = "")
      graphics::abline(v = 0, col = navy, lwd = 1.2)
      set.seed(1)
      for (i in seq_along(top)) {
        q <- p[p$feature == top[i], ]
        y <- length(top) + 1 - i + stats::runif(nrow(q), -0.3, 0.3)
        graphics::points(q$shap, y, pch = 16, cex = 0.45, col = ramp[pmax(1L, ceiling(q$value_rank * 100))])
      }
      graphics::axis(2, at = rev(seq_along(top)), labels = top, tick = FALSE, las = 1, cex.axis = 0.85)
      graphics::axis(1, tick = FALSE, cex.axis = 0.85); graphics::box(col = "#cfdad7")
      usr <- graphics::par("usr"); x0 <- usr[2] + 0.02 * diff(usr[1:2]); x1 <- x0 + 0.03 * diff(usr[1:2]); ys <- seq(usr[3], usr[4], length.out = 101L)
      graphics::rect(x0, ys[-101L], x1, ys[-1L], col = ramp, border = NA, xpd = NA)
      graphics::text(x1, usr[4], "high", pos = 4, cex = 0.75, col = muted, xpd = NA); graphics::text(x1, usr[3], "low", pos = 4, cex = 0.75, col = muted, xpd = NA)
      graphics::text((x0 + x1) / 2, usr[4] + 0.04 * diff(usr[3:4]), "value", cex = 0.8, col = navy, font = 2, xpd = NA)
      graphics::title(main = "SHAP values by feature", line = 1.6)
    }, height = 1200, footer = paste0("Each dot is a test sale (", formatC(length(unique(points$row)), big.mark = ","), " sampled)  |  colour = the feature's value rank  |  positive = raises the predicted price"))
  }
  invisible(NULL)
}
