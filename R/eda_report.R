# A basic EDA report organized around three familiar plot families.
write_eda_report <- function(eda, output_dir) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  write_eda_figures(eda, output_dir)
  if (exists("write_model_figures")) write_model_figures(output_dir)
  escape <- function(x) {
    for (pair in list(c("&", "&amp;"), c("<", "&lt;"), c(">", "&gt;"),
                      c('"', "&quot;"), c("'", "&#39;"))) x <- gsub(pair[1], pair[2], as.character(x), fixed = TRUE)
    x
  }
  fmt <- function(x) formatC(x, digits = 0, format = "f", big.mark = ",")
  missing <- sum(eda$tables$profile$missing_n)
  missing_note <- if (missing == 0L) "No missing cells were found in the source file." else
    paste0(fmt(missing), " missing cells were found in the source file.")
  missing_note <- paste0(missing_note, " Validation excludes ", fmt(eda$excluded_n),
                        " records. Missingness and invalid values are different quality checks.")
  plots <- list(
    missingness = c("Missing values by field",
      "Each tile shows a field's missing-record count from all source records, before exclusions. A recorded value can still be invalid."),
    "hist-grid" = c("Histograms", "One histogram per numeric variable, including price and sale date. Skewed area and price variables use natural-log spacing; tick labels show original units. Discrete variables use one bar per value."),
    "box-grid" = c("Boxplots", "One boxplot per numeric variable, including sale date, on the same scales as the histograms. Points beyond the whiskers remain in the data and are not exclusions."),
    "bar-grid" = c("Bar charts (categorical)", "Counts for the categorical columns. ZIP code shows its eight largest groups with the remainder combined; grade and condition show one bar per level, and the property id is nearly unique per record so it is not charted."),
    "fe-ppsf" = c("Price per square foot and the trimming band",
      "Histogram of price per square foot of living area on a log axis. Orange bars fall outside the band whose edges are the dashed lines. The trimming rule leaves such rows out of model fitting only; every fold learns its own band from its own training rows."),
    "price-dist" = c("Price distribution, raw and log",
      "Top left: raw price, cut at the 99th percentile so the bulk stays visible. Top right: log price with a normal curve of the same mean and spread. Bottom left: normal Q-Q plot of log price. Bottom right: boxplot of log price with the Tukey fences (dashed; defined in the glossary)."),
    "corr-price" = c("Correlation of each feature with price",
      "Spearman correlation (rank-based, filled teal dot, value shown), Pearson correlation with raw price (hollow circle), and Pearson correlation with log price (orange diamond). Dotted lines mark +/- 0.40. Gaps between the markers show how much the price skew and outliers weaken the linear correlation."),
    "scatter-key" = c("Price against the six most price-correlated features",
      "Price is on a log axis; areas use a log axis too. Orange shows the smooth trend curve, or the median price at each value for features with 12 or fewer distinct values. Each point is a sale."),
    "price-zip" = c("Price by ZIP code",
      "Each row is a ZIP code with at least 20 sales, sorted by median price; the dot is the median and the bar spans the middle 50% of sales. The dashed line is the overall median. Wide bars are ZIP codes whose homes differ a lot from each other."),
    "price-map" = c("Map of sale prices",
      "Each dot is a sale placed at its latitude and longitude and coloured by the price percentile; expensive sales are drawn last so they stay visible. The two circles mark downtown Seattle and downtown Bellevue, the reference points of the distance features used by the models."),
    "price-year" = c("Price, price per square foot, and size by decade built",
      "Left: price by decade of construction. Middle: median price per square foot. Right: median living area. Newer homes are larger, so price and price per square foot tell different stories."),
    "price-quality" = c("Price by condition, grade, view, and waterfront",
      "Price by condition rating, grade (the quality of construction and finish), view rating, and waterfront status. The number of sales is under each category and the median price is above it."),
    "model-compare" = c("Model comparison",
      "Cross-validated RMSE, R-squared, and training time of the seven models on the training rows of the random split. Bars show the mean over the folds and whiskers one standard deviation. Orange bars are linear models and teal bars are tree-based models."),
    "tune-history" = c("Tuning history",
      "Cross-validated RMSE of log1p price for every candidate in the random search of each tree model. The orange line is the best score so far, the dashed line is the default settings, and the star is the chosen setting."),
    "final-diag" = c("Final-model diagnostics",
      "Top left: predicted against actual price on log axes with the plus or minus 20% band. Top right: prediction error as a percentage of the actual price against the predicted price, with a smooth trend. Bottom left: distribution of the percentage error. Bottom right: median absolute percentage error by price decile."),
    "final-learning" = c("Learning curve",
      "Error of the final model on the rows it was fitted on and on the test rows, as the share of training properties grows."),
    "final-importance" = c("Feature importance",
      "Share of each feature in the total mean absolute SHAP value (teal bars) and its gain importance (orange diamonds), for the top fifteen features."),
    "final-shap" = c("SHAP values by feature",
      "Each dot is a test sale. The horizontal position is the feature's contribution to the predicted log1p price, and the colour is where the feature's value ranks among all sales."),
    pearson = c("Pearson correlation heatmap", "Pearson correlations on the original scale, shown once per pair. Outlined cells have a correlation above 0.40 in absolute value. Correlation measures linear association only, and price is included as the target."),
    vif = c("Variance inflation factors",
      "Each VIF measures how well one feature is predicted by all the other listed features, on the raw scale (definition in the glossary). Values of 5 or more suggest notable collinearity, and 10 or more severe collinearity. Inf marks an exact linear dependence.")
  )
  spec_labels <- local({
    spec <- eda_feature_matrix_spec(eda$data)
    setNames(gsub("\n", " ", spec$label, fixed = TRUE), spec$variable)
  })
  reduced_vif <- eda$tables$vif[eda$tables$vif$model == "without_sqft_living", ]
  num <- function(x, digits = 3) ifelse(is.na(x), "", formatC(x, digits = digits, format = "f"))
  bold <- function(x) gsub("\\*\\*(.+?)\\*\\*", "<strong>\\1</strong>", x, perl = TRUE)
  html_table <- function(df, class = "dt", mark = NULL) {
    if (is.null(mark)) mark <- matrix(FALSE, nrow(df), ncol(df))
    head <- paste0("<th>", escape(names(df)), "</th>", collapse = "")
    rows <- vapply(seq_len(nrow(df)), function(i) paste0("<tr>",
      paste0("<td", ifelse(mark[i, ], ' class="sig"', ""), ">", bold(escape(unlist(df[i, ], use.names = FALSE))), "</td>", collapse = ""),
      "</tr>"), character(1))
    paste0('<table class="', class, '"><thead><tr>', head, "</tr></thead><tbody>", paste(rows, collapse = ""), "</tbody></table>")
  }
  b64_encode <- function(bytes) {
    chars <- c(LETTERS, letters, 0:9, "+", "/")
    pad <- (3L - length(bytes) %% 3L) %% 3L
    x <- matrix(as.integer(c(bytes, as.raw(rep(0L, pad)))), nrow = 3L)
    v <- x[1, ] * 65536L + x[2, ] * 256L + x[3, ]
    encoded <- chars[c(rbind(v %/% 262144L + 1L, (v %/% 4096L) %% 64L + 1L, (v %/% 64L) %% 64L + 1L, v %% 64L + 1L))]
    if (pad) encoded[(length(encoded) - pad + 1L):length(encoded)] <- "="
    paste(encoded, collapse = "")
  }
  img_uri <- function(path) paste0("data:image/png;base64,", b64_encode(readBin(path, "raw", file.info(path)$size)))
  has_fig <- function(id) file.exists(file.path(output_dir, "figures", paste0("eda-", id, ".png")))
  chart <- function(id, gallery = FALSE) {
    if (!has_fig(id)) return("")
    paste0('<figure id="chart-', id, '"', if (gallery) paste0(' data-view="', id, '"') else "", '>',
      '<img src="', img_uri(file.path(output_dir, "figures", paste0("eda-", id, ".png"))), '" alt="', escape(paste(plots[[id]], collapse = ". ")), '" loading="lazy">',
      '<figcaption>', escape(plots[[id]][2]), ' <a href="figures/eda-', id, '.png">PNG file</a></figcaption></figure>')
  }
  groups <- list(
    list(id = "eda", title = "Exploratory data analysis", purpose = "Data quality, distributions, and dependence",
         note = "Data quality, the price distribution, every column, relationships with price, price by location, age and quality, collinearity, and the main insights.",
         sections = list(
      list(id = "missingness", title = "Missingness", purpose = "Data quality",
           note = missing_note, plots = "missingness"),
      list(id = "price", title = "Price distribution", purpose = "Shape, skewness, and outliers of the target",
           note = "Price is strongly right-skewed: a few very expensive sales stretch the raw scale, while log(price) is close to symmetric. Skewness measures this lopsidedness (0 is symmetric, positive is a long right tail) and excess kurtosis measures how heavy the tails are compared with a normal curve; the formulas are in the panel on the right. Working on the log scale makes equal steps equal percentage changes, which tames the skew so that a handful of sales no longer dominate averages and model fits. The Q-Q plot sorts log prices against what a normal curve would give, so bends at its ends show heavy tails. Tukey fences use the IQR, the spread of the middle 50% of prices (third quartile minus first quartile), to flag unusual values without assuming any distribution shape, a simple first screen for sales worth inspecting; flagged sales are not removed.",
           plots = "price-dist"),
      list(id = "distributions", title = "Distributions of every column", purpose = "Histogram, boxplot, and bar chart",
           note = "Use the filter to switch between histograms, boxplots, and bar charts. Histograms and boxplots cover every numeric column (price and sale date included); skewed variables use logarithmic spacing so the main body stays visible. Bar charts cover the categorical columns.",
           plots = c("hist-grid", "box-grid", "bar-grid")),
      list(id = "relations", title = "Relationships with price", purpose = "Correlation, heatmap, and key scatterplots",
           note = paste0("Correlation of each feature with price, the full pairwise heatmap, and scatterplots of the six most price-correlated features. Pearson correlation measures straight-line association on the raw values. Spearman correlation applies the same idea to the ranks of the values, so the skew and outliers in price do not distort it and it also picks up steady curved relations; showing both is useful because a Spearman value clearly above the Pearson value means the relation is steady but curved or blunted by outliers. The orange lines in the scatterplots are smooth trend curves: they show the shape of the relation without assuming a straight line. Outlined heatmap cells mark pairs with a correlation above 0.40 in absolute value; strongly correlated features share information and motivate the VIF check in section {{vif}}. Coverage: price plus 15 numeric features. Excluded: id (an identifier, ", fmt(length(unique(eda$data$id))), " distinct values across ", fmt(nrow(eda$data)), " records), date (sales span ", round(as.numeric(diff(range(eda$data$sale_date))) / 30.4), " months), zipcode (categorical), and lat and long, which are shown on the map in section {{segments}}."),
           plots = c("corr-price", "pearson", "scatter-key")),
      list(id = "segments", title = "Price by location, year built, and quality", purpose = "Map, ZIP code, age, and quality",
           note = "A map of prices by latitude and longitude, price by ZIP code (median and middle 50%), by decade of construction, and by condition, grade, view, and waterfront. ZIP codes with fewer than 20 sales are left out of the ZIP chart but kept in the ZIP summary CSV.",
           plots = c("price-map", "price-zip", "price-year", "price-quality")),
      list(id = "vif", title = "Multicollinearity (VIF)", purpose = "",
           note = "The correlation heatmap shows that several area and room-count features move together. VIF measures how much of each feature is explained by the others; checking it before interpreting coefficients matters because redundant features make estimates unstable (5 or more suggests notable collinearity, 10 or more severe). Living area equals above-ground plus basement area in every retained record, so those three are exactly dependent; the second panel removes living area to show the remaining collinearity. Coverage: the 15 numeric features are the predictors checked here; price is the target and is left out. Not covered: id, date, zipcode, lat, and long. The neighbour areas (sqft_living15, sqft_lot15) are expected to track the home's own areas. ZIP code is categorical, and this numeric VIF cannot show its overlap with the coordinates; that would need a generalized VIF on dummy-coded categories.",
           plots = "vif"),
      list(id = "insights", title = "Key insights", purpose = "What the exploration shows",
           note = "The main findings from the sections above. Every number is computed from the retained records.",
           plots = NULL)
         ))
  )
  fe_dir <- file.path(output_dir, "feature_engineering")
  fe_names <- c("fe_quality_rules", "fe_outlier_band", "fe_features", "fe_ablation", "fe_holdout", "fe_zip_groups", "fe_meta")
  fe <- NULL
  if (all(file.exists(file.path(fe_dir, paste0(fe_names, ".csv"))))) {
    fe <- setNames(lapply(fe_names, function(f) utils::read.csv(file.path(fe_dir, paste0(f, ".csv")), stringsAsFactors = FALSE, check.names = FALSE)), fe_names)
  }
  if (!is.null(fe) && file.exists(file.path(fe_dir, "fe_zip_encoding.csv"))) {
    fe$fe_zip_encoding <- utils::read.csv(file.path(fe_dir, "fe_zip_encoding.csv"), stringsAsFactors = FALSE, check.names = FALSE)
  }
  if (!is.null(fe)) {
    fe_usd <- function(x) paste0("$", formatC(round(x), big.mark = ",", format = "d"))
    pct1 <- function(x) paste0(formatC(x, digits = 1, format = "f"), "%")
    meta <- setNames(as.character(fe$fe_meta$value), fe$fe_meta$key)
    band <- fe$fe_outlier_band
    trimmed_txt <- if (length(unique(band$trimmed_rows)) == 1L) fmt(band$trimmed_rows[1]) else paste(range(band$trimmed_rows), collapse = " to ")
    trim_row <- data.frame(
      Rule = paste0("Price per sq ft in the lowest ", meta[["trim_low_percentile"]], "% or highest ", 100 - as.numeric(meta[["trim_high_percentile"]]), "% of a fold's training rows"),
      `Rows affected` = paste0(trimmed_txt, " of ", fmt(band$train_rows[1]), " training rows per fold (", pct1(100 * mean(band$trimmed_rows / band$train_rows)), ")"),
      `What we do` = "Left out of model fitting only, inside each fold, because a few extreme sales can pull the model away from typical homes. Held-out rows are never trimmed, and the comparison below fits with and without trimming.",
      check.names = FALSE, stringsAsFactors = FALSE)
    quality_df <- rbind(data.frame(Rule = fe$fe_quality_rules$rule, `Rows affected` = fmt(fe$fe_quality_rules$rows),
                                   `What we do` = fe$fe_quality_rules$action, check.names = FALSE, stringsAsFactors = FALSE), trim_row)
    band_df <- data.frame(Fold = band$fold, `Training rows` = fmt(band$train_rows), `Left out of fitting` = fmt(band$trimmed_rows),
                          `Band low ($ per sq ft)` = num(band$band_low, 1), `Band high ($ per sq ft)` = num(band$band_high, 1),
                          check.names = FALSE, stringsAsFactors = FALSE)
    features_df <- data.frame(Feature = fe$fe_features$feature, `How it is built` = fe$fe_features$how, `Where it is fitted` = fe$fe_features$fitted,
                              `Used in sets` = fe$fe_features$used_in, Why = fe$fe_features$why, check.names = FALSE, stringsAsFactors = FALSE)
    zg <- fe$fe_zip_groups
    hot <- zg[zg$hot == 1, ]
    hot <- hot[order(-hot$typical_price), ]
    hot_df <- data.frame(ZIP = hot$zip, `Development sales` = fmt(hot$n),
                         `Typical price` = fe_usd(hot$typical_price), Tier = hot$tier, check.names = FALSE, stringsAsFactors = FALSE)
    top_zip <- zg[which.max(zg$mean_log1p_price), ]
    rare_note <- if (top_zip$hot == 0) paste0(
      "The most expensive ZIP, ", top_zip$zip, ", has only ", top_zip$n, " development sales, fewer than the ",
      meta[["zip_min_sales"]], " required, so it gets no hot flag and the average tier; its target encoding is still shrunk toward the overall mean rather than trusted outright.") else ""
    enc_df <- NULL
    if (!is.null(fe$fe_zip_encoding)) {
      ze <- fe$fe_zip_encoding
      ze <- rbind(head(ze, 8L), tail(ze, 5L))
      enc_df <- data.frame(ZIP = ze$zip, `Sales used` = fmt(ze$n), `Encoding rule` = ze$rule,
                           `Typical price` = fe_usd(ze$typical_price), check.names = FALSE, stringsAsFactors = FALSE)
    }
    ab <- fe$fe_ablation
    set_info <- unique(ab[ab$feature_set != "-", c("feature_set", "feature_set_label")])
    set_adds <- c(A = "The 15 numeric source columns, unchanged.",
                  B = "Set A plus the row-wise features log_living, log_lot, has_basement, age, renovated, last_update_year, bath_per_bed.",
                  C = "Set B plus one column: the ZIP target encoding.",
                  D = "Set C plus two columns: zip_hot and zip_tier.",
                                  E = "Set C plus lat, long, dist_seattle_km, dist_bellevue_km.")
    sets_df <- data.frame(Set = set_info$feature_set, Name = set_info$feature_set_label,
                          `What it contains` = unname(set_adds[set_info$feature_set]), check.names = FALSE, stringsAsFactors = FALSE)
    sets_df[["What it contains"]][is.na(sets_df[["What it contains"]])] <- ""
    ab_value <- function(model, set, trim, column) ab[[column]][ab$model == model & ab$feature_set == set & ab$trim == trim]
    model_label <- c("Median price" = "Median baseline", ridge = "Ridge (scaled inputs)", xgboost = "XGBoost (unscaled inputs)")[ab$model]
    ablation_df <- data.frame(
      Model = unname(model_label), `Feature set` = ifelse(ab$feature_set == "-", "-", paste0(ab$feature_set, ": ", ab$feature_set_label)),
      `Outlier trim` = ab$trim, `RMSE (USD)` = fe_usd(ab$rmse_usd), `MAE (USD)` = fe_usd(ab$mae_usd), `Median % error` = pct1(ab$mdape_pct),
      `Within 20%` = pct1(ab$within20_pct), `R-squared (USD)` = num(ab$r2_usd, 2), `RMSE log1p` = num(ab$rmse_log1p, 3),
      check.names = FALSE, stringsAsFactors = FALSE)
    candidates <- ab$model != "Median price"
    is_best <- function(x, high = FALSE) candidates & abs(x - (if (high) max else min)(x[candidates])) < 1e-9
    ablation_mark <- matrix(FALSE, nrow(ablation_df), ncol(ablation_df))
    ablation_mark[, match("RMSE (USD)", names(ablation_df))] <- is_best(ab$rmse_usd)
    ablation_mark[, match("MAE (USD)", names(ablation_df))] <- is_best(ab$mae_usd)
    ablation_mark[, match("Median % error", names(ablation_df))] <- is_best(ab$mdape_pct)
    ablation_mark[, match("Within 20%", names(ablation_df))] <- is_best(ab$within20_pct, TRUE)
    ablation_mark[, match("R-squared (USD)", names(ablation_df))] <- is_best(ab$r2_usd, TRUE)
    ablation_mark[, match("RMSE log1p", names(ablation_df))] <- is_best(ab$rmse_log1p)
    md_of <- function(model, set, trim = "yes") ab_value(model, set, trim, "mdape_pct")
    reading <- paste0(
      "Reading the table (bold marks the best value per column): adding ZIP target encoding (set C) is the biggest single step. It cuts the median percentage error from ",
      pct1(md_of("xgboost", "B")), " (set B) to ", pct1(md_of("xgboost", "C")), " for XGBoost and from ", pct1(md_of("ridge", "B")), " to ", pct1(md_of("ridge", "C")),
      " for Ridge. The hot-ZIP flag and price tier (set D) change the median error by ", num(md_of("xgboost", "D") - md_of("xgboost", "C"), 2), " points for XGBoost and ",
      num(md_of("ridge", "D") - md_of("ridge", "C"), 2), " for Ridge on top of the encoding, so the simpler encoding is enough. Row-wise engineered features (set B) move the median error by ",
      num(md_of("ridge", "B") - md_of("ridge", "A"), 2), " points for Ridge and ", num(md_of("xgboost", "B") - md_of("xgboost", "A"), 2), " for XGBoost relative to the raw features (set A). ",
      "Trimming outliers from the fitting rows changes little: XGBoost on set D reaches ", pct1(md_of("xgboost", "D", "yes")), " with trimming and ", pct1(md_of("xgboost", "D", "no")), " without.",
      if (any(ab$feature_set == "E")) paste0(" Adding coordinates and distances to downtown Seattle and Bellevue (set E) lowers the median error to ", pct1(md_of("xgboost", "E")), " for XGBoost and ", pct1(md_of("ridge", "E")), " for Ridge, against ", pct1(md_of("xgboost", "C")), " and ", pct1(md_of("ridge", "C")), " for set C alone.") else "",
      if (any(ab$r2_usd[candidates] < 0)) " A negative R-squared in dollars means a few predictions, once converted back from the log scale, miss by more than predicting the average would." else "")
    chosen <- fe$fe_holdout[2, ]
    base_h <- fe$fe_holdout[1, ]
    cv_rmse_chosen <- ab$rmse_usd[ab$model == chosen$model & ab$feature_set == chosen$feature_set & ab$trim == chosen$trim]
    holdout_df <- data.frame(
      Stage = fe$fe_holdout$stage, Model = unname(c("Median price" = "Median baseline", ridge = "Ridge", xgboost = "XGBoost")[fe$fe_holdout$model]),
      `Feature set` = fe$fe_holdout$feature_set, `Outlier trim` = fe$fe_holdout$trim, Rows = fmt(fe$fe_holdout$n_rows),
      `RMSE (USD)` = fe_usd(fe$fe_holdout$rmse_usd), `MAE (USD)` = fe_usd(fe$fe_holdout$mae_usd), `Median % error` = pct1(fe$fe_holdout$mdape_pct),
      `Within 20%` = pct1(fe$fe_holdout$within20_pct), `R-squared (USD)` = num(fe$fe_holdout$r2_usd, 2), check.names = FALSE, stringsAsFactors = FALSE)
    dev_max <- as.numeric(meta[["dev_max_price"]])
    hold_max <- as.numeric(meta[["holdout_max_price"]])
    usd_note <- paste0("Dollar RMSE follows the largest sales, so read it with care: cross-validation gives ", fe_usd(cv_rmse_chosen), " while the hold-out gives ", fe_usd(chosen$rmse_usd),
                       ", and the largest sale is ", fe_usd(dev_max), " in the development rows against ", fe_usd(hold_max), " in the hold-out. The median error and the share within 20% are the steadier yardsticks.")
    selection_reason <- "It was chosen by the lowest cross-validated RMSE of log1p price on the development rows. "
    reference_note <- ""
    holdout_text <- paste0(
      "The pipeline uses ", c(ridge = "Ridge", xgboost = "XGBoost")[[chosen$model]],
      " on feature set ", chosen$feature_set, ifelse(chosen$trim == "yes", " with", " without"), " outlier trimming. ", selection_reason, "On the ", fmt(chosen$n_rows),
      " hold-out sales it reaches a median error of ", pct1(chosen$mdape_pct), " against ", pct1(base_h$mdape_pct), " for the median baseline, with ", pct1(chosen$within20_pct),
      " of predictions within 20% of the sale price, MAE ", fe_usd(chosen$mae_usd), " and RMSE ", fe_usd(chosen$rmse_usd), ". ", usd_note, reference_note)
    fe_leakage <- list(
      c("Everything that learns from data is refit inside each fold.", "Imputer medians, scaling statistics, ZIP target encoding, the hot-ZIP flag and tier, and the outlier band are all learned inside one fitting function that is called separately for each cross-validation fold, so each fold learns them from its own training rows only."),
      c("Folds are grouped by property.", paste0(fmt(fe$fe_quality_rules$rows[grepl("property id", fe$fe_quality_rules$rule)]), " rows share a property id with another row; grouping keeps every property entirely in training or entirely in test.")),
      c("Target encoding is cross-fitted.", "While the encoder is being fitted, each training row is encoded from folds that exclude it, so a row never sees its own price. Held-out rows are encoded with statistics from training rows only."),
      c("Held-out rows are never trimmed or labeled.", "The outlier band removes rows from fitting only. Test rows keep every outlier, and their prices never enter an encoding, a scaler, or a band."),
      c("Linear models are scaled, tree models are not.", "Ridge standardizes numeric inputs using the mean and spread of the training fold, because a penalty treats features on different scales unequally. XGBoost receives them unscaled because its splits depend only on the order of values."),
      c("The target transform lives inside the pipeline.", "The fitting function log-transforms the price and the prediction function applies the inverse (expm1) before scoring. It is the R counterpart of scikit-learn's TransformedTargetRegressor, so no metric is computed on a transformed scale by accident."),
      c("A hold-out set stays out of model selection.", paste0(fmt(as.numeric(meta[["holdout_rows"]])), " sales (", fmt(as.numeric(meta[["holdout_groups"]])), " properties, chosen at random before any comparison) were set aside. The pipeline was chosen by cross-validation on the other ", fmt(as.numeric(meta[["development_rows"]])), " sales, then scored on the hold-out (the note under the hold-out table says how many times)."))
    )
    bullets_html <- function(items) paste0('<ul class="insights">', paste0("<li><strong>", escape(vapply(items, `[`, "", 1)), "</strong> ", escape(vapply(items, `[`, "", 2)), "</li>", collapse = ""), "</ul>")
    groups[[length(groups) + 1L]] <- list(
      id = "features", title = "Feature engineering", purpose = "Model inputs without leakage",
      note = "How the raw columns become model inputs, which rows are touched and why, and how each step avoids leaking held-out information. The numbers come from scripts/run_features.R, which writes the CSV files this section reads.",
      sections = list(
        list(id = "fe-quality", title = "Data quality rules", purpose = "Rules and the rows they affect",
             note = "Every rule says how many rows it touches, and nothing is removed silently. The only rows ever excluded are the sales with a non-positive price, which cannot be log-transformed. Price per square foot catches sales whose price does not fit their size; such rows are left out of model fitting inside each fold, never out of evaluation.",
             plots = "fe-ppsf"),
        list(id = "fe-features", title = "Location and engineered features", purpose = "What is built and where it is fitted",
             note = paste0("Location enters in two ways. The file has coordinates, so set E adds latitude, longitude, and the great-circle distance to downtown Seattle and to downtown Bellevue; these are computed from each row alone, so they cannot leak. ZIP code is encoded as well, and these encodings are fitted on training rows only: a target encoding of ZIP (the smoothed average log price of the ZIP's training sales, shrunk toward the overall average for ZIPs with few sales), and a hot-ZIP flag with a four-level price tier (hot means the top fifth of ZIPs that have at least ", meta[["zip_min_sales"]], " training sales). ZIP codes unseen or too rare in training get the average tier and no hot flag. ", if (chosen$feature_set == "E") " The final pipeline uses set E, which had the lowest cross-validated error: the ZIP encoding gives the neighbourhood level and the distances add a smooth measure of position." else ""),
             plots = NULL),
        list(id = "fe-target", title = "Target transform and metrics in USD", purpose = "Log1p target, scored in dollars",
             note = paste0("Price is modeled as log1p(price) inside the fitting pipeline, the R counterpart of scikit-learn's TransformedTargetRegressor: the pipeline log-transforms the target for fitting and inverts predictions with expm1 before scoring, so every figure below is in US dollars on the original scale (RMSE log1p is shown only to connect with the log-scale results earlier). Dollar RMSE is dominated by a few very expensive sales, so MAE, the median percentage error and the share of predictions within 20% are shown next to it. Scores come from 5-fold cross-validation grouped by property on the ", fmt(as.numeric(meta[["development_rows"]])), " development sales; the other ", fmt(as.numeric(meta[["holdout_rows"]])), " are the hold-out set described in the next subsection."),
             plots = NULL),
        list(id = "fe-leakage", title = "Leakage controls and scaling", purpose = "How held-out information is kept out",
             note = "The rules that keep every score honest, followed by the hold-out result.",
             plots = NULL)))
    glossary_extra <- list(
      c("Target transform", "y'=\\ln(1+y)\n\\hat y=e^{\\hat y'}-1"), c("Standardization", "z=\\dfrac{x-\\bar{x}_{\\mathrm{train}}}{s_{\\mathrm{train}}}"), c("Target encoding", "\\mathrm{enc}(z)=\\lambda_z\\,\\bar{y}_z+(1-\\lambda_z)\\,\\bar{y}\n\\lambda_z=\\dfrac{n_z}{n_z+m}"),
      c("Outlier trim band", "r_i=\\dfrac{\\mathrm{price}_i}{\\mathrm{living\\ sq\\ ft}_i}\n\\big[P_{1}(r),\\ P_{99}(r)\\big]\\ \\text{from training rows}"), c("Error metrics (USD)", "\\mathrm{MAE}=\\dfrac{1}{n}\\sum_i\\left|y_i-\\hat y_i\\right|\n\\mathrm{RMSE}=\\sqrt{\\dfrac{1}{n}\\sum_i(y_i-\\hat y_i)^2}\n\\mathrm{APE}_i=\\dfrac{\\left|y_i-\\hat y_i\\right|}{y_i}\n\\text{median error}=100\\cdot\\mathrm{median}_i\\,\\mathrm{APE}_i\n\\text{within 20\\%}=100\\cdot\\dfrac{1}{n}\\sum_i\\mathbf{1}\\left[\\mathrm{APE}_i\\le 0.2\\right]"))
  }
  ev_dir <- file.path(output_dir, "modeling")
  ev_names <- c("ev_design", "ev_models", "ev_cv", "ev_test")
  ev <- NULL
  if (all(file.exists(file.path(ev_dir, paste0(ev_names, ".csv"))))) {
    ev <- setNames(lapply(ev_names, function(f) utils::read.csv(file.path(ev_dir, paste0(f, ".csv")), stringsAsFactors = FALSE, check.names = FALSE)), ev_names)
  }
  ev_glossary <- list()
  if (!is.null(ev)) {
    e_usd <- function(x) paste0("$", formatC(round(x), big.mark = ",", format = "d"))
    e_pct <- function(x, d = 1) paste0(formatC(x, digits = d, format = "f"), "%")
    e_num <- function(x, d = 2) formatC(x, digits = d, format = "f")
    pm_sign <- "\u00b1"
    dz <- setNames(as.character(ev$ev_design$value), ev$ev_design$key)
    labels <- setNames(ev$ev_models$label, ev$ev_models$model)
    by_model <- function(d) d[match(ev$ev_models$model, d$model), ]
    cv_random <- by_model(ev$ev_cv[ev$ev_cv$scenario == "random", ])
    cv_time <- by_model(ev$ev_cv[ev$ev_cv$scenario == "time", ])
    test_random <- by_model(ev$ev_test[ev$ev_test$scenario == "random", ])
    test_time <- by_model(ev$ev_test[ev$ev_test$scenario == "time", ])
    design_df <- data.frame(
      Scenario = c("Random split", "Time-based split"),
      `Training rows` = fmt(as.numeric(c(dz[["random_train_rows"]], dz[["time_train_rows"]]))),
      `Test rows` = fmt(as.numeric(c(dz[["random_test_rows"]], dz[["time_test_rows"]]))),
      `How the split is made` = c(
        paste0("Random 80/20 split by property id with random_state ", dz[["seed"]], ". It is the same split as the hold-out in section {{fe-leakage}}."),
        paste0("The earliest sales (", dz[["time_train_start"]], " to ", dz[["time_train_end"]], ") train and the latest (", dz[["time_test_start"]], " to ", dz[["time_test_end"]],
               ") test, cut between calendar days. ", dz[["time_test_rows_sharing_property_with_train"]], " test rows share a property id with a training row (a resale of a house sold earlier).")),
      check.names = FALSE, stringsAsFactors = FALSE)
    models_df <- data.frame(Model = ev$ev_models$label, Family = ev$ev_models$family, `Inputs scaled` = ev$ev_models$scaled,
                            Hyperparameters = ev$ev_models$tuning, check.names = FALSE, stringsAsFactors = FALSE)
    cv_table <- function(d) data.frame(
      Model = unname(labels[d$model]),
      `RMSE (USD)` = paste0(e_usd(d$rmse_usd_mean), " ", pm_sign, " ", e_usd(d$rmse_usd_std)),
      `MAE (USD)` = paste0(e_usd(d$mae_usd_mean), " ", pm_sign, " ", e_usd(d$mae_usd_std)),
      `R-squared` = paste0(e_num(d$r2_usd_mean), " ", pm_sign, " ", e_num(d$r2_usd_std)),
      MAPE = paste0(e_pct(d$mape_pct_mean), " ", pm_sign, " ", e_pct(d$mape_pct_std)),
      `Median abs. error (USD)` = paste0(e_usd(d$medae_usd_mean), " ", pm_sign, " ", e_usd(d$medae_usd_std)),
      `Fit time per fold (s)` = paste0(e_num(d$fit_seconds_mean, 2), " ", pm_sign, " ", e_num(d$fit_seconds_std, 2)),
      check.names = FALSE, stringsAsFactors = FALSE)
    is_best <- function(x, high = FALSE) abs(x - (if (high) max else min)(x)) < 1e-9
    cv_mark <- function(d) {
      m <- matrix(FALSE, nrow(d), 7L)
      m[, 2] <- is_best(d$rmse_usd_mean); m[, 3] <- is_best(d$mae_usd_mean); m[, 4] <- is_best(d$r2_usd_mean, TRUE)
      m[, 5] <- is_best(d$mape_pct_mean); m[, 6] <- is_best(d$medae_usd_mean); m[, 7] <- is_best(d$fit_seconds_mean)
      m
    }
    test_table <- function(d) data.frame(
      Model = unname(labels[d$model]), `RMSE (USD)` = e_usd(d$rmse_usd), `MAE (USD)` = e_usd(d$mae_usd), `R-squared` = e_num(d$r2_usd),
      MAPE = e_pct(d$mape_pct), `Median abs. error (USD)` = e_usd(d$medae_usd), `Train time (s)` = e_num(d$train_seconds, 2),
      `Predict time (s)` = e_num(d$predict_seconds, 3), `Predict ms per 1,000 rows` = e_num(d$predict_ms_per_1000, 1),
      check.names = FALSE, stringsAsFactors = FALSE)
    test_mark <- function(d) {
      m <- matrix(FALSE, nrow(d), 9L)
      m[, 2] <- is_best(d$rmse_usd); m[, 3] <- is_best(d$mae_usd); m[, 4] <- is_best(d$r2_usd, TRUE); m[, 5] <- is_best(d$mape_pct)
      m[, 6] <- is_best(d$medae_usd); m[, 7] <- is_best(d$train_seconds); m[, 8] <- is_best(d$predict_seconds); m[, 9] <- is_best(d$predict_ms_per_1000)
      m
    }
    signed_pct <- function(x) ifelse(abs(x) < 0.5, "0%", sprintf("%+.0f%%", x))
    change <- 100 * (test_time$medae_usd / test_random$medae_usd - 1)
    compare_df <- data.frame(
      Model = unname(labels[test_random$model]),
      `Median abs. error, random split` = e_usd(test_random$medae_usd), `Median abs. error, time split` = e_usd(test_time$medae_usd),
      Change = signed_pct(change), `MAPE, random split` = e_pct(test_random$mape_pct), `MAPE, time split` = e_pct(test_time$mape_pct),
      `R-squared, random split` = e_num(test_random$r2_usd), `R-squared, time split` = e_num(test_time$r2_usd),
      check.names = FALSE, stringsAsFactors = FALSE)
    lin <- c("ols", "ridge", "lasso", "elasticnet")
    tre <- c("rf", "gbm", "xgboost")
    rng_txt <- function(values) paste0(e_usd(min(values)), " to ", e_usd(max(values)))
    sorted_cv <- cv_random[order(cv_random$medae_usd_mean), ]
    gap <- sorted_cv$medae_usd_mean[2] - sorted_cv$medae_usd_mean[1]
    cv_reading <- paste0(
      "By cross-validated median absolute error ", labels[[sorted_cv$model[1]]], " is best at ", e_usd(sorted_cv$medae_usd_mean[1]), " and ", labels[[tail(sorted_cv$model, 1)]],
      " is worst at ", e_usd(tail(sorted_cv$medae_usd_mean, 1)), ". The four linear models span ", rng_txt(cv_random$medae_usd_mean[cv_random$model %in% lin]),
      " and the three tree-based models ", rng_txt(cv_random$medae_usd_mean[cv_random$model %in% tre]), ". For the best model the standard deviation across the ", cv_random$n_folds[1],
      " folds is ", e_usd(sorted_cv$medae_usd_std[1]), "; the runner-up, ", labels[[sorted_cv$model[2]]], ", is ", e_usd(gap), " behind, ",
      if (gap < sorted_cv$medae_usd_std[1]) "within one standard deviation, so the two are not clearly separated." else "more than one standard deviation, so it is clearly behind.")
    best_test <- test_random[which.min(test_random$medae_usd), ]
    fastest_fit <- test_random[which.min(test_random$train_seconds), ]
    slowest_fit <- test_random[which.max(test_random$train_seconds), ]
    fastest_pred <- test_random[which.min(test_random$predict_ms_per_1000), ]
    slowest_pred <- test_random[which.max(test_random$predict_ms_per_1000), ]
    test_reading <- paste0(
      "On the ", fmt(test_random$test_rows[1]), " test sales ", labels[[best_test$model]], " has the lowest median absolute error (", e_usd(best_test$medae_usd), ", MAPE ", e_pct(best_test$mape_pct),
      ", R-squared ", e_num(best_test$r2_usd), "). Training on all training rows takes ", e_num(fastest_fit$train_seconds, 2), " s for ", labels[[fastest_fit$model]], " and ",
      e_num(slowest_fit$train_seconds, 2), " s for ", labels[[slowest_fit$model]], "; prediction costs ", e_num(fastest_pred$predict_ms_per_1000, 1), " ms per 1,000 rows for ", labels[[fastest_pred$model]],
      " and ", e_num(slowest_pred$predict_ms_per_1000, 1), " ms for ", labels[[slowest_pred$model]], ". Times are wall-clock on this machine; random forest and XGBoost use 4 threads.")
    worse <- labels[test_random$model][change > 10]
    r2_direction <- if (all(test_time$r2_usd < test_random$r2_usd)) "falls for every model" else "differs between the two splits"
    has_max <- all(c("time_test_max_price", "random_test_max_price") %in% names(dz))
    r2_note <- if (has_max && as.numeric(dz[["time_test_max_price"]]) > 2 * as.numeric(dz[["random_test_max_price"]])) paste0(
      " Dollar R-squared ", r2_direction, " (", e_num(mean(test_random$r2_usd)), " on average on the random split against ", e_num(mean(test_time$r2_usd)),
      " on the time split), mainly because of a few very large sales: the time-split test rows contain a sale of ", e_usd(as.numeric(dz[["time_test_max_price"]])),
      ", against a largest test sale of ", e_usd(as.numeric(dz[["random_test_max_price"]])), " in the random split, and single large sales dominate the variance R-squared measures", if (all(c("r2_usd_without_largest_sale") %in% names(test_time))) paste0(". Without the largest sale of each split the average dollar R-squared is ", e_num(mean(test_random$r2_usd_without_largest_sale)), " on the random split and ", e_num(mean(test_time$r2_usd_without_largest_sale)), " on the time split.") else ".", " The median absolute error, which such sales cannot move much, changes little.") else ""
    time_reading <- paste0(
      "Under the time-based split the median absolute error changes by ", signed_pct(mean(change)), " on average across models (from ", signed_pct(min(change)), " to ", signed_pct(max(change)), "). ",
      if (length(worse)) paste0("It rises by more than 10% for ", paste(worse, collapse = ", "), ". ") else "No model's median absolute error rises by more than 10%. ",
      "The best model on the time split is ", labels[[test_time$model[which.min(test_time$medae_usd)]]], " (", e_usd(min(test_time$medae_usd)), "), ",
      if (identical(order(test_random$medae_usd), order(test_time$medae_usd))) "and the ranking of all models is the same as on the random split." else "and the ranking of models differs from the random split.",
      " The sales cover ", dz[["first_sale"]], " to ", dz[["last_sale"]], " (about ", round(as.numeric(as.Date(dz[["last_sale"]]) - as.Date(dz[["first_sale"]])) / 30.4), " months), so this checks drift within a single year, and the test months differ in season from the training months.", r2_note)
    ev_glossary <- list(c("MAPE and median absolute error", "\\mathrm{MAPE}=\\dfrac{100}{n}\\sum_i\\dfrac{\\left|y_i-\\hat y_i\\right|}{y_i}\n\\mathrm{MedAE}=\\mathrm{median}_i\\left|y_i-\\hat y_i\\right|"), c("Penalized linear models", "\\text{Ridge: }\\ \\min_\\beta\\ \\sum_i(y_i-\\hat y_i)^2+\\alpha\\sum_j\\beta_j^2\n\\text{Lasso: }\\ \\min_\\beta\\ \\sum_i(y_i-\\hat y_i)^2+\\alpha\\sum_j\\left|\\beta_j\\right|\n\\text{Elastic net: }\\ \\min_\\beta\\ \\sum_i(y_i-\\hat y_i)^2+\\alpha\\Big(\\rho\\sum_j\\left|\\beta_j\\right|+\\tfrac{1-\\rho}{2}\\sum_j\\beta_j^2\\Big)"), c("CV mean and standard deviation", "\\bar m=\\dfrac{1}{K}\\sum_{k=1}^{K}m_k\ns=\\sqrt{\\dfrac{1}{K-1}\\sum_{k=1}^{K}\\left(m_k-\\bar m\\right)^2}"))
    groups[[length(groups) + 1L]] <- list(
      id = "evaluation", title = "Data split and model evaluation", purpose = "Train/test, cross-validation, timing",
      note = paste0("Seven models are trained on the same inputs and judged by the same metrics. Numbers come from scripts/run_models.R, which writes the CSV files this section reads."),
      sections = list(
        list(id = "ev-design", title = "Splits, cross-validation, and models", purpose = "How the comparison is set up",
             note = paste0("Every model uses feature set ", dz[["feature_set"]], " from section {{fe-target}} (", dz[["feature_set_label"]], "), with any ZIP encoding fitted inside each fold. Price is modeled as log1p(price) inside the fitting pipeline and predictions are inverted with expm1, so every metric is in US dollars on the original scale. Linear models receive scaled inputs and tree models do not. Outlier rows (price per square foot in the lowest or highest 1% of the training rows) are left out of fitting only. Cross-validation is ", dz[["cv_splits"]], "-fold, grouped by property, repeated ", dz[["cv_repeats"]],
                           " times with the groups reshuffled, so each metric has ", as.numeric(dz[["cv_splits"]]) * as.numeric(dz[["cv_repeats"]]), " values reported as mean and standard deviation. The metrics are RMSE, MAE, R-squared, MAPE and median absolute error; train and predict times are recorded for each model. A time-based split is added as a second scenario because the file has a sale date."),
             plots = NULL),
        list(id = "ev-cv", title = "Cross-validation results", purpose = "Mean and spread over the folds, random split",
             note = "Mean and standard deviation over all folds on the training rows of the random split. Bold marks the best mean in each column (for R-squared the highest, otherwise the lowest).",
             plots = NULL),
        list(id = "ev-test", title = "Test results and timing", purpose = "One fit on all training rows, scored on the test rows",
             note = "Each model is refitted on all training rows and scored once on the test rows of the random split. Train time is one fit on all training rows; predict time is one call on the test rows.",
             plots = NULL),
        list(id = "ev-time", title = "Time-based split", purpose = "Does the ranking survive predicting the future?",
             note = "The same models are retrained on the earliest 80% of sale days and scored on the latest days, then compared with the random split. Change is the relative change in median absolute error.",
             plots = NULL)))

  }
  h <- list(escape = escape, html_table = html_table, chart = chart,
            bullets = function(items) paste0('<ul class="insights">', paste0("<li><strong>", escape(vapply(items, `[`, "", 1)), "</strong> ", escape(vapply(items, `[`, "", 2)), "</li>", collapse = ""), "</ul>"))
  parts <- report_model_parts(output_dir, eda, fe, ev, h)
  extra_html <- parts$html
  find_section <- function(id) {
    for (group in groups) for (section in group$sections) if (identical(section$id, id)) return(section)
    NULL
  }
  pick <- function(ids) Filter(Negate(is.null), lapply(ids, find_section))
  find_group <- function(id) {
    for (group in groups) if (identical(group$id, id)) return(group)
    NULL
  }
  recs0 <- eda$data
  dates <- range(recs0$sale_date)
  money <- function(x) paste0("$", formatC(round(x), big.mark = ",", format = "d"))
  prof <- eda$tables$profile
  ns <- eda$tables$numeric_summary
  range_text <- function(v) {
    i <- match(v, ns$variable)
    if (is.na(i)) "" else paste0(formatC(ns$min[i], format = "fg", digits = 6, big.mark = ","), " to ", formatC(ns$max[i], format = "fg", digits = 6, big.mark = ","))
  }
  schema_df <- data.frame(Column = prof$variable, Type = prof$type, Missing = fmt(prof$missing_n), `Distinct values` = fmt(prof$unique_n),
                          `Range (retained records)` = unname(vapply(prof$variable, function(v) if (v == "date") paste(format(dates, "%Y-%m-%d"), collapse = " to ") else range_text(v), "")),
                          check.names = FALSE, stringsAsFactors = FALSE)
  audit_value <- function(name) eda$audit$count[match(name, eda$audit$check)]
  facts_df <- data.frame(
    Fact = c("Source records", "Source columns", "Records retained for analysis", "Records excluded by validation", "Missing cells in the source", "Exact duplicate rows",
             "Sales with a non-positive price", "Distinct properties (by id)", "Properties sold more than once", "Renovation year earlier than build year",
             "Living area different from above-ground plus basement area", "ZIP codes", "Sale period"),
    Value = c(fmt(eda$raw_n), fmt(nrow(prof)), fmt(eda$clean_n), fmt(eda$excluded_n), fmt(sum(prof$missing_n)), fmt(audit_value("exact_duplicates")),
              fmt(audit_value("zero_or_negative_price")), fmt(audit_value("unique_properties")), fmt(audit_value("repeated_property_groups")),
              fmt(audit_value("renovation_before_construction")), fmt(audit_value("living_area_identity_mismatches")), fmt(length(unique(recs0$zipcode))),
              paste(format(dates, "%d %B %Y"), collapse = " to ")),
    check.names = FALSE, stringsAsFactors = FALSE)
  extra_html[["data-schema"]] <- paste0('<p class="note">Size and validation:</p>', html_table(facts_df, "dt text"), '<p class="note">Every source column:</p>', html_table(schema_df, "dt text"))
  schema_section <- list(id = "data-schema", title = "Size, schema, and quality checks", purpose = "What the file contains",
    note = paste0("The file holds ", fmt(eda$raw_n), " sales described by ", nrow(prof), " columns. Validation checks numbers, dates, ranges and ratings, and excludes ", fmt(eda$excluded_n),
                  " records; the first table lists the checks that matter for modeling, the second lists every column with its type, missing and distinct counts and, for numbers, the range in the retained records."),
    plots = NULL)

  kpi <- function(value, label, sub) paste0('<div class="kpi"><div class="kpi-value">', escape(value), '</div><div class="kpi-label">', escape(label), '</div><div class="kpi-sub">', escape(sub), '</div></div>')
  data_cards <- paste0('<div class="kpis">', kpi(fmt(nrow(recs0)), "House sales", paste(format(dates, "%b %Y"), collapse = " to ")),
                       kpi(money(median(recs0$price)), "Median sale price", paste0("mean ", money(mean(recs0$price)))),
                       kpi(fmt(length(unique(recs0$zipcode))), "ZIP codes", paste0(fmt(length(unique(recs0$property_id))), " properties")),
                       kpi(as.character(nrow(prof)), "Source columns", "no missing values"), '</div>')
  if (sum(prof$missing_n) > 0L) data_cards <- sub("no missing values", paste0(fmt(sum(prof$missing_n)), " missing cells"), data_cards, fixed = TRUE)
  data_bullet <- c("Data.", paste0(fmt(nrow(recs0)), " house sales in King County, Washington (the Seattle area) from ", format(dates[1], "%B %Y"), " to ", format(dates[2], "%B %Y"),
                                   ", across ", length(unique(recs0$zipcode)), " ZIP codes. The median price is ", money(median(recs0$price)), " and the mean ", money(mean(recs0$price)),
                                   "; price is strongly right-skewed (skewness ", formatC(eda$tables$price_summary$skewness[1], digits = 1, format = "f"), "), so models work on its logarithm."))
  summary_html <- paste0(data_cards, parts$summary_cards, h$bullets(c(list(data_bullet), parts$summary_bullets)),
                         '<p class="note">The sections that follow give the evidence: data, exploration, features, method, results, tuning, the final model and its interpretation, limitations, and how to reproduce the run.</p>')
  extra_html[["ev-caveats"]] <- html_table(parts$limits_df, "dt text lim")
  extra_html[["next-steps"]] <- html_table(parts$next_df, "dt text nxt")
  pkg_version <- function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) "not installed")
  seed_of <- function(values, key = "seed") if (key %in% names(values)) values[[key]] else "not recorded"
  seed_rows <- list(
    if (!is.null(fe)) c("Hold-out split and feature-engineering comparison (run_features.R)", seed_of(meta)),
    if (!is.null(ev)) c("Models and splits (run_models.R)", seed_of(dz)),
    if (!is.null(parts$tu)) c("Hyperparameter search (run_tuning.R)", seed_of(setNames(as.character(parts$tu$tune_meta$value), parts$tu$tune_meta$key))),
    if (!is.null(parts$fi)) c("Final model, learning curve, SHAP sample (run_final.R)", seed_of(setNames(as.character(parts$fi$final_meta$value), parts$fi$final_meta$key))))
  seed_rows <- Filter(Negate(is.null), seed_rows)
  env_df <- data.frame(
    Item = c("R", "Platform", "Operating system", "glmnet", "ranger", "xgboost", "gbm", "Data file checksum (MD5)", "Report generated",
             vapply(seed_rows, `[`, "", 1)),
    Value = c(R.version.string, R.version$platform, paste(Sys.info()[["sysname"]], Sys.info()[["release"]]), pkg_version("glmnet"), pkg_version("ranger"),
              pkg_version("xgboost"), pkg_version("gbm"), eda$source_md5, format(Sys.time(), "%Y-%m-%d %H:%M"),
              if (length(seed_rows)) paste0("seed ", vapply(seed_rows, `[`, "", 2)) else character(0)),
    check.names = FALSE, stringsAsFactors = FALSE)
  extra_html[["appendix-env"]] <- paste0(html_table(env_df, "dt text"),
    '<p class="note">All random choices (splits, folds, search candidates, samples) are seeded, so rerunning the commands below on the same data and package versions reproduces the tables. Timings depend on the machine.</p>')

  new_groups <- list()
  add_group <- function(g) if (length(g$sections) || !is.null(g$html)) new_groups[[length(new_groups) + 1L]] <<- g
  add_group(list(id = "summary", title = "Executive summary", purpose = "Key results at a glance",
                 note = "The headline numbers and findings, computed from the pipeline's outputs.", sections = list(), html = summary_html))
  add_group(list(id = "data", title = "Data overview", purpose = "Size, schema, and quality",
                 note = "How big the data are, what each column holds, and what the quality checks found.",
                 sections = c(list(schema_section), pick("missingness"))))
  eda_group <- find_group("eda")
  eda_group$sections <- pick(c("price", "distributions", "relations", "segments", "vif", "insights"))
  eda_group$note <- "The price distribution, every column, relationships with price, price by location, age and quality, collinearity, and the main insights."
  add_group(eda_group)
  add_group(find_group("features"))
  add_group(list(id = "method", title = "Methodology", purpose = "Splits, cross-validation, metrics, and leakage control",
                 note = "How the models are compared: the train and test splits, grouped cross-validation, the metrics, and the safeguards against leakage. Numbers come from scripts/run_models.R.",
                 sections = pick("ev-design")))
  add_group(list(id = "results", title = "Results", purpose = "Model leaderboard, timing, and the time-based split",
                 note = "Seven models trained on the same inputs and judged by the same metrics. Tables can be sorted by clicking a column heading.",
                 sections = pick(c("ev-cv", "ev-test", "ev-time"))))
  add_group(parts$groups$tuning)
  add_group(parts$groups$final)
  add_group(parts$groups$interp)
  add_group(list(id = "limits", title = "Limitations, risks, and next steps", purpose = "What the results cannot say",
                 note = "Limits to keep in mind when using the numbers, and the changes most likely to improve them.",
                 sections = list(list(id = "ev-caveats", title = "Limitations and risks", purpose = "What these numbers cannot say", note = "Each row names a limit and says what it means for the numbers in this report. Numbers in the rows are computed from the report's own results.", plots = NULL),
                                 list(id = "next-steps", title = "Directions for improvement", purpose = "What to do next", note = "Ordered by expected value for the effort, which is a judgement and not a measurement. Each row gives the evidence in this report that motivates it and a concrete way to check it.", plots = NULL))))
  add_group(list(id = "appendix", title = "Appendix", purpose = "Environment and reproducibility",
                 note = "Software versions, seeds, and the commands that rebuild this report.",
                 sections = list(list(id = "appendix-env", title = "Environment, seeds, and data fingerprint", purpose = "What produced these numbers", note = "Versions are read from the R session that built this report.", plots = NULL),
                                 list(id = "appendix-repro", title = "How to reproduce, and the underlying files", purpose = "Commands and downloads",
                                      note = "Run the commands in this order from the project directory. Each script writes CSV files that the next one, and this report, read.", plots = NULL))))
  groups <- new_groups
  ref_map <- list()
  for (gi in seq_along(groups)) {
    ref_map[[groups[[gi]]$id]] <- as.character(gi)
    for (k in seq_along(groups[[gi]]$sections)) ref_map[[groups[[gi]]$sections[[k]]$id]] <- paste0(gi, ".", k)
  }
  resolve_refs <- function(line) {
    hits <- unique(regmatches(line, gregexpr("\\{\\{[a-z-]+\\}\\}", line))[[1]])
    for (hit in hits) {
      id <- gsub("[{}]", "", hit)
      line <- gsub(hit, if (!is.null(ref_map[[id]])) ref_map[[id]] else "(not generated)", line, fixed = TRUE)
    }
    line
  }
  usd <- function(x) ifelse(x < 0, paste0("-$", formatC(round(-x), big.mark = ",", format = "d")),
                            paste0("$", formatC(round(x), big.mark = ",", format = "d")))
  recs <- eda$data
  ps <- eda$tables$price_summary
  pr <- ps[ps$variable == "price", ]
  pl <- ps[ps$variable == "log_price", ]
  price_stats_df <- data.frame(
    Statistic = c("Mean (log column: geometric mean)", "Median", "Skewness", "Excess kurtosis",
                  "Tukey fences", "Below / above the fences", "Beyond the far fences (below / above)"),
    `Raw price` = c(usd(pr$mean), usd(pr$median), num(pr$skewness, 2), num(pr$excess_kurtosis, 1),
                    paste0(usd(pr$fence_low), " to ", usd(pr$fence_high)),
                    paste0(fmt(pr$below_fence), " / ", fmt(pr$above_fence)),
                    paste0(fmt(pr$below_extreme), " / ", fmt(pr$above_extreme))),
    `Log price` = c(usd(exp(pl$mean)), usd(exp(pl$median)), num(pl$skewness, 2), num(pl$excess_kurtosis, 1),
                    paste0(usd(exp(pl$fence_low)), " to ", usd(exp(pl$fence_high))),
                    paste0(fmt(pl$below_fence), " / ", fmt(pl$above_fence)),
                    paste0(fmt(pl$below_extreme), " / ", fmt(pl$above_extreme))),
    check.names = FALSE, stringsAsFactors = FALSE)
  by_price <- order(recs$price)
  pick <- c(rev(tail(by_price, 5L)), head(by_price, 5L))
  extremes_df <- data.frame(
    Group = rep(c("Highest", "Lowest"), each = 5L), Price = usd(recs$price[pick]),
    `Living sq ft` = fmt(recs$sqft_living[pick]), `Price per sq ft` = usd(recs$price[pick] / recs$sqft_living[pick]),
    Bedrooms = recs$bedrooms[pick], Grade = recs$grade[pick], ZIP = recs$zipcode[pick],
    check.names = FALSE, stringsAsFactors = FALSE)
  price_stats_html <- paste0(html_table(price_stats_df), '<p class="note">The ten most extreme sales:</p>', html_table(extremes_df))

  cr <- eda$tables$correlations
  cr <- cr[cr$variable %in% names(spec_labels), ]
  cr <- cr[order(-abs(cr$spearman_price)), ]
  label_of <- function(v) unname(spec_labels[v])
  lead <- head(cr, 4L)
  weak <- cr[abs(cr$spearman_price) < 0.1, ]
  living <- cr[cr$variable == "sqft_living", ]
  zs <- eda$tables$zip_summary
  zs20 <- zs[zs$n >= 20, ]
  zip_r2 <- summary(stats::lm(log(price) ~ zipcode, data = recs))$adj.r.squared
  grade_r2 <- summary(stats::lm(log(price) ~ factor(grade), data = recs))$adj.r.squared
  zip_lo <- zs20[which.min(zs20$median_price), ]
  zip_hi <- zs20[which.max(zs20$median_price), ]
  dec <- eda$tables$decade_summary
  dec_old <- dec[dec$decade < 1940, ]
  dec_new <- dec[dec$decade >= 1990, ]
  dec_low <- dec[which.min(dec$median_price), ]
  dec_ppsf_low <- dec[which.min(dec$median_price_per_sqft), ]
  dec_small <- dec[which.min(dec$median_sqft_living), ]
  dec_big <- dec[which.max(dec$median_sqft_living), ]
  gs <- eda$tables$group_summary
  grp <- function(variable, level) gs[gs$variable == variable & gs$level == as.character(level), ]
  top_sale <- recs[which.max(recs$price), ]
  bottom_sale <- recs[which.min(recs$price), ]
  insights <- list(
    c("Price is extremely right-skewed, so model it on the log scale.",
      paste0("Skewness is ", num(pr$skewness, 1), " on the raw scale and ", num(pl$skewness, 2), " after taking logs. The mean (", usd(pr$mean),
             ") sits ", num(100 * (pr$mean / pr$median - 1), 0), "% above the median (", usd(pr$median),
             "). Log price is close to symmetric, although its tails are still heavier than a normal curve (excess kurtosis ", num(pl$excess_kurtosis, 1), ").")),
    c("A handful of very expensive sales dominate raw-scale statistics.",
      paste0(fmt(pr$above_fence), " sales lie above the raw Tukey fence (", usd(pr$fence_high), "); on the log scale ", fmt(pl$above_fence),
             " lie above and ", fmt(pl$below_fence), " below the fences (", usd(exp(pl$fence_low)), " to ", usd(exp(pl$fence_high)),
             "). The most expensive sale is ", usd(top_sale$price), " for ", fmt(top_sale$sqft_living), " sq ft in ZIP ", top_sale$zipcode, " (",
             usd(top_sale$price / top_sale$sqft_living), " per sq ft against a median of ", usd(median(recs$price / recs$sqft_living)), "); the cheapest is ",
             usd(bottom_sale$price), " for ", fmt(bottom_sale$sqft_living), " sq ft in ZIP ", bottom_sale$zipcode,
             ". Large prices are plausible for large, high-grade homes, so these sales stay in the data and are flagged, not removed.")),
    c("Size and build quality matter most among the numeric features.",
      paste0("Spearman correlation with price: ", paste0(label_of(lead$variable), " ", num(lead$spearman_price, 2), collapse = ", "),
             ". Compare the Pearson columns in the chart: the Pearson correlation of living area is ",
             num(living$pearson_log_price, 2), " with log price and ", num(living$pearson_price, 2), " with raw price. ",
             paste(label_of(weak$variable), collapse = ", "), " show almost no monotone relation with price (absolute Spearman correlation below 0.10).")),
    c("Location and grade each explain a large share of price.",
      paste0("ZIP code alone explains ", num(100 * zip_r2, 1), "% of the variance in log price (adjusted R-squared), and grade alone ", num(100 * grade_r2, 1),
             "%. Among the ", nrow(zs20), " ZIP codes with at least 20 sales, the median price runs from ", usd(zip_lo$median_price), " (ZIP ",
             zip_lo$zipcode, ") to ", usd(zip_hi$median_price), " (ZIP ", zip_hi$zipcode, "), a ratio of ", num(zip_hi$median_price / zip_lo$median_price, 1),
             " (highest over lowest). The map shows the pattern: the highest prices cluster around Lake Washington and the Eastside, and the lowest in the south of the county.")),
    c("Year built is weakly and non-monotonically related to price, and it is entangled with size.",
      paste0("Median price is ", usd(min(dec_old$median_price)), " to ", usd(max(dec_old$median_price)), " for homes built before 1940, falls to ",
             usd(dec_low$median_price), " in the ", dec_low$decade, "s, and is ", usd(min(dec_new$median_price)), " to ", usd(max(dec_new$median_price)),
             " from the 1990s on. Median living area ranges from ", fmt(dec_small$median_sqft_living), " sq ft (", dec_small$decade, "s) to ",
             fmt(dec_big$median_sqft_living), " (", dec_big$decade, "s), while price per square foot falls from ", usd(dec$median_price_per_sqft[1]),
             " for the ", dec$decade[1], "s to ", usd(dec_ppsf_low$median_price_per_sqft), " for the ", dec_ppsf_low$decade, "s.")),
    c("Grade, waterfront, and view separate prices more than condition does.",
      paste0("Median price is ", usd(grp("grade", 7)$median_price), " for grade 7 (", fmt(grp("grade", 7)$n), " sales), ", usd(grp("grade", 9)$median_price), " for grade 9 and ",
             usd(grp("grade", 11)$median_price), " for grade 11. For condition it is ", paste0(usd(vapply(3:5, function(l) grp("condition", l)$median_price, numeric(1))), " at ", 3:5, collapse = ", "),
             "; conditions 1 and 2 cover only ", sum(gs$n[gs$variable == "condition" & gs$level %in% c("1", "2")]),
             " sales, too few to read. The ", grp("waterfront", 1)$n, " waterfront sales have a median of ",
             usd(grp("waterfront", 1)$median_price), " against ", usd(grp("waterfront", 0)$median_price), "; homes with the best view (4) have ",
             usd(grp("view", 4)$median_price), " against ", usd(grp("view", 0)$median_price), " with no view.")),
    c("Living area is exactly above-ground plus basement area.",
      paste0("Those three features cannot all enter a regression. After dropping sqft_living the largest VIF is ",
             num(max(reduced_vif$vif, na.rm = TRUE), 2), " (section {{vif}})."))
  )
  insights_html <- paste0('<ul class="insights">', paste0("<li><strong>", escape(vapply(insights, `[`, "", 1)), "</strong> ",
                                                         escape(vapply(insights, `[`, "", 2)), "</li>", collapse = ""), "</ul>")
  glossary <- list(
    c("Tukey's fences",
      "\\text{fences}=\\big[\\,Q_1-1.5\\,\\mathrm{IQR},\\ \\ Q_3+1.5\\,\\mathrm{IQR}\\,\\big]\n\\text{far fences}=\\big[\\,Q_1-3\\,\\mathrm{IQR},\\ \\ Q_3+3\\,\\mathrm{IQR}\\,\\big]"),
    c("Skewness",
      "m_k=\\frac{1}{n}\\sum_{i=1}^{n}(x_i-\\bar{x})^{k}\n\\text{skewness}=\\dfrac{m_3}{m_2^{3/2}}"),
    c("Excess kurtosis",
      "m_k=\\frac{1}{n}\\sum_{i=1}^{n}(x_i-\\bar{x})^{k}\n\\text{excess kurtosis}=\\dfrac{m_4}{m_2^{2}}-3"),
    c("Pearson correlation",
      "r=\\dfrac{S_{xy}}{\\sqrt{S_{xx}\\,S_{yy}}}\nS_{ab}=\\sum_{i=1}^{n}(a_i-\\bar{a})(b_i-\\bar{b})"),
    c("Spearman correlation",
      "\\rho=r\\big(\\mathrm{rank}(x),\\,\\mathrm{rank}(y)\\big)"),
    c("VIF",
      "\\mathrm{VIF}_j=\\dfrac{1}{1-R_j^{2}}"),
    c("R-squared / adjusted",
      "R^{2}=1-\\dfrac{\\sum_i (y_i-\\hat y_i)^2}{\\sum_i (y_i-\\bar y)^2}\nR^{2}_{\\mathrm{adj}}=1-(1-R^{2})\\,\\dfrac{n-1}{n-p-1}")
  )
  if (!is.null(fe) && any(fe$fe_ablation$feature_set == "E")) glossary_extra <- c(glossary_extra, list(c("Great-circle (haversine) distance", "d=2R\\arcsin\\sqrt{\\sin^2\\dfrac{\\varphi_2-\\varphi_1}{2}+\\cos\\varphi_1\\cos\\varphi_2\\sin^2\\dfrac{\\lambda_2-\\lambda_1}{2}}\nR=6371\\ \\text{km}")))
  if (!is.null(fe)) glossary <- c(glossary, glossary_extra)
  if (!is.null(ev)) glossary <- c(glossary, ev_glossary)
  if (!is.null(parts$fi)) glossary <- c(glossary, list(c("SHAP value",
    "\\hat y(x)=\\phi_0+\\sum_{j=1}^{p}\\phi_j(x)\n\\phi_j=\\sum_{S\\subseteq F\\setminus\\{j\\}}\\dfrac{|S|!\\,(p-|S|-1)!}{p!}\\big[f(S\\cup\\{j\\})-f(S)\\big]")))
  glossary_html <- paste0('<aside class="glossary"><details id="glossary"><summary>Glossary</summary><dl>',
    paste0("<dt>", escape(vapply(glossary, `[`, "", 1)), "</dt><dd>",
           vapply(glossary, function(g) paste0('<span class="tex" data-tex="', escape(strsplit(g[2], "\n", fixed = TRUE)[[1]]), '">',
                                              escape(strsplit(g[2], "\n", fixed = TRUE)[[1]]), "</span>", collapse = ""), ""),
           "</dd>", collapse = ""),
    "</dl></details></aside>")
  vif <- eda$tables$vif
  vif_cell <- function(model, variable) {
    v <- vif$vif[vif$model == model & vif$variable == variable]
    if (!length(v)) return('<td class="na">removed</td>')
    if (is.na(v)) return('<td class="na">undefined</td>')
    level <- if (!is.finite(v) || v >= 10) "high" else if (v >= 5) "mid" else "low"
    paste0('<td class="', level, '">', if (is.finite(v)) formatC(v, digits = 2, format = "f") else "Inf", '</td>')
  }
  vif_features <- unique(vif$variable)
  vif_table <- paste0('<table class="dt vif"><thead><tr><th>#</th><th>Feature</th><th>All ', length(unique(vif$variable)), ' features</th><th>Without sqft_living</th></tr></thead><tbody>',
    paste0('<tr><td>', seq_along(vif_features), '</td><td><code>', escape(vif_features), '</code></td>',
           vapply(vif_features, vif_cell, character(1), model = "all_features"),
           vapply(vif_features, vif_cell, character(1), model = "without_sqft_living"), '</tr>', collapse = ""),
    '</tbody></table>')
  gallery <- function(section) {
    ids <- section$plots
    if (section$id == "appendix-repro") return(repro_html())
    if (!is.null(extra_html[[section$id]])) return(extra_html[[section$id]])
    if (section$id == "vif") return(paste0(chart(ids), vif_table))
    if (section$id == "price") return(paste0(chart(ids), price_stats_html))
    if (section$id %in% c("relations", "segments")) return(paste(vapply(ids, chart, character(1)), collapse = "\n"))
    if (section$id == "insights") return(insights_html)
    if (section$id == "ev-design") return(paste0(html_table(design_df, "dt text"), '<p class="note">Models, all trained on the same inputs:</p>', html_table(models_df, "dt text"),
                                                '<p class="note">Metrics: RMSE, MAE, R-squared, MAPE and median absolute error, all in US dollars (formulas in the glossary), plus training and prediction time. The median error as a share of the price and the share of predictions within 20% are used in the feature-engineering and final-model sections.</p>',
                                                '<p class="note">Leakage control: everything that learns from data (imputation, scaling, ZIP encoding, the outlier band, hyperparameter search) is fitted on training rows only, folds are grouped by property so a house is never on both sides, and the test rows are used once at the end. The full list is in section {{fe-leakage}}.</p>'))
    if (section$id == "ev-cv") return(paste0(chart("model-compare"), html_table(cv_table(cv_random), "dt sortable", cv_mark(cv_random)), '<p class="note">', escape(cv_reading), '</p>'))
    if (section$id == "ev-test") return(paste0(html_table(test_table(test_random), "dt sortable", test_mark(test_random)), '<p class="note">', escape(test_reading), '</p>'))
    if (section$id == "ev-time") return(paste0(html_table(compare_df, "dt sortable"), '<p class="note">', escape(time_reading), '</p><p class="note">Cross-validation on the time-split training rows:</p>',
                                               html_table(cv_table(cv_time), "dt sortable", cv_mark(cv_time))))
    if (section$id == "fe-quality") return(paste0(html_table(quality_df, "dt rules"), chart(ids), '<p class="note">The band learned in each cross-validation fold:</p>', html_table(band_df)))
    if (section$id == "fe-features") return(paste0(html_table(features_df, "dt text"), '<p class="note">The feature sets compared in section {{fe-target}} (each row says what is added):</p>', html_table(sets_df, "dt text"), if (!is.null(enc_df)) paste0('<p class="note">How ZIP codes are encoded in the final pipeline (the 8 highest and 5 lowest typical prices; every ZIP is in fe_zip_encoding.csv). The typical price is the encoded value converted back to dollars:</p>', html_table(enc_df)) else paste0('<p class="note">ZIP codes flagged hot on the development rows:</p>', html_table(hot_df)),
                                                   if (is.null(enc_df) && nzchar(rare_note)) paste0('<p class="note">', escape(rare_note), '</p>') else ""))
    if (section$id == "fe-target") return(paste0(html_table(ablation_df, "dt abl sortable", ablation_mark), '<p class="note">', escape(reading), '</p>'))
    if (section$id == "fe-leakage") return(paste0(bullets_html(fe_leakage), '<p class="note">Hold-out result:</p>', html_table(holdout_df, "dt hold"), '<p class="note">', escape(holdout_text), '</p>'))
    if (length(ids) == 1L) return(chart(ids))
    paste0('<div data-gallery><div class="control" hidden><label for="select-', section$id, '">View</label>',
      '<select id="select-', section$id, '" aria-controls="views-', section$id, '">',
      paste0('<option value="', ids, '">', vapply(plots[ids], function(x) escape(x[1]), character(1)), '</option>', collapse = ""),
      '</select></div><div id="views-', section$id, '">',
      paste(vapply(ids, chart, character(1), gallery = TRUE), collapse = "\n"), '</div></div>')
  }
  scope <- paste0("Source audit: ", fmt(eda$raw_n), " records. EDA population: ",
                   fmt(eda$clean_n), " retained records. Target: price. Displayed subsets are labeled.")
  limits <- paste0("These records describe sales made between ", format(dates[1], "%B %Y"), " and ", format(dates[2], "%B %Y"),
                   ". Positive extremes and repeat sales of the same property remain in the data; a few build and renovation years fall after the sale date. Group comparisons are descriptive.")
  artifacts <- c(setNames(paste0("eda_", names(eda$tables), ".csv"), gsub("_", " ", names(eda$tables), fixed = TRUE)),
                 "retained rows" = "eda_rows.csv", "validation audit" = "eda_audit.csv",
                 "excluded rows" = "eda_exclusions.csv", "run metadata" = "eda_metadata.txt",
                 "code checksums" = "code_manifest.csv", "R environment" = "sessionInfo.txt")
  repro_html <- function() paste0(
    '<pre class="cmd">Rscript --vanilla scripts/run_features.R --output reports/latest\nRscript --vanilla scripts/run_models.R   --output reports/latest\nRscript --vanilla scripts/run_tuning.R   --output reports/latest\nRscript --vanilla scripts/run_final.R    --output reports/latest\nRscript --vanilla scripts/run_eda.R      --output reports/latest\nRscript tests/run_tests.R</pre>',
    '<p class="note">The report is one HTML file: figures are embedded as images and the styles and scripts are inline, so it opens offline. Formulas in the glossary are typeset with KaTeX from a CDN when online; offline, the LaTeX source is shown instead. The same figures are also saved as PNG files in the figures directory.</p>',
    '<p class="note">Underlying tables:</p><ul class="downloads">', paste0('<li><a href="', unname(artifacts), '">', escape(names(artifacts)), '</a></li>', collapse = ""), '</ul>')
  extra_html[["appendix-repro"]] <- NULL
  css <- paste0(
    "*{box-sizing:border-box}body{margin:0;background:#fffdf8;color:#173e59;font:16px/1.6 system-ui,-apple-system,'Segoe UI',sans-serif}",
    "main{max-width:1652px;margin:auto;padding:36px 26px 48px}header,.section,footer{max-width:988px;margin-left:auto;margin-right:auto}.section.matrix{max-width:none}.matrix>h2,.matrix>.purpose,.matrix>.note{max-width:988px;margin-left:auto;margin-right:auto}header{border-bottom:1px solid #dce5e4;padding-bottom:24px}h1{font-size:clamp(1.9rem,4vw,2.6rem);line-height:1.2;margin:0 0 10px;letter-spacing:-.025em}header p{margin:8px 0;max-width:780px}h2{font-size:1.65rem;line-height:1.25;margin:4px 0 8px}a{color:#226d68;text-underline-offset:3px}a:focus-visible,select:focus-visible,summary:focus-visible{outline:3px solid #d87932;outline-offset:4px}",
    "html{scroll-behavior:smooth}.section{scroll-margin-top:16px}nav{position:fixed;top:10px;left:10px;z-index:10;display:flex;flex-direction:column;gap:4px;padding:8px 10px;font-size:.74rem;line-height:1.3;background:rgba(255,253,248,.94);border:1px solid #dce5e4;border-radius:6px;max-width:200px;max-height:calc(100vh - 20px);overflow:auto}.nav-title{font-size:.7rem;text-transform:uppercase;letter-spacing:.06em;color:#596974;padding-bottom:4px;border-bottom:1px solid #dce5e4;margin-bottom:2px}nav a{text-decoration:none}nav a:hover{text-decoration:underline}@media(prefers-reduced-motion:reduce){html{scroll-behavior:auto}}.scope,.purpose,figcaption,.footnote{color:#596974}.scope{font-size:.88rem}.purpose{font-size:.85rem;margin:0;text-transform:uppercase;letter-spacing:.07em}.section{padding-top:40px}.note{max-width:800px;margin:8px 0 18px}.control:not([hidden]){display:flex;align-items:center;gap:12px;padding:10px 0}.control label{font-size:.9rem}select{font:inherit;color:#173e59;border:1px solid #98b4b0;border-radius:5px;background:#fff;padding:8px 30px 8px 10px;max-width:100%}",
    "figure{margin:14px 0 22px}img{display:block;width:100%;height:auto}figcaption{font-size:.82rem;margin-top:8px;max-width:900px}figcaption a{white-space:nowrap;margin-left:6px}.downloads{columns:2;padding-left:20px;font-size:.9rem}footer{margin-top:44px;border-top:1px solid #dce5e4;padding-top:18px}summary{cursor:pointer;font-weight:600}.footnote{font-size:.84rem}code{font-size:.9em;overflow-wrap:anywhere}[hidden]{display:none!important}",
    "table.dt{border-collapse:collapse;font-size:.88rem;margin:4px 0 8px;min-width:min(100%,520px)}table.dt th,table.dt td{padding:5px 12px;border-bottom:1px solid #dce5e4;text-align:right}table.dt th:first-child,table.dt td:first-child{text-align:left}table.dt th{color:#596974;font-weight:600}table.wide{width:100%}table.wide td:last-child,table.wide th:last-child{text-align:left;width:64%;font-size:.85rem}table.wide td:nth-child(2){white-space:nowrap}table.vif th:nth-child(2),table.vif td:nth-child(2){text-align:left}table.vif td:first-child{color:#596974;font-weight:600}table.dt .high{color:#b85f1f;font-weight:700}table.dt .mid{color:#9a7a12;font-weight:600}table.dt .na{color:#98a4ab;font-style:italic}table.dt .sig{color:#226d68;font-weight:700}.group{max-width:988px;margin:0 auto;padding-top:48px}.group+.group{margin-top:24px;border-top:1px solid #dce5e4}.group>h2{font-size:1.9rem}.section.sub{padding-top:28px}h3{font-size:1.3rem;line-height:1.3;margin:4px 0 8px}.glossary{position:fixed;top:10px;right:10px;z-index:10;width:250px;max-height:calc(100vh - 20px);overflow:auto;background:rgba(255,253,248,.96);border:1px solid #dce5e4;border-radius:6px;padding:8px 10px;font-size:.74rem;line-height:1.35}.glossary summary{font-size:.7rem;text-transform:uppercase;letter-spacing:.06em;color:#596974}.glossary dt{font-weight:600;margin-top:8px}.glossary dd{margin:2px 0 0;color:#3d4f5b}.glossary .tex{display:block;margin-top:4px;padding:3px 6px;background:#f1f4f2;border-radius:4px;font:.85em/1.4 ui-monospace,Consolas,monospace;color:#173e59;overflow-x:auto;white-space:pre-wrap}.glossary .tex.rendered{font:inherit;padding:0;background:none;white-space:normal;overflow-x:auto;overflow-y:hidden}.glossary .katex-display{overflow:visible}.glossary .tex .katex{font-size:1.02em}.glossary .katex-display{margin:.2em 0}table.rules{width:100%}table.rules th,table.rules td{text-align:left;vertical-align:top}table.rules td:nth-child(1){width:30%;font-weight:600}table.rules td:nth-child(2){width:22%}table.abl th:nth-child(-n+3),table.abl td:nth-child(-n+3),table.hold th:nth-child(-n+4),table.hold td:nth-child(-n+4){text-align:left}table.text th,table.text td{text-align:left;vertical-align:top}table.text td:first-child{font-weight:600}ul.insights{max-width:860px;padding-left:1.2rem}ul.insights li{margin:0 0 14px}nav a.top{font-weight:600}nav a.sub{padding-left:10px}",
    "@media(max-width:600px){main{padding:24px 14px}.section{padding-top:30px}.downloads{columns:1}h2{font-size:1.4rem}}",
    "@media print{nav,.glossary,.control,figcaption a{display:none!important}figure[data-view][hidden]{display:block!important}main{padding:0}figure{break-inside:avoid}.section{padding-top:20px}}")
  colors <- c("#fffdf8" = "var(--bg)", "#173e59" = "var(--fg)", "#dce5e4" = "var(--bd)", "#596974" = "var(--mut)", "#226d68" = "var(--link)",
              "#d87932" = "var(--acc)", "#f1f4f2" = "var(--code)", "#98b4b0" = "var(--sel)", "#fff" = "var(--field)", "#3d4f5b" = "var(--dd)",
              "#b85f1f" = "var(--hi)", "#9a7a12" = "var(--mid)", "#98a4ab" = "var(--na)", "rgba(255,253,248,.94)" = "var(--navbg)", "rgba(255,253,248,.96)" = "var(--navbg)")
  for (key in names(colors)) css <- gsub(key, colors[[key]], css, fixed = TRUE)
  light_vars <- "--bg:#fffdf8;--fg:#173e59;--bd:#dce5e4;--mut:#596974;--link:#226d68;--acc:#d87932;--code:#f1f4f2;--sel:#98b4b0;--field:#fff;--dd:#3d4f5b;--hi:#b85f1f;--mid:#9a7a12;--na:#98a4ab;--navbg:rgba(255,253,248,.94)"
  dark_vars <- "--bg:#14191c;--fg:#dbe6ea;--bd:#2c3a40;--mut:#9fb0b8;--link:#6fc3bb;--acc:#e59a5a;--code:#1d2529;--sel:#4a6670;--field:#1d2529;--dd:#c3d1d6;--hi:#e58b45;--mid:#d9b84a;--na:#7a8a92;--navbg:rgba(20,25,28,.94)"
  css <- paste0(":root{", light_vars, ";color-scheme:light dark}:root[data-theme=dark]{", dark_vars, ";color-scheme:dark}:root[data-theme=light]{color-scheme:light}",
                "@media(prefers-color-scheme:dark){:root:not([data-theme=light]){", dark_vars, "}}", css,
    ".kpis{display:grid;grid-template-columns:repeat(auto-fit,minmax(170px,1fr));gap:10px;margin:14px 0 18px}.kpi{border:1px solid var(--bd);border-radius:8px;padding:10px 12px}.kpi-value{font-size:1.45rem;font-weight:700;line-height:1.25;overflow-wrap:anywhere}.kpi-label{font-size:.82rem;color:var(--mut)}.kpi-sub{font-size:.78rem;color:var(--mut)}",
    "pre.cmd{background:var(--code);padding:10px 12px;border-radius:6px;overflow-x:auto;font-size:.85rem}figure img{border:1px solid var(--bd);border-radius:6px;background:#fffdf8}",
    "table.sortable th{cursor:pointer;user-select:none}table.sortable th:hover{color:var(--link)}table.sortable th[aria-sort=ascending]::after{content:' \\25B2'}table.sortable th[aria-sort=descending]::after{content:' \\25BC'}",
    "table.lim,table.nxt{width:100%}table.lim td:nth-child(1){width:9%;white-space:nowrap;color:var(--mut)}table.lim td:nth-child(2){width:36%}table.lim td:nth-child(3){width:55%}table.nxt td:nth-child(1){width:6%;color:var(--mut)}table.nxt td:nth-child(2){width:20%}table.nxt td:nth-child(3){width:37%}table.nxt td:nth-child(4){width:37%}",
    "#theme-toggle{position:fixed;bottom:10px;left:10px;z-index:11;font:inherit;font-size:.78rem;color:var(--fg);background:var(--navbg);border:1px solid var(--bd);border-radius:6px;padding:5px 10px;cursor:pointer}@media print{#theme-toggle{display:none!important}}")
  html <- c('<!doctype html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">',
    '<title>King County house prices: analysis report</title><link rel="stylesheet" href="https://cdn.jsdelivr.net/npm/katex@0.16.11/dist/katex.min.css" integrity="sha384-nB0miv6/jRmo5UMMR1wu3Gz6NLsoTkbqJghGIsx//Rlm+ZU03BU6SQNC66uf4l5+" crossorigin="anonymous"><script defer src="https://cdn.jsdelivr.net/npm/katex@0.16.11/dist/katex.min.js" integrity="sha384-7zkQWkzuo3B5mTepMUcHkMB5jZaolc2xDwL6VFqjFALcbeS9Ggm/Yr2r3Dy4lfFg" crossorigin="anonymous"></script>', paste0("<style>", css, "</style></head><body><main>"),
    '<header><h1>King County house prices: analysis and model report</h1><p>Exploratory analysis, feature engineering, model comparison, tuning, and interpretation for house sale prices in King County, Washington (the Seattle area).</p>',
    paste0('<p class="scope">', escape(scope), '</p><nav aria-label="EDA sections"><strong class="nav-title">Table of contents</strong>',
      paste0(unlist(lapply(seq_along(groups), function(g) c(
        paste0('<a class="top" href="#', groups[[g]]$id, '">', g, ". ", escape(groups[[g]]$title), '</a>'),
        if (length(groups[[g]]$sections)) paste0('<a class="sub" href="#', vapply(groups[[g]]$sections, function(x) x$id, character(1)), '">', g, ".",
               seq_along(groups[[g]]$sections), " ", vapply(groups[[g]]$sections, function(x) escape(x$title), character(1)), '</a>')))),
        collapse = ""), '</nav></header>'))
  html <- c(html, glossary_html)
  for (g in seq_along(groups)) {
    group <- groups[[g]]
    html <- c(html, paste0('<section class="group" id="', group$id, '"><p class="purpose">', escape(group$purpose),
       '</p><h2>', g, ". ", escape(group$title), '</h2><p class="note">', escape(group$note), '</p>', if (!is.null(group$html)) group$html else ""))
    for (k in seq_along(group$sections)) {
      section <- group$sections[[k]]
      number <- paste0(g, ".", k)
      html <- c(html, paste0('<section class="section sub" id="', section$id, '">',
         if (nzchar(section$purpose)) paste0('<p class="purpose">', escape(section$purpose), '</p>') else "", '<h3>', number, " ", escape(section$title), '</h3><p class="note">', escape(section$note), '</p>'),
         gallery(section), '</section>')
    }
    html <- c(html, "</section>")
  }
  html <- c(html, '<footer>',
    paste0('<p class="footnote">', escape(limits), '</p>'),
    '<p class="footnote">Data: House Sales in King County, USA (<a href="https://www.openml.org/d/42092">OpenML dataset 42092</a>), first published on Kaggle. The collection process is not documented there.</p></footer></main><button id="theme-toggle" type="button" aria-label="Switch between light and dark theme">Light / dark</button>',
    "<script>document.querySelectorAll('[data-gallery]').forEach(function(g){var select=g.querySelector('select'),views=g.querySelectorAll('[data-view]');function update(){views.forEach(function(v){v.hidden=v.dataset.view!==select.value;});}select.addEventListener('change',update);update();g.querySelector('.control').hidden=false;});var gl=document.getElementById('glossary');if(gl&&window.matchMedia('(min-width:1500px)').matches){gl.open=true;}document.querySelectorAll('table.sortable').forEach(function(t){var heads=t.tHead.rows[0].cells;Array.prototype.forEach.call(heads,function(th,i){th.title='Click to sort';th.addEventListener('click',function(){var body=t.tBodies[0],rows=Array.prototype.slice.call(body.rows),asc=th.dataset.asc!=='1';function val(c){var m=c.textContent.replace(/,/g,'').match(/-?[0-9]+(\\.[0-9]+)?/);return m?parseFloat(m[0]):null;}rows.sort(function(a,b){var x=val(a.cells[i]),y=val(b.cells[i]),r=(x!==null&&y!==null)?x-y:a.cells[i].textContent.localeCompare(b.cells[i].textContent);return asc?r:-r;});rows.forEach(function(row){body.appendChild(row);});Array.prototype.forEach.call(heads,function(c){c.dataset.asc='';c.removeAttribute('aria-sort');});th.dataset.asc=asc?'1':'0';th.setAttribute('aria-sort',asc?'ascending':'descending');});});});(function(){var b=document.getElementById('theme-toggle'),root=document.documentElement;function current(){return root.dataset.theme||(window.matchMedia('(prefers-color-scheme: dark)').matches?'dark':'light');}try{var saved=localStorage.getItem('theme');if(saved)root.dataset.theme=saved;}catch(e){}b.addEventListener('click',function(){var next=current()==='dark'?'light':'dark';root.dataset.theme=next;try{localStorage.setItem('theme',next);}catch(e){}});})();window.addEventListener('load',function(){if(!window.katex)return;document.querySelectorAll('.tex').forEach(function(el){try{katex.render(el.dataset.tex,el,{displayMode:true,throwOnError:false});el.classList.add('rendered');}catch(e){}});});</script>",
    '</body></html>')
  has_ref <- grepl("{{", html, fixed = TRUE)
  html[has_ref] <- vapply(html[has_ref], resolve_refs, "", USE.NAMES = FALSE)
  writeLines(html, file.path(output_dir, "eda.html"), useBytes = TRUE)
  invisible(file.path(output_dir, "eda.html"))
}
