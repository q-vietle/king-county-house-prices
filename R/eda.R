# Exploratory summaries. Source-quality checks use all input rows; distributions
# and associations describe every retained observation, without data splitting.

eda_numeric_summary <- function(x) {
  x <- x[is.finite(x)]
  if (!length(x)) return(c(n = 0, setNames(rep(NA_real_, 10),
    c("mean", "sd", "min", "p01", "q25", "median", "q75", "p99", "max", "skewness"))))
  q <- quantile(x, c(0, .01, .25, .5, .75, .99, 1), names = FALSE, type = 7)
  centered <- x - mean(x)
  second_moment <- mean(centered^2)
  c(n = length(x), mean = mean(x), sd = if (length(x) > 1L) sd(x) else NA_real_,
    min = q[1], p01 = q[2], q25 = q[3], median = q[4], q75 = q[5], p99 = q[6], max = q[7],
    skewness = if (second_moment > 0) mean(centered^3) / second_moment^1.5 else NA_real_)
}

eda_tukey <- function(x) {
  x <- x[is.finite(x)]
  unavailable <- c(lower_fence = NA_real_, upper_fence = NA_real_, low_n = NA_real_, high_n = NA_real_)
  if (!length(x)) return(unavailable)
  q <- quantile(x, c(.25, .75), names = FALSE, type = 7)
  width <- q[2] - q[1]
  if (width == 0) return(unavailable)
  lower <- q[1] - 1.5 * width
  upper <- q[2] + 1.5 * width
  c(lower_fence = lower, upper_fence = upper, low_n = sum(x < lower), high_n = sum(x > upper))
}

eda_correlation <- function(x, y, method = "pearson") {
  good <- is.finite(x) & is.finite(y)
  if (sum(good) < 2L || length(unique(x[good])) < 2L || length(unique(y[good])) < 2L) return(NA_real_)
  cor(x[good], y[good], method = method)
}

eda_group_summary <- function(records, variable) {
  values <- as.character(records[[variable]])
  levels <- if (is.factor(records[[variable]])) levels(records[[variable]]) else sort(unique(values), method = "radix")
  do.call(rbind, lapply(levels, function(level) {
    rows <- which(!is.na(values) & values == level)
    if (!length(rows)) return(NULL)
    q <- quantile(records$price[rows], c(.25, .5, .75), names = FALSE)
    data.frame(variable = variable, level = level, n = length(rows), median_price = q[2],
               q25_price = q[1], q75_price = q[3], median_sqft_living = median(records$sqft_living[rows]))
  }))
}

# Variance inflation factors from auxiliary regressions of each feature on the rest.
# An exact linear dependence (R-squared of 1 up to rounding) is reported as Inf.
eda_vif <- function(records, features, tolerance = 1e-8) {
  x <- as.data.frame(records[, features, drop = FALSE])
  do.call(rbind, lapply(features, function(variable) {
    fit <- stats::lm(x[[variable]] ~ ., data = x[setdiff(features, variable)])
    y <- x[[variable]]
    total <- sum((y - mean(y))^2)
    # A constant feature has no variance to explain, so its VIF is undefined.
    if (!(total > 0)) return(data.frame(variable = variable, r_squared = NA_real_, vif = NA_real_))
    r2 <- 1 - sum(stats::residuals(fit)^2) / total
    exact <- r2 > 1 - tolerance
    data.frame(variable = variable, r_squared = if (exact) 1 else r2,
               vif = if (exact) Inf else 1 / (1 - r2), stringsAsFactors = FALSE)
  }))
}

# Price-focused summaries behind the EDA section.
eda_price_summary <- function(records) {
  one <- function(label, x) {
    x <- x[is.finite(x)]
    q <- quantile(x, c(.25, .5, .75), names = FALSE, type = 7)
    iqr <- q[3] - q[1]
    centered <- x - mean(x)
    m2 <- mean(centered^2)
    data.frame(variable = label, n = length(x), mean = mean(x), median = q[2], sd = sd(x), min = min(x), max = max(x),
               skewness = mean(centered^3) / m2^1.5, excess_kurtosis = mean(centered^4) / m2^2 - 3,
               fence_low = q[1] - 1.5 * iqr, fence_high = q[3] + 1.5 * iqr,
               below_fence = sum(x < q[1] - 1.5 * iqr), above_fence = sum(x > q[3] + 1.5 * iqr),
               below_extreme = sum(x < q[1] - 3 * iqr), above_extreme = sum(x > q[3] + 3 * iqr))
  }
  rbind(one("price", records$price), one("log_price", log(records$price)))
}

eda_zip_summary <- function(records) {
  do.call(rbind, lapply(sort(unique(records$zipcode)), function(zip) {
    rows <- which(records$zipcode == zip)
    q <- quantile(records$price[rows], c(.25, .5, .75), names = FALSE)
    data.frame(zipcode = zip, n = length(rows), median_price = q[2], q25_price = q[1], q75_price = q[3],
               mean_log_price = mean(log(records$price[rows])),
               median_price_per_sqft = median(records$price[rows] / records$sqft_living[rows]),
               lat = mean(records$lat[rows]), long = mean(records$long[rows]))
  }))
}

eda_decade_summary <- function(records) {
  decade <- 10 * (records$yr_built %/% 10)
  do.call(rbind, lapply(sort(unique(decade)), function(value) {
    rows <- which(decade == value)
    data.frame(decade = value, n = length(rows), median_price = median(records$price[rows]),
               median_sqft_living = median(records$sqft_living[rows]),
               median_price_per_sqft = median(records$price[rows] / records$sqft_living[rows]))
  }))
}

eda_output_names <- function() {
  paste0("eda_", c("profile", "numeric_summary", "category_summary", "correlations",
                    "group_summary", "outliers",
                    "quality_flags", "correlation_matrix", "vif",
                    "price_summary", "zip_summary", "decade_summary", "rows", "audit", "exclusions"), ".csv")
}

compute_eda <- function(data_path) {
  loaded <- read_housing_data(data_path)
  records <- loaded$data
  raw <- loaded$raw
  raw_numeric <- c("price", "bedrooms", "bathrooms", "sqft_living", "sqft_lot", "floors", "waterfront", "view",
                   "condition", "grade", "sqft_above", "sqft_basement", "yr_built", "yr_renovated", "lat", "long",
                   "sqft_living15", "sqft_lot15")
  converted <- lapply(raw[raw_numeric], function(x) suppressWarnings(as.numeric(x)))
  profile <- do.call(rbind, lapply(names(raw), function(variable) {
    x <- raw[[variable]]
    missing <- is.na(x) | !nzchar(trimws(x))
    numeric <- variable %in% raw_numeric
    data.frame(variable = variable, type = if (numeric) "numeric" else if (variable == "date") "timestamp" else "text",
               missing_n = sum(missing), missing_pct = 100 * mean(missing),
               unique_n = length(unique(x[!missing])),
               zero_n = if (numeric) sum(converted[[variable]] == 0, na.rm = TRUE) else NA_integer_)
  }))
  variables <- c(raw_numeric, "log_price", "log_living", "log_lot", "age", "basement_share", "renovated")
  numeric_summary <- do.call(rbind, lapply(variables, function(variable) {
    data.frame(variable = variable, as.list(eda_numeric_summary(records[[variable]])))
  }))
  category_variables <- c("zipcode", "bedrooms", "bathrooms", "floors", "waterfront", "view", "condition", "grade",
                          "renovated")
  category_summary <- do.call(rbind, lapply(category_variables, function(variable) {
    counts <- table(records[[variable]])
    data.frame(variable = variable, level = names(counts), n = as.integer(counts),
               percent = 100 * as.numeric(counts) / nrow(records))
  }))
  associations <- setdiff(variables, c("price", "log_price"))
  correlations <- do.call(rbind, lapply(associations, function(variable) {
    data.frame(variable = variable, pearson_price = eda_correlation(records[[variable]], records$price),
               pearson_log_price = eda_correlation(records[[variable]], records$log_price),
               spearman_price = eda_correlation(records[[variable]], records$price, "spearman"))
  }))
  group_variables <- c("grade", "waterfront", "view", "condition", "floors", "renovated", "bedrooms")
  group_summary <- do.call(rbind, lapply(group_variables, function(variable) eda_group_summary(records, variable)))
  continuous <- c("price", "log_price", "sqft_living", "log_living", "sqft_lot", "log_lot",
                  "age", "sqft_above", "sqft_basement", "basement_share")
  outliers <- do.call(rbind, lapply(continuous, function(variable) {
    data.frame(variable = variable, as.list(eda_tukey(records[[variable]])))
  }))
  # Reuse the validator's exclusion reasons; separate warning flags never remove rows.
  quality_flags <- data.frame(row_id = loaded$exclusions$row_id,
                              issue = loaded$exclusions$reason,
                              severity = rep("excluded", nrow(loaded$exclusions)))
  warning_flag <- function(mask, issue) {
    rows <- which(!is.na(mask) & mask)
    data.frame(row_id = rows, issue = rep(issue, length(rows)), severity = rep("warning", length(rows)))
  }
  quality_flags <- rbind(quality_flags,
    warning_flag(converted$yr_renovated > 0 & converted$yr_renovated < converted$yr_built,
                  "renovation_before_construction"),
    warning_flag(converted$bedrooms == 0 & converted$bathrooms == 0, "zero_bedrooms_and_bathrooms"),
    warning_flag(converted$bedrooms > 10, "implausible_bedroom_count"),
    warning_flag(converted$sqft_living != converted$sqft_above + converted$sqft_basement,
                  "living_area_identity_mismatch"))
  matrix_features <- c("bedrooms", "bathrooms", "log_living", "log_lot", "floors", "waterfront",
                        "view", "condition", "grade", "age", "renovated", "basement_share")
  pearson_matrix <- outer(matrix_features, matrix_features, Vectorize(function(a, b) eda_correlation(records[[a]], records[[b]])))
  dimnames(pearson_matrix) <- list(matrix_features, matrix_features)
  vif_features <- c("bedrooms", "bathrooms", "sqft_living", "sqft_lot", "floors", "waterfront", "view", "condition",
                    "grade", "sqft_above", "sqft_basement", "yr_built", "yr_renovated", "sqft_living15", "sqft_lot15")
  vif <- rbind(data.frame(model = "all_features", eda_vif(records, vif_features)),
               data.frame(model = "without_sqft_living", eda_vif(records, setdiff(vif_features, "sqft_living"))))
  tables <- list(profile = profile, numeric_summary = numeric_summary, category_summary = category_summary,
                  correlations = correlations, group_summary = group_summary, outliers = outliers,
                  quality_flags = quality_flags,
                  correlation_matrix = data.frame(variable = matrix_features, pearson_matrix, check.names = FALSE),
                  vif = vif,
                  price_summary = eda_price_summary(records), zip_summary = eda_zip_summary(records),
                  decade_summary = eda_decade_summary(records))
  list(data = records, raw_n = nrow(raw), clean_n = nrow(records),
       excluded_n = nrow(loaded$exclusions), source_md5 = unname(tools::md5sum(data_path)),
       audit = loaded$audit, exclusions = loaded$exclusions,
       tables = tables, pearson_matrix = pearson_matrix)
}

write_eda_outputs <- function(eda, output_dir) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  for (name in names(eda$tables)) {
    write.csv(eda$tables[[name]], file.path(output_dir, paste0("eda_", name, ".csv")), row.names = FALSE, na = "")
  }
  write.csv(data.frame(row_id = eda$data$row_id), file.path(output_dir, "eda_rows.csv"), row.names = FALSE)
  write.csv(eda$audit, file.path(output_dir, "eda_audit.csv"), row.names = FALSE, na = "")
  write.csv(eda$exclusions, file.path(output_dir, "eda_exclusions.csv"), row.names = FALSE, na = "")
  invisible(output_dir)
}
