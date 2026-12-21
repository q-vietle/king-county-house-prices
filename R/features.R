# Feature engineering for the King County (Seattle area) house-price data.
#
# Every step that learns from data (imputation medians, scaling, ZIP encodings, ZIP grouping, the outlier
# band) is fitted on training rows only. Row-wise features use only the row itself and cannot leak.

FE_RAW_NUMERIC <- c("bedrooms", "bathrooms", "sqft_living", "sqft_lot", "floors", "waterfront", "view",
                    "condition", "grade", "sqft_above", "sqft_basement", "yr_built", "yr_renovated",
                    "sqft_living15", "sqft_lot15")
FE_ENGINEERED <- c("log_living", "log_lot", "has_basement", "age", "renovated", "last_update_year", "bath_per_bed")
FE_GEO <- c("lat", "long", "dist_seattle_km", "dist_bellevue_km")
# Fixed landmarks (decimal degrees): downtown Seattle and downtown Bellevue.
FE_LANDMARKS <- list(seattle = c(lat = 47.6062, long = -122.3321), bellevue = c(lat = 47.6101, long = -122.2015))
FE_FEATURE_SETS <- c(
  A = "Raw numeric features",
  B = "A + row-wise engineered features",
  C = "B + ZIP target encoding",
  D = "C + hot-ZIP flag and price tier",
  E = "C + coordinates and distance to downtown Seattle and Bellevue")
FE_TRIM_PERCENTILES <- c(1, 99)
FE_ZIP_MIN_SALES <- 10     # a ZIP needs this many training sales to be ranked hot or placed in a tier

# ----------------------------------------------------------------------------- reproducible randomness
fe_with_seed <- function(seed, expr) {
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had_seed) saved <- get(".Random.seed", envir = globalenv())
  on.exit({
    if (had_seed) assign(".Random.seed", saved, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
  }, add = TRUE)
  set.seed(seed, kind = "Mersenne-Twister", sample.kind = "Rejection")
  expr
}

# ----------------------------------------------------------------------------- row-wise features and quality rules
# Great-circle (haversine) distance in kilometres.
fe_haversine_km <- function(lat, long, to) {
  rad <- pi / 180
  a <- sin((to[["lat"]] - lat) * rad / 2)^2 + cos(lat * rad) * cos(to[["lat"]] * rad) * sin((to[["long"]] - long) * rad / 2)^2
  2 * 6371.0088 * asin(pmin(1, sqrt(a)))
}

fe_features <- function(records) {
  data.frame(
    records[, FE_RAW_NUMERIC, drop = FALSE],
    log_living = log(records$sqft_living),
    log_lot = log(records$sqft_lot),
    has_basement = as.numeric(records$sqft_basement > 0),
    age = as.integer(format(records$sale_date, "%Y")) - records$yr_built,
    renovated = as.numeric(records$yr_renovated > 0),
    # Some renovation years precede the build year; the later of the two is the last time the house was touched.
    last_update_year = pmax(records$yr_built, records$yr_renovated),
    bath_per_bed = records$bathrooms / pmax(records$bedrooms, 1),
    lat = records$lat,
    long = records$long,
    dist_seattle_km = fe_haversine_km(records$lat, records$long, FE_LANDMARKS$seattle),
    dist_bellevue_km = fe_haversine_km(records$lat, records$long, FE_LANDMARKS$bellevue),
    zip = as.character(records$zipcode),
    stringsAsFactors = FALSE, row.names = NULL)
}

fe_quality_rules <- function(raw, records) {
  property <- records$property_id
  repeated <- duplicated(property) | duplicated(property, fromLast = TRUE)
  sale_year <- as.integer(format(records$sale_date, "%Y"))
  data.frame(
    rule = c("Missing cells in the source file", "Sales with a non-positive price", "Exact duplicate rows",
             "Rows sharing a property id with another row (resales)", "More than 10 bedrooms",
             "Build year later than the sale year", "Renovation year later than the sale year",
             "Zero bedrooms and zero bathrooms", "Renovation year earlier than build year",
             "Living area differs from above-ground plus basement"),
    rows = c(sum(is.na(raw)), sum(suppressWarnings(as.numeric(raw$price)) <= 0, na.rm = TRUE), sum(duplicated(raw)),
             sum(repeated), sum(records$bedrooms > 10), sum(records$yr_built > sale_year),
             sum(records$yr_renovated > sale_year), sum(records$bedrooms == 0 & records$bathrooms == 0),
             sum(records$yr_renovated > 0 & records$yr_renovated < records$yr_built),
             sum(records$sqft_living != records$sqft_above + records$sqft_basement)),
    action = c(
      "Nothing to impute. A median imputer stays in every pipeline as a guard and is fitted on training rows only.",
      "None found, so none removed. Any such row would be excluded because it cannot be log-transformed.",
      "None found, so none removed.",
      "Kept: repeat sales are valid observations. **Cross-validation folds are grouped by property** so a house never sits in both training and test.",
      "Kept and flagged: an implausible entry, but a single row cannot move the models.",
      "Kept: the house was sold before completion. Its age is negative, which is a valid signal for a new build.",
      "Kept: the renovation was recorded after the sale. last_update_year uses it as recorded.",
      "Kept and flagged because the combination is unusual, not proven wrong (for example an unfinished or unusual unit).",
      "None found, so none changed. last_update_year would take the later of the two years anyway.",
      "None found. The three areas are still exactly dependent in the other direction, which the ridge penalty absorbs."),
    stringsAsFactors = FALSE)
}

# ----------------------------------------------------------------------------- outlier rule (fold-local)
fe_trim_band <- function(ppsf_train) unname(stats::quantile(ppsf_train, FE_TRIM_PERCENTILES / 100, type = 7))
fe_in_band <- function(ppsf, band) ppsf >= band[1] & ppsf <= band[2]

# ----------------------------------------------------------------------------- ZIP encodings (fitted in fold)
# type "te": empirical-Bayes smoothed mean of the target per ZIP (shrunk toward the overall mean for small ZIPs).
fe_zip_stats <- function(type, zip, y) {
  groups <- split(y, zip)
  n <- vapply(groups, length, numeric(1))
  mean_y <- vapply(groups, mean, numeric(1))
  if (type == "te") {
    within <- vapply(groups, function(v) mean((v - mean(v))^2), numeric(1))
    total <- mean((y - mean(y))^2)
    lambda <- total * n / (total * n + within)
    lambda[!is.finite(lambda)] <- 0
    encoding <- lambda * mean_y + (1 - lambda) * mean(y)
  } else stop("Unknown encoding type: ", type)
  list(type = type, encoding = encoding, global = mean(y), n = n)
}

fe_zip_apply <- function(stats, zip) {
  value <- unname(stats$encoding[zip])
  value[is.na(value)] <- stats$global     # unseen ZIPs get the overall mean
  value
}

# Training rows are encoded out-of-fold, so a row never sees its own price.
fe_zip_crossfit <- function(type, zip, y, cv = 5L, seed = 0L) {
  fold <- fe_with_seed(seed, sample(rep_len(seq_len(cv), length(y))))
  encoded <- numeric(length(y))
  for (k in seq_len(cv)) {
    held <- fold == k
    encoded[held] <- fe_zip_apply(fe_zip_stats(type, zip[!held], y[!held]), zip[held])
  }
  encoded
}

# Hot-ZIP flag and price tier, learned from training rows only.
fe_tier_fit <- function(zip, y, hot_quantile = 0.8, n_tiers = 4L, min_count = FE_ZIP_MIN_SALES) {
  groups <- split(y, zip)
  n <- vapply(groups, length, numeric(1))
  means <- vapply(groups, mean, numeric(1))
  usable <- means[n >= min_count]
  if (!length(usable)) stop("No ZIP code has enough training rows.")
  list(zip_mean = usable, global = mean(y), hot_cut = unname(stats::quantile(usable, hot_quantile, type = 7)),
       edges = unname(stats::quantile(usable, seq(0, 1, length.out = n_tiers + 1L)[-c(1L, n_tiers + 1L)], type = 7)))
}

fe_tier_apply <- function(tier, zip) {
  value <- unname(tier$zip_mean[zip])
  known <- !is.na(value)
  filled <- ifelse(known, value, tier$global)
  cbind(zip_hot = as.numeric(known & !is.na(value) & value >= tier$hot_cut),
        zip_tier = findInterval(filled, tier$edges))
}

# ----------------------------------------------------------------------------- splitting
fe_holdout_split <- function(groups, fraction = 0.2, seed = 42L) {
  unique_groups <- sort(unique(groups))
  chosen <- fe_with_seed(seed, sample(unique_groups, size = round(fraction * length(unique_groups))))
  held <- groups %in% chosen
  list(train = which(!held), test = which(held))
}

# Every group (property) stays on one side. Groups are assigned greedily to the lightest fold, largest first.
fe_group_folds <- function(groups, k = 5L) {
  sizes <- sort(table(groups), decreasing = TRUE)
  load <- numeric(k)
  assigned <- integer(length(sizes))
  names(assigned) <- names(sizes)
  for (i in seq_along(sizes)) {
    fold <- which.min(load)
    assigned[i] <- fold
    load[fold] <- load[fold] + sizes[[i]]
  }
  fold_of_row <- unname(assigned[as.character(groups)])
  lapply(seq_len(k), function(f) list(train = which(fold_of_row != f), test = which(fold_of_row == f)))
}

# Repeated K-fold in which each repeat reshuffles the groups.
fe_repeated_group_folds <- function(groups, n_splits = 5L, repeats = 3L, seed = 100L) {
  unique_groups <- unique(groups)
  group_index <- match(groups, unique_groups)
  unlist(lapply(seq_len(repeats), function(r) {
    order <- fe_with_seed(seed + r - 1L, sample(length(unique_groups)))
    assigned <- integer(length(unique_groups))
    assigned[order] <- (seq_along(unique_groups) - 1L) %% n_splits
    per_row <- assigned[group_index]
    lapply(seq_len(n_splits) - 1L, function(k) list(train = which(per_row != k), test = which(per_row == k)))
  }), recursive = FALSE)
}

# Earliest sales train, latest sales test. The cut falls between calendar days, never inside one.
fe_time_split <- function(dates, fraction = 0.2) {
  days <- as.Date(dates)
  ordered <- order(days)
  cut_day <- days[ordered[round((1 - fraction) * length(days)) + 1L]]
  list(train = which(days < cut_day), test = which(days >= cut_day), cut_day = cut_day)
}

# ----------------------------------------------------------------------------- metrics (USD)
fe_metrics <- function(y_true, y_pred) {
  error <- y_pred - y_true
  ape <- abs(error) / y_true
  c(rmse_usd = sqrt(mean(error^2)), mae_usd = mean(abs(error)), mdape_pct = 100 * stats::median(ape),
    within20_pct = 100 * mean(ape <= 0.20), r2_usd = 1 - sum(error^2) / sum((y_true - mean(y_true))^2),
    rmse_log1p = sqrt(mean((log1p(y_pred) - log1p(y_true))^2)), mape_pct = 100 * mean(ape),
    medae_usd = stats::median(abs(error)))
}
