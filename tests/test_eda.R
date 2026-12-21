# Statistical examples and full-population exploratory checks; base R only.
run_eda_tests <- function(project_root, eda, check, assert_close, expect_error) {
  data_path <- file.path(project_root, "data.csv")
  raw <- read.csv(data_path, colClasses = "character", check.names = FALSE)
  retained_ids <- which(as.numeric(raw$price) > 0)
  raw_numeric_features <- c("bedrooms", "bathrooms", "sqft_living", "sqft_lot", "floors", "waterfront",
                            "view", "condition", "grade", "sqft_above", "sqft_basement", "yr_built", "yr_renovated",
                            "sqft_living15", "sqft_lot15")
  source(file.path(project_root, "R", "eda_plots.R"), local = TRUE)
  strip_images <- function(x) gsub("data:image/png;base64,[A-Za-z0-9+/=]+", "data:image/png", x)

  check("EDA includes every retained source observation", {
    stopifnot(identical(eda$data$row_id, retained_ids), nrow(eda$data) == 21613L,
              all(eda$tables$numeric_summary$n == length(retained_ids)),
              eda$raw_n == 21613L, eda$clean_n == 21613L, eda$excluded_n == 0L,
              setequal(names(eda$tables), c("profile", "numeric_summary", "category_summary",
                "correlations", "group_summary", "outliers", "quality_flags", "correlation_matrix", "vif",
                "price_summary", "zip_summary", "decade_summary")))
    price <- eda$tables$numeric_summary[eda$tables$numeric_summary$variable == "price", ]
    assert_close(price$mean, mean(as.numeric(raw$price[retained_ids])))
    assert_close(price$max, 7700000)
  })

  check("Price, ZIP, and build-decade summaries agree with direct calculations", {
    toy <- data.frame(price = c(100, 200, 300, 400, 10000))
    s <- eda_price_summary(toy)
    stopifnot(identical(s$variable, c("price", "log_price")), s$n[1] == 5L, s$median[1] == 300,
              s$above_fence[1] == 1L, s$below_fence[1] == 0L, s$max[1] == 10000)
    assert_close(s$skewness[1], mean((toy$price - mean(toy$price))^3) / mean((toy$price - mean(toy$price))^2)^1.5)
    centered <- toy$price - mean(toy$price)
    assert_close(s$excess_kurtosis[1], mean(centered^4) / mean(centered^2)^2 - 3)
    real <- eda$tables$price_summary
    numeric_summary <- eda$tables$numeric_summary
    outliers <- eda$tables$outliers
    stopifnot(nrow(real) == 2L)
    assert_close(real$skewness[1], numeric_summary$skewness[numeric_summary$variable == "price"])
    assert_close(real$skewness[2], numeric_summary$skewness[numeric_summary$variable == "log_price"])
    assert_close(real$above_fence[1], outliers$high_n[outliers$variable == "price"])
    assert_close(real$above_fence[2], outliers$high_n[outliers$variable == "log_price"])
    assert_close(real$below_fence[2], outliers$low_n[outliers$variable == "log_price"])
    zips <- eda$tables$zip_summary
    stopifnot(sum(zips$n) == length(retained_ids), nrow(zips) == length(unique(eda$data$zipcode)))
    busiest <- zips$zipcode[which.max(zips$n)]
    assert_close(zips$median_price[zips$zipcode == busiest], median(eda$data$price[eda$data$zipcode == busiest]))
    decades <- eda$tables$decade_summary
    stopifnot(sum(decades$n) == length(retained_ids), all(decades$decade %% 10 == 0), !is.unsorted(decades$decade))
    first <- 10 * (eda$data$yr_built %/% 10) == decades$decade[1]
    assert_close(decades$median_price[1], median(eda$data$price[first]))
  })

  check("Numeric summaries match hand-calculated quantiles and skewness", {
    symmetric <- eda_numeric_summary(c(0:4, NA_real_, Inf))
    expected <- c(n = 5, mean = 2, sd = sqrt(2.5), min = 0, p01 = 0.04,
                  q25 = 1, median = 2, q75 = 3, p99 = 3.96, max = 4, skewness = 0)
    stopifnot(identical(names(symmetric), names(expected)))
    assert_close(symmetric, expected)
    assert_close(eda_numeric_summary(c(0, 0, 3))[["skewness"]], 1 / sqrt(2))
    constant <- eda_numeric_summary(rep(7, 4))
    stopifnot(constant[["sd"]] == 0, is.na(constant[["skewness"]]))
    single <- eda_numeric_summary(7)
    stopifnot(single[["n"]] == 1, is.na(single[["sd"]]), single[["median"]] == 7)
    empty <- eda_numeric_summary(c(NA_real_, Inf, -Inf))
    stopifnot(identical(names(empty), names(expected)), empty[["n"]] == 0,
              all(is.na(empty[names(empty) != "n"])))
  })

  check("Tukey flags detect known tails and handle zero-IQR inputs explicitly", {
    assert_close(eda_tukey(c(0, 1, 2, 3, 100)), c(-2, 6, 0, 1))
    assert_close(eda_tukey(c(-100, 0, 1, 2, 3)), c(-3, 5, 1, 0))
    stopifnot(all(is.na(eda_tukey(rep(5, 4)))),
              all(is.na(eda_tukey(c(NA_real_, Inf)))))
  })

  check("Pearson and Spearman associations distinguish linear and monotonic patterns", {
    x <- 1:4
    y <- c(1, 2, 3, 10)
    assert_close(eda_correlation(x, y), 14 / sqrt(250))
    assert_close(eda_correlation(x, y, "spearman"), 1)
    assert_close(eda_correlation(c(1, 2, NA, 3), c(1, Inf, 5, 3)), 1)
    stopifnot(is.na(eda_correlation(rep(2, 4), y)),
              is.na(eda_correlation(c(1, NA), c(2, 3))))
    stopifnot(isTRUE(all.equal(eda$pearson_matrix, t(eda$pearson_matrix))))
    assert_close(diag(eda$pearson_matrix), rep(1, ncol(eda$pearson_matrix)))
  })

  check("VIF matches 1 / (1 - R-squared) and marks exact dependence as Inf", {
    toy <- data.frame(a = c(1, 2, 3, 4, 5, 6), b = c(2, 1, 4, 3, 6, 7))
    toy$c <- toy$a + toy$b
    independent <- eda_vif(toy, c("a", "b"))
    assert_close(independent$vif, rep(1 / (1 - cor(toy$a, toy$b)^2), 2))
    stopifnot(all(!is.finite(eda_vif(toy, c("a", "b", "c"))$vif)))
    full <- eda$tables$vif[eda$tables$vif$model == "all_features", ]
    reduced <- eda$tables$vif[eda$tables$vif$model == "without_sqft_living", ]
    stopifnot(setequal(full$variable[!is.finite(full$vif)], c("sqft_living", "sqft_above", "sqft_basement")),
              all(is.finite(reduced$vif)), all(reduced$vif >= 1), !"sqft_living" %in% reduced$variable)
  })

  check("The display specification covers every numeric predictor and handles zero areas", {
    specification <- eda_feature_matrix_spec(eda$data)
    stopifnot(setequal(specification$variable, raw_numeric_features), !anyDuplicated(specification$variable),
              specification$scale[specification$variable == "sqft_basement"] == "log1p",
              specification$scale[specification$variable == "sqft_living"] == "log")
    with_zeros <- eda_feature_matrix_spec(transform(eda$data, sqft_above = c(0, sqft_above[-1])))
    stopifnot(with_zeros$scale[with_zeros$variable == "sqft_above"] == "log1p")
  })

  check("Category and group counts reconcile to the retained sample", {
    categories <- eda$tables$category_summary
    for (variable in unique(categories$variable)) {
      rows <- categories$variable == variable
      stopifnot(sum(categories$n[rows]) == length(retained_ids))
      assert_close(sum(categories$percent[rows]), 100)
    }
    groups <- eda$tables$group_summary
    stopifnot(setequal(unique(groups$variable),
              c("grade", "waterfront", "view", "condition", "floors", "renovated", "bedrooms")))
    for (variable in unique(groups$variable)) {
      stopifnot(sum(groups$n[groups$variable == variable]) == length(retained_ids))
    }
    stopifnot(all(groups$q25_price <= groups$median_price),
              all(groups$median_price <= groups$q75_price))
    toy <- data.frame(segment = factor(c("A", "A", "B"), levels = c("A", "B", "EMPTY")),
                      price = c(100, 300, 500), sqft_living = c(1000, 2000, 3000))
    grouped <- eda_group_summary(toy, "segment")
    stopifnot(identical(grouped$level, c("A", "B")), identical(grouped$n, c(2L, 1L)))
    assert_close(grouped$median_price, c(200, 500))
    assert_close(grouped$q25_price, c(150, 500))
    assert_close(grouped$q75_price, c(250, 500))
  })

  check("The raw profile and row-level quality flags account for the complete source", {
    profile <- eda$tables$profile
    stopifnot(nrow(profile) == ncol(raw), !anyDuplicated(profile$variable),
              setequal(profile$variable, names(raw)))
    for (variable in names(raw)) {
      values <- raw[[variable]]
      missing <- is.na(values) | !nzchar(trimws(values))
      row <- profile[profile$variable == variable, ]
      stopifnot(row$missing_n == sum(missing), row$unique_n == length(unique(values[!missing])))
      assert_close(row$missing_pct, 100 * mean(missing))
    }
    stopifnot(profile$zero_n[profile$variable == "price"] == 0L)
    flags <- eda$tables$quality_flags
    excluded <- flags[flags$severity == "excluded", ]
    stopifnot(setequal(excluded$row_id, eda$exclusions$row_id),
              nrow(excluded) == nrow(eda$exclusions),
              all(flags$row_id %in% seq_len(nrow(raw))),
              identical(excluded$issue[match(eda$exclusions$row_id, excluded$row_id)],
                        eda$exclusions$reason))
    expected_warnings <- list(
      renovation_before_construction = which(as.numeric(raw$yr_renovated) > 0 &
                                                as.numeric(raw$yr_renovated) < as.numeric(raw$yr_built)),
      zero_bedrooms_and_bathrooms = which(as.numeric(raw$bedrooms) == 0 & as.numeric(raw$bathrooms) == 0),
      living_area_identity_mismatch = which(as.numeric(raw$sqft_living) !=
                                             as.numeric(raw$sqft_above) + as.numeric(raw$sqft_basement)))
    for (issue in names(expected_warnings)) {
      stopifnot(setequal(flags$row_id[flags$severity == "warning" & flags$issue == issue],
                        expected_warnings[[issue]]))
    }
  })

  check("Missing-value percentages use source rows while distributions use retained rows", {
    fixture_path <- tempfile("housing-eda-missing-", fileext = ".csv")
    on.exit(unlink(fixture_path), add = TRUE)
    fixture <- raw[1:4, , drop = FALSE]
    fixture$zipcode[2] <- NA_character_
    fixture$price[3] <- NA_character_
    write.csv(fixture, fixture_path, row.names = FALSE, na = "")
    fixture_eda <- compute_eda(fixture_path)
    missing <- fixture_eda$tables$profile
    affected <- missing[missing$variable %in% c("zipcode", "price"), ]
    stopifnot(fixture_eda$raw_n == 4L, fixture_eda$clean_n == 2L,
              identical(fixture_eda$data$row_id, c(1L, 4L)),
              all(affected$missing_n == 1L), all(affected$missing_pct == 25),
              all(fixture_eda$tables$numeric_summary$n == 2L))
  })

  check("Constant features have defined descriptive output without artificial correlations", {
    fixture_path <- tempfile("housing-eda-constant-", fileext = ".csv")
    on.exit(unlink(fixture_path), add = TRUE)
    fixture <- raw[rep(1L, 3L), , drop = FALSE]
    fixture$id <- c("1", "2", "3")
    fixture$price <- "100000"
    write.csv(fixture, fixture_path, row.names = FALSE)
    constant_eda <- compute_eda(fixture_path)
    stopifnot(nrow(constant_eda$data) == 3L, nrow(constant_eda$exclusions) == 0L,
              constant_eda$tables$numeric_summary$median[
                constant_eda$tables$numeric_summary$variable == "price"] == 100000,
              all(constant_eda$tables$numeric_summary$sd == 0),
              all(is.na(constant_eda$tables$numeric_summary$skewness)),
              all(is.na(constant_eda$pearson_matrix)),
              all(is.na(constant_eda$tables$outliers$lower_fence)))
  })

  check("EDA exports preserve retained membership and unavailable values", {
    output_dir <- tempfile("housing-eda-outputs-")
    dir.create(output_dir)
    resolved_output <- normalizePath(output_dir, winslash = "/", mustWork = TRUE)
    temporary_root <- paste0(normalizePath(tempdir(), winslash = "/", mustWork = TRUE), "/")
    stopifnot(startsWith(tolower(resolved_output), tolower(temporary_root)))
    on.exit(unlink(resolved_output, recursive = TRUE), add = TRUE)
    write_eda_outputs(eda, output_dir)
    expected <- c(paste0("eda_", names(eda$tables), ".csv"), "eda_rows.csv", "eda_audit.csv", "eda_exclusions.csv")
    stopifnot(length(expected) == 15L, setequal(eda_output_names(), expected),
              setequal(list.files(output_dir), expected))
    membership <- read.csv(file.path(output_dir, "eda_rows.csv"))
    stopifnot(identical(membership$row_id, retained_ids))
    for (name in names(eda$tables)) {
      restored <- read.csv(file.path(output_dir, paste0("eda_", name, ".csv")), check.names = FALSE)
      stopifnot(nrow(restored) == nrow(eda$tables[[name]]),
                identical(names(restored), names(eda$tables[[name]])),
                identical(unname(is.na(restored)), unname(is.na(eda$tables[[name]]))))
      for (column in names(eda$tables[[name]])) {
        if (is.numeric(eda$tables[[name]][[column]])) {
          assert_close(restored[[column]], eda$tables[[name]][[column]])
        }
      }
    }
    exclusions <- read.csv(file.path(output_dir, "eda_exclusions.csv"))
    audit <- read.csv(file.path(output_dir, "eda_audit.csv"))
    stopifnot(identical(as.integer(exclusions$row_id), as.integer(eda$exclusions$row_id)),
              identical(as.character(exclusions$reason), as.character(eda$exclusions$reason)),
              identical(audit$check, eda$audit$check))
    assert_close(audit$count, eda$audit$count)
  })

  cli <- file.path(project_root, "scripts", "run_eda.R")
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  invoke_cli <- function(args) {
    output <- suppressWarnings(system2(rscript, c("--vanilla", shQuote(cli), args),
                                       stdout = TRUE, stderr = TRUE))
    status <- attr(output, "status")
    list(status = if (is.null(status)) 0L else status, text = paste(output, collapse = "\n"))
  }

  check("The EDA command documents its interface and rejects unknown options", {
    help <- invoke_cli("--help")
    stopifnot(help$status == 0L, grepl("--data", help$text, fixed = TRUE),
              grepl("--output", help$text, fixed = TRUE))
    rejected <- invoke_cli(c("--unknown-option", "value"))
    stopifnot(rejected$status != 0L, grepl("Unknown option", rejected$text, fixed = TRUE))
  })

  check("The CLI generates the seven basic EDA families for all retained observations", {
    output_dir <- tempfile("housing-eda-report-")
    dir.create(output_dir)
    resolved_output <- normalizePath(output_dir, winslash = "/", mustWork = TRUE)
    temporary_root <- paste0(normalizePath(tempdir(), winslash = "/", mustWork = TRUE), "/")
    stopifnot(startsWith(tolower(resolved_output), tolower(temporary_root)))
    on.exit(unlink(resolved_output, recursive = TRUE), add = TRUE)
    generated <- invoke_cli(c("--data", shQuote(data_path), "--output", shQuote(output_dir)))
    if (generated$status != 0L) stop(generated$text)
    required <- c(eda_output_names(), "eda.html",
                  "eda_metadata.txt", "code_manifest.csv", "sessionInfo.txt")
    stopifnot(all(file.exists(file.path(output_dir, required))),
              !any(file.exists(file.path(output_dir, c("eda_appendix.html", "eda.md")))))
    metadata <- readLines(file.path(output_dir, "eda_metadata.txt"))
    stopifnot("source_rows=21613" %in% metadata, "retained_rows=21613" %in% metadata,
              "excluded_rows=0" %in% metadata, paste0("data_md5=", eda$source_md5) %in% metadata)
    membership <- read.csv(file.path(output_dir, "eda_rows.csv"))
    stopifnot(identical(membership$row_id, retained_ids))
    html <- paste(readLines(file.path(output_dir, "eda.html"), encoding = "UTF-8"), collapse = "\n")
    stopifnot(grepl("21,613", html, fixed = TRUE))
    glossary_dl <- regmatches(html, regexpr("(?s)<dl>.*?</dl>", html, perl = TRUE))
    glossary_entries <- strsplit(glossary_dl, "<dt>", fixed = TRUE)[[1]][-1]
    body_only <- sub("(?s)<aside class=\"glossary\">.*?</aside>", "", strip_images(html), perl = TRUE)
    stopifnot(length(glossary_entries) >= 7L, all(grepl('class="tex"', glossary_entries, fixed = TRUE)),  # every term has a formula
              !grepl("data-tex", body_only, fixed = TRUE),                                                 # none in the report body
              !grepl("x IQR|1 / \\(|exp\\(|\\|r\\||\\|rho\\||4/n", body_only))
    stopifnot(grepl('class="glossary"', html, fixed = TRUE),
              regexpr("<dt>", html, fixed = TRUE) == regexpr("<dt>Tukey&#39;s fences</dt>", html, fixed = TRUE),
              lengths(regmatches(html, gregexpr('class="tex" data-tex=', html, fixed = TRUE))) >= 10L,
              grepl("katex@0.16.11", html, fixed = TRUE), grepl("integrity=", html, fixed = TRUE))
    sections <- regmatches(html, gregexpr("<section[^>]*>", html, perl = TRUE))[[1]]
    for (family in c("eda", "missingness", "price", "distributions", "relations", "segments", "vif", "insights")) {
      stopifnot(sum(grepl(paste0('id="', family, '"'), sections, fixed = TRUE)) == 1L)
    }
    links <- regmatches(html, gregexpr('(href|src)="[^"]+"', html, perl = TRUE))[[1]]
    links <- sub('^[^=]+="', "", sub('"$', "", links))
    local <- links[!grepl("^[a-zA-Z]+:", links)]
    files <- sub("#.*$", "", local)
    files <- unique(files[nzchar(files)])
    stopifnot(all(file.exists(file.path(output_dir, files))))
    figures <- list.files(file.path(output_dir, "figures"), pattern = "\\.png$", full.names = TRUE)
    png_links <- function(markup) {
      refs <- regmatches(markup, gregexpr('href="figures/[^"]+\\.png"', markup, perl = TRUE))[[1]]
      sub('^href="', "", sub('"$', "", refs))
    }
    embedded <- function(markup) length(gregexpr('<img src="data:image/png;base64,', markup, fixed = TRUE)[[1]])
    expected_views <- c("missingness", "price-dist", "hist-grid", "box-grid", "bar-grid", "corr-price", "pearson", "scatter-key",
                        "price-map", "price-zip", "price-year", "price-quality", "vif")
    expected_figures <- paste0("eda-", expected_views, ".png")
    stopifnot(length(figures) == length(expected_figures), all(file.info(figures)$size > 1000),
              setequal(basename(figures), expected_figures),
              setequal(png_links(html), paste0("figures/", basename(figures))), embedded(html) == length(figures))   # embedded and also saved as files
    # Distributions offer three switchable views; every other section shows one static chart.
    fragment <- regmatches(html, regexpr('(?s)<section[^>]*id="distributions"[^>]*>.*?</section>', html, perl = TRUE))
    dist_views <- c("hist-grid", "box-grid", "bar-grid")
    stopifnot(setequal(png_links(fragment), paste0("figures/eda-", dist_views, ".png")),
              grepl("<select", fragment, fixed = TRUE), lengths(regmatches(fragment, gregexpr("data-view=", fragment, fixed = TRUE))) == 3L)
    for (figure in figures) {
      stopifnot(identical(readBin(figure, "raw", n = 8L),
                          as.raw(c(137, 80, 78, 71, 13, 10, 26, 10))))
    }
  })

  check("The feature-engineering section renders from its CSV contract and keeps formulas in the glossary", {
    output_dir <- tempfile("housing-eda-fe-")
    fe_dir <- file.path(output_dir, "feature_engineering")
    dir.create(fe_dir, recursive = TRUE)
    resolved_output <- normalizePath(output_dir, winslash = "/", mustWork = TRUE)
    temporary_root <- paste0(normalizePath(tempdir(), winslash = "/", mustWork = TRUE), "/")
    stopifnot(startsWith(tolower(resolved_output), tolower(temporary_root)))
    on.exit(unlink(resolved_output, recursive = TRUE), add = TRUE)
    put <- function(name, frame) write.csv(frame, file.path(fe_dir, paste0(name, ".csv")), row.names = FALSE)
    put("fe_quality_rules", data.frame(rule = c("Missing cells in the source file", "Rows sharing a property id with another row (resales)"),
                                       rows = c(0, 147), action = c("none", "kept")))
    put("fe_outlier_band", data.frame(fold = 1:2, train_rows = 100, trimmed_rows = c(2, 3), band_low = 90, band_high = 600))
    put("fe_features", data.frame(feature = "age", how = "a", fitted = "Row-wise (no fitting)", used_in = "B", why = "b"))
    combos <- expand.grid(model = c("ridge", "xgboost"), feature_set = c("A", "B", "C", "D"), stringsAsFactors = FALSE)
    combos$trim <- "yes"
    combos <- rbind(combos, data.frame(model = c("ridge", "xgboost"), feature_set = "D", trim = "no"))
    ablation <- rbind(
      data.frame(model = "Median price", feature_set = "-", feature_set_label = "baseline", trim = "-", rmse_usd = 5e5, mae_usd = 2e5,
                 mdape_pct = 30, within20_pct = 30, r2_usd = 0, rmse_log1p = 0.5),
      data.frame(combos, feature_set_label = "label", rmse_usd = 4e5, mae_usd = 1e5, mdape_pct = seq(12, 20, length.out = nrow(combos)),
                 within20_pct = 60, r2_usd = 0.3, rmse_log1p = 0.3))
    put("fe_ablation", ablation)
    put("fe_holdout", data.frame(stage = c("Hold-out, median baseline", "Hold-out, chosen pipeline"), model = c("Median price", "xgboost"),
                                 feature_set = c("-", "C"), trim = c("-", "yes"), n_rows = 50, rmse_usd = c(3e5, 1.5e5), mae_usd = c(2e5, 9e4),
                                 mdape_pct = c(34, 11), within20_pct = c(31, 71), r2_usd = c(-0.05, 0.8), rmse_log1p = c(0.54, 0.26)))
    put("fe_zip_groups", data.frame(zip = c("98039", "98004", "98001"), n = c(8, 52, 66),
                                    mean_log1p_price = c(14.6, 14, 12.4), hot = c(0, 1, 0), tier = c(2, 3, 0), typical_price = c(2.2e6, 1.2e6, 2.4e5)))
    put("fe_zip_encoding", data.frame(zip = c("98039", "98004", "98001"), n = c(8, 52, 66),
                                      rule = c("median", "mean", "mean"), encoded_log1p = c(14.6, 14, 12.4), typical_price = c(2.2e6, 1.2e6, 2.4e5)))
    put("fe_meta", data.frame(key = c("development_rows", "holdout_rows", "holdout_groups", "trim_low_percentile", "trim_high_percentile",
                                      "zip_min_sales", "dev_max_price", "holdout_max_price"),
                              value = c(200, 50, 49, 1, 99, 10, 2.6e7, 4.7e6)))
    generated <- invoke_cli(c("--data", shQuote(data_path), "--output", shQuote(output_dir)))
    if (generated$status != 0L) stop(generated$text)
    html <- paste(readLines(file.path(output_dir, "eda.html"), encoding = "UTF-8"), collapse = "\n")
    for (id in c("features", "fe-quality", "fe-features", "fe-target", "fe-leakage")) {
      stopifnot(grepl(paste0('id="', id, '"'), html, fixed = TRUE))
    }
    stopifnot(file.exists(file.path(output_dir, "figures", "eda-fe-ppsf.png")),
              grepl("<dt>Target encoding</dt>", html, fixed = TRUE), grepl("<dt>Error metrics (USD)</dt>", html, fixed = TRUE),
              grepl("great-circle distance", html, fixed = TRUE), grepl("98039", html, fixed = TRUE), grepl("How ZIP codes are encoded", html, fixed = TRUE))
    body_only <- sub("(?s)<aside class=\"glossary\">.*?</aside>", "", strip_images(html), perl = TRUE)
    stopifnot(!grepl("data-tex", body_only, fixed = TRUE), !grepl("x IQR|1 / \\(|exp\\(|\\|r\\||\\|rho\\||4/n", body_only))
  })

  check("The evaluation section renders from its CSV contract", {
    output_dir <- tempfile("housing-eda-ev-")
    ev_dir <- file.path(output_dir, "modeling")
    dir.create(ev_dir, recursive = TRUE)
    resolved_output <- normalizePath(output_dir, winslash = "/", mustWork = TRUE)
    temporary_root <- paste0(normalizePath(tempdir(), winslash = "/", mustWork = TRUE), "/")
    stopifnot(startsWith(tolower(resolved_output), tolower(temporary_root)))
    on.exit(unlink(resolved_output, recursive = TRUE), add = TRUE)
    put <- function(name, frame) write.csv(frame, file.path(ev_dir, paste0(name, ".csv")), row.names = FALSE)
    kinds <- c("ols", "ridge", "lasso", "elasticnet", "rf", "gbm", "xgboost")
    put("ev_models", data.frame(model = kinds, label = paste("Model", kinds), family = "Family", scaled = c(rep("yes", 4), rep("no", 3)), tuning = "None"))
    put("ev_design", data.frame(key = c("seed", "cv_splits", "cv_repeats", "feature_set", "feature_set_label", "random_train_rows", "random_test_rows", "time_train_rows", "time_test_rows",
                                        "time_train_start", "time_train_end", "time_test_start", "time_test_end", "time_test_rows_sharing_property_with_train",
                                        "first_sale", "last_sale", "random_test_max_price", "time_test_max_price"),
                                value = c(42, 5, 3, "E", "label", 100, 25, 100, 25, "2014-05-02", "2014-06-20", "2014-06-21", "2014-07-10", 3, "2014-05-02", "2014-07-10", 4.7e6, 2.6e7)))
    grid <- expand.grid(scenario = c("random", "time"), model = kinds, stringsAsFactors = FALSE)
    n <- nrow(grid)
    cv <- data.frame(grid, n_folds = 15, rmse_usd_mean = 4e5, rmse_usd_std = 1e4, mae_usd_mean = 1e5, mae_usd_std = 5e3, r2_usd_mean = 0.4, r2_usd_std = 0.05,
                     mape_pct_mean = 20, mape_pct_std = 1, medae_usd_mean = seq(5e4, 9e4, length.out = n), medae_usd_std = 3e3, fit_seconds_mean = 0.5,
                     fit_seconds_std = 0.1, predict_seconds_mean = 0.01)
    put("ev_cv", cv)
    put("ev_test", data.frame(grid, rmse_usd = 4e5, mae_usd = 1e5, r2_usd = 0.4, mape_pct = 20, medae_usd = seq(5e4, 9e4, length.out = n), train_seconds = 0.5,
                              predict_seconds = 0.01, predict_ms_per_1000 = 100, test_rows = 25, trimmed_rows = 2))
    generated <- invoke_cli(c("--data", shQuote(data_path), "--output", shQuote(output_dir)))
    if (generated$status != 0L) stop(generated$text)
    html <- paste(readLines(file.path(output_dir, "eda.html"), encoding = "UTF-8"), collapse = "\n")
    for (id in c("method", "results", "ev-design", "ev-cv", "ev-test", "ev-time", "ev-caveats")) stopifnot(grepl(paste0('id="', id, '"'), html, fixed = TRUE))
    stopifnot(grepl("<dt>MAPE and median absolute error</dt>", html, fixed = TRUE), grepl("<dt>Penalized linear models</dt>", html, fixed = TRUE),
              grepl("Model xgboost", html, fixed = TRUE), grepl("a few very large sales", html, fixed = TRUE))
    body_only <- sub("(?s)<aside class=\"glossary\">.*?</aside>", "", strip_images(html), perl = TRUE)
    stopifnot(!grepl("data-tex", body_only, fixed = TRUE), !grepl("x IQR|1 / \\(|exp\\(|\\|r\\||\\|rho\\||4/n", body_only))
  })

  check("The tuning, final-model, and interpretation sections render from their CSV contract", {
    output_dir <- tempfile("housing-eda-final-")
    dir.create(file.path(output_dir, "tuning"), recursive = TRUE)
    dir.create(file.path(output_dir, "final"), recursive = TRUE)
    resolved_output <- normalizePath(output_dir, winslash = "/", mustWork = TRUE)
    temporary_root <- paste0(normalizePath(tempdir(), winslash = "/", mustWork = TRUE), "/")
    stopifnot(startsWith(tolower(resolved_output), tolower(temporary_root)))
    on.exit(unlink(resolved_output, recursive = TRUE), add = TRUE)
    put <- function(folder, name, frame) write.csv(frame, file.path(output_dir, folder, paste0(name, ".csv")), row.names = FALSE)
    params <- c(rf = "num.trees=300; min.node.size=3; mtry_frac=0.5", gbm = "n.trees=500; interaction.depth=4; shrinkage=0.05; n.minobsinnode=10; bag.fraction=0.8",
                xgboost = "nrounds=500; eta=0.03; max_depth=4; subsample=0.8; colsample_bytree=0.8; min_child_weight=3; lambda=2")
    history <- do.call(rbind, lapply(names(params), function(k) data.frame(model = k, trial = 0:3, is_default = 0:3 == 0, params = params[[k]],
      cv_rmse_log1p = c(0.20, 0.19, 0.185, 0.19), cv_medae_usd = 4e4, cv_mdape_pct = 9, seconds = 10, best_so_far = c(0.20, 0.19, 0.185, 0.185), is_best = 0:3 == 2)))
    put("tuning", "tune_history", history)
    put("tuning", "tune_best", data.frame(model = rep(c("rf", "gbm", "xgboost"), each = 2), parameter = rep(c("a", "b"), 3), tuned = c(1, 2, 3, 4, 5, 6), default = c(1, 3, 3, 5, 5, 6)))
    compare <- expand.grid(version = c("default", "tuned"), model = c("rf", "gbm", "xgboost"), stringsAsFactors = FALSE)[, c(2, 1)]
    compare <- data.frame(compare, cv_rmse_log1p = c(0.20, 0.19, 0.2, 0.19, 0.19, 0.18), cv_medae_usd = 4e4, rmse_usd = 1.4e5, mae_usd = 7e4, mdape_pct = 8.5, within20_pct = 82, r2_usd = 0.87,
                          rmse_log1p = 0.17, mape_pct = 12, medae_usd = 38000, train_seconds = 1, predict_seconds = 0.01)
    put("tuning", "tune_compare", compare)
    put("tuning", "tune_meta", data.frame(key = c("seed", "trials_per_model", "cv_splits", "cv_repeats", "feature_set", "feature_set_label", "selection_metric", "train_rows", "test_rows", "r_version"),
                                          value = c(42, 3, 5, 1, "E", "label", "rmse_log1p", 100, 25, "4.5")))
    set.seed(5)
    n <- 60
    price <- exp(runif(n, 11.5, 14))
    predicted <- price * exp(rnorm(n, 0, 0.12))
    put("final", "final_predictions", data.frame(row_id = 1:n, zipcode = "98001", grade = 7, waterfront = 0, sale_date = "2014-06-01", sqft_living = 1500, price = price, predicted = predicted,
                                                  residual = predicted - price, pct_error = 100 * (predicted - price) / price, abs_pct_error = abs(100 * (predicted - price) / price)))
    put("final", "final_metrics", data.frame(model = c("Median price", "xgboost"), rmse_usd = c(4e5, 1.3e5), mae_usd = c(2e5, 6e4), mdape_pct = c(34, 8), within20_pct = c(31, 83), r2_usd = c(-0.05, 0.88),
                                             rmse_log1p = c(0.5, 0.16), mape_pct = c(43, 12), medae_usd = c(1.5e5, 3.6e4)))
    put("final", "final_segments", data.frame(variable = c(rep("price_decile", 10), "grade", "grade", "waterfront", "waterfront"), level = c(1:10, 7, 8, 0, 1), n = 30,
                                              price_low = 1e5, price_high = 2e6, mdape_pct = c(16, 8, 7, 7, 7, 7, 7, 8, 7, 12, 8, 7, 8, 9), bias_pct = c(6, rep(0, 8), -4, 0, 0, 0, 1), within20_pct = 80))
    put("final", "final_learning_curve", data.frame(fraction = c(0.1, 0.5, 1), train_rows = c(10, 50, 100), train_rmse_log1p = c(0.1, 0.1, 0.1), test_rmse_log1p = c(0.3, 0.2, 0.17),
                                                    train_medae_usd = 2e4, test_medae_usd = 4e4, test_rmse_log1p_sd = 0.01, test_medae_usd_sd = 1000))
    features <- c("zip_te", "sqft_living", "lat", "grade")
    put("final", "final_shap_summary", data.frame(feature = features, mean_abs_shap = c(0.18, 0.15, 0.08, 0.07), share_pct = c(40, 33, 15, 12), gain_pct = c(39, 27, 4, 10)))
    put("final", "final_shap_points", do.call(rbind, lapply(features, function(f) data.frame(feature = f, row = 1:20, value = runif(20), value_rank = (0:19) / 19, shap = (0:19 - 9.5) / 40))))
    put("final", "final_meta", data.frame(key = c("final_model", "feature_set", "feature_set_label", "params", "train_rows", "fit_rows", "test_rows", "interpretation_model", "shap_rows", "shap_bias_log1p",
                                                  "shap_additivity_max_error", "learning_curve_repeats", "seed", "r_version", "xgboost_version"),
                                          value = c("xgboost", "E", "label", "a=1", 100, 98, 25, "xgboost", 25, 12, 1e-6, 3, 42, "4.5", "3.2")))
    generated <- invoke_cli(c("--data", shQuote(data_path), "--output", shQuote(output_dir)))
    if (generated$status != 0L) stop(generated$text)
    html <- paste(readLines(file.path(output_dir, "eda.html"), encoding = "UTF-8"), collapse = "\n")
    for (id in c("summary", "tuning", "tune-setup", "tune-history", "tune-compare", "final", "final-diag", "final-learning", "interp", "interp-shap", "limits", "next-steps", "appendix", "appendix-env", "appendix-repro")) {
      stopifnot(grepl(paste0('id="', id, '"'), html, fixed = TRUE))
    }
    for (figure in c("tune-history", "final-diag", "final-learning", "final-importance", "final-shap")) {
      stopifnot(file.exists(file.path(output_dir, "figures", paste0("eda-", figure, ".png"))), grepl(paste0('id="chart-', figure, '"'), html, fixed = TRUE))
    }
    stopifnot(grepl("<dt>SHAP value</dt>", html, fixed = TRUE), grepl('table class="dt sortable"', html, fixed = TRUE), grepl('id="theme-toggle"', html, fixed = TRUE),
              !grepl("{{", strip_images(html), fixed = TRUE), !grepl("(not generated)", html, fixed = TRUE))
    # Limitations and directions are tables whose rows come from the results (and no stale claim about untuned trees remains).
    stopifnot(grepl('table class="dt text lim"', html, fixed = TRUE), grepl('table class="dt text nxt"', html, fixed = TRUE),
              grepl("The tuning budget is small", html, fixed = TRUE), grepl("Validate by area", html, fixed = TRUE),
              grepl("Tune further", html, fixed = TRUE), !grepl("Tree models are not tuned", html, fixed = TRUE))
  })

  check("The CLI rejects output paths that would overwrite its input", {
    collision_dir <- tempfile("housing-eda-collision-")
    dir.create(collision_dir)
    resolved_collision <- normalizePath(collision_dir, winslash = "/", mustWork = TRUE)
    temporary_root <- paste0(normalizePath(tempdir(), winslash = "/", mustWork = TRUE), "/")
    stopifnot(startsWith(tolower(resolved_collision), tolower(temporary_root)))
    on.exit(unlink(resolved_collision, recursive = TRUE), add = TRUE)
    input <- file.path(collision_dir, "eda_rows.csv")
    write.csv(raw[1:3, ], input, row.names = FALSE)
    before <- unname(tools::md5sum(input))
    rejected <- invoke_cli(c("--data", shQuote(input), "--output", shQuote(collision_dir)))
    stopifnot(rejected$status != 0L, grepl("overwrite the input", rejected$text, fixed = TRUE),
              identical(unname(tools::md5sum(input)), before))
  })

  invisible(eda)
}
