#!/usr/bin/env Rscript
# Dependency-free data-quality and exploratory checks. Run from any directory.
script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (!length(script_arg)) stop("Run this test suite using Rscript.")
project_root <- dirname(dirname(normalizePath(sub("^--file=", "", script_arg[[1]]), mustWork = TRUE)))
source(file.path(project_root, "R", "data.R"))
source(file.path(project_root, "R", "eda.R"))

expect_error <- function(expression, pattern) {
  error <- tryCatch({ force(expression); NULL }, error = identity)
  if (is.null(error)) stop("Expected an error matching: ", pattern)
  if (!grepl(pattern, conditionMessage(error), fixed = TRUE)) {
    stop("Unexpected error: ", conditionMessage(error))
  }
  invisible(error)
}

assert_close <- function(actual, expected, tolerance = 1e-8) {
  if (!isTRUE(all.equal(unname(actual), unname(expected), tolerance = tolerance))) {
    stop("Values differ: actual ", paste(actual, collapse = ", "),
         "; expected ", paste(expected, collapse = ", "))
  }
}

main <- function() {
  completed <- 0L
  check <- function(name, expression) {
    force(expression)
    completed <<- completed + 1L
    cat(sprintf("PASS %02d  %s\n", completed, name))
  }
  scratch_files <- character()
  on.exit(unlink(scratch_files), add = TRUE)
  fixture_csv <- function(data) {
    path <- tempfile("housing-test-", fileext = ".csv")
    scratch_files <<- c(scratch_files, path)
    write.csv(data, path, row.names = FALSE, na = "")
    path
  }
  data_path <- file.path(project_root, "data.csv")
  original_md5 <- unname(tools::md5sum(data_path))
  loaded <- read_housing_data(data_path)
  raw <- read.csv(data_path, colClasses = "character", check.names = FALSE)
  audit_count <- function(name) loaded$audit$count[match(name, loaded$audit$check)]

  check("Bundled data has an explicit, reconciled exclusion audit", {
    stopifnot(audit_count("input_rows") == 21613L,
              audit_count("retained_rows") == 21613L,
              audit_count("excluded_rows") == 0L,
              audit_count("zero_or_negative_price") == 0L,
              nrow(loaded$data) + nrow(loaded$exclusions) == nrow(raw),
              all(loaded$data$price > 0),
              !anyDuplicated(loaded$data$row_id),
              !length(intersect(loaded$data$row_id, loaded$exclusions$row_id)))
  })

  check("Missing schema columns fail with an actionable message", {
    broken <- raw[1:3, setdiff(names(raw), "price"), drop = FALSE]
    expect_error(read_housing_data(fixture_csv(broken)), "Missing required columns: price")
  })

  check("Malformed numbers, invalid dates, and nonpositive prices are audited", {
    broken <- raw[1:5, , drop = FALSE]
    broken$bedrooms[2] <- "three"
    broken$price[3] <- "0"
    broken$sqft_living[4] <- "Inf"
    broken$date[5] <- "20140230T000000"
    result <- read_housing_data(fixture_csv(broken))
    stopifnot(identical(result$data$row_id, 1L),
              identical(result$exclusions$row_id, 2:5),
              grepl("invalid_numeric:bedrooms", result$exclusions$reason[1], fixed = TRUE),
              grepl("nonpositive_price", result$exclusions$reason[2], fixed = TRUE),
              grepl("invalid_numeric:sqft_living", result$exclusions$reason[3], fixed = TRUE),
              grepl("invalid_date", result$exclusions$reason[4], fixed = TRUE))
  })

  check("Exact duplicates retain one original observation", {
    result <- read_housing_data(fixture_csv(rbind(raw[1:2, ], raw[1, ])))
    stopifnot(identical(result$data$row_id, 1:2), result$exclusions$row_id == 3L,
              grepl("exact_duplicate", result$exclusions$reason, fixed = TRUE))
  })

  check("Property id normalization keeps repeated sales in the same property group", {
    repeated <- raw[1:3, , drop = FALSE]
    repeated$id[2] <- paste0("  ", repeated$id[1], "  ")
    result <- read_housing_data(fixture_csv(repeated))$data
    stopifnot(nrow(result) == 3L, identical(result$row_id, 1:3),
              result$property_id[1] == result$property_id[2],
              result$property_id[1] != result$property_id[3],
              identical(result$price, as.numeric(repeated$price)))
  })

  check("Missing files, empty inputs, and duplicate columns fail clearly", {
    expect_error(read_housing_data(tempfile("missing-housing-")), "Data file not found")
    expect_error(read_housing_data(fixture_csv(raw[FALSE, ])), "no observations")
    broken <- raw[1:3, ]
    names(broken)[2] <- names(broken)[1]
    expect_error(read_housing_data(fixture_csv(broken)), "duplicate column names")
    broken <- raw[1:3, ]
    broken$price <- "0"
    expect_error(read_housing_data(fixture_csv(broken)), "No valid observations")
  })

  check("Size, dimension, rating, chronology, and location domains are checked", {
    broken <- raw[1:7, , drop = FALSE]
    broken$sqft_lot[2] <- "0"
    broken$bedrooms[3] <- "-1"
    broken$waterfront[4] <- "2"
    broken$yr_built[5] <- "2099"
    broken$zipcode[6] <- "   "
    broken$yr_renovated[7] <- "-1"
    result <- read_housing_data(fixture_csv(broken))
    expected <- c("nonpositive_size", "invalid_dimensions", "invalid_rating",
                  "invalid_year", "missing:zipcode", "invalid_year")
    stopifnot(identical(result$data$row_id, 1L), identical(result$exclusions$row_id, 2:7))
    for (i in seq_along(expected)) {
      stopifnot(grepl(expected[i], result$exclusions$reason[i], fixed = TRUE))
    }
  })

  cat("Computing EDA for all retained observations...\n")
  eda <- compute_eda(data_path)
  source(file.path(project_root, "tests", "test_eda.R"), local = TRUE)
  run_eda_tests(project_root, eda, check, assert_close, expect_error)
  source(file.path(project_root, "tests", "test_features.R"), local = TRUE)
  run_feature_tests(project_root, check, assert_close)
  source(file.path(project_root, "tests", "test_validation.R"), local = TRUE)
  run_validation_tests(project_root, loaded$data, check, assert_close)

  check("Validation and EDA preserve the original dataset bytes", {
    stopifnot(original_md5 == "8734af0034add72e884a041524989c62",
              identical(unname(tools::md5sum(data_path)), original_md5),
              identical(eda$source_md5, original_md5))
  })

  cat(sprintf("\nAll %d checks passed.\n", completed))
  invisible(TRUE)
}

main()
