# Validate the housing source and prepare descriptive attributes. Base R only.

read_housing_data <- function(path) {
  if (!file.exists(path)) stop("Data file not found: ", path)
  raw <- read.csv(path, colClasses = "character", check.names = FALSE,
                  na.strings = c("", "NA", "NaN"), strip.white = TRUE)
  numeric_names <- c("price", "bedrooms", "bathrooms", "sqft_living", "sqft_lot",
                     "floors", "waterfront", "view", "condition", "grade", "sqft_above",
                     "sqft_basement", "yr_built", "yr_renovated", "lat", "long",
                     "sqft_living15", "sqft_lot15")
  required <- c("id", "date", numeric_names, "zipcode")
  if (anyDuplicated(names(raw))) stop("CSV contains duplicate column names.")
  absent <- setdiff(required, names(raw))
  if (length(absent)) stop("Missing required columns: ", paste(absent, collapse = ", "))
  if (!nrow(raw)) stop("CSV contains no observations.")
  d <- raw[, required]
  reason <- rep("", nrow(d))
  flag <- function(mask, label) {
    rows <- which(!is.na(mask) & mask)
    reason[rows] <<- ifelse(nzchar(reason[rows]), paste(reason[rows], label, sep = "; "), label)
  }
  duplicate <- duplicated(d)
  flag(duplicate, "exact_duplicate")
  for (name in numeric_names) {
    d[[name]] <- suppressWarnings(as.numeric(d[[name]]))
    flag(!is.finite(d[[name]]), paste0("invalid_numeric:", name))
  }
  for (name in c("id", "zipcode")) {
    flag(is.na(d[[name]]) | !nzchar(trimws(d[[name]])), paste0("missing:", name))
  }
  # Dates are written as 20141013T000000.
  date_part <- substr(d$date, 1, 8)
  d$sale_date <- as.Date(date_part, format = "%Y%m%d")
  flag(is.na(d$sale_date) | format(d$sale_date, "%Y%m%d") != date_part, "invalid_date")
  # A year may not be later than the last sale year in the file. Homes sold while still under
  # construction can have a build year one year after the sale, so the sale year itself is not the limit.
  last_year <- suppressWarnings(max(as.integer(format(d$sale_date, "%Y")), na.rm = TRUE))
  flag(d$price <= 0, "nonpositive_price")
  flag(d$sqft_living <= 0 | d$sqft_lot <= 0 | d$floors <= 0, "nonpositive_size")
  flag(d$bedrooms < 0 | d$bathrooms < 0 | d$sqft_above < 0 |
         d$sqft_basement < 0 | d$sqft_basement > d$sqft_living, "invalid_dimensions")
  flag(!d$waterfront %in% 0:1 | !d$view %in% 0:4 | !d$condition %in% 1:5 | !d$grade %in% 1:13, "invalid_rating")
  flag(d$yr_built <= 0 | d$yr_built > last_year | d$yr_built != floor(d$yr_built) |
         d$yr_renovated < 0 | d$yr_renovated > last_year |
         d$yr_renovated != floor(d$yr_renovated), "invalid_year")
  flag(abs(d$lat) > 90 | abs(d$long) > 180, "invalid_coordinates")
  d$row_id <- seq_len(nrow(d))
  exclusions <- data.frame(row_id = d$row_id[nzchar(reason)], reason = reason[nzchar(reason)])
  clean <- d[!nzchar(reason), , drop = FALSE]
  rownames(clean) <- NULL
  if (!nrow(clean)) stop("No valid observations remain after validation.")
  clean$zipcode <- trimws(clean$zipcode)
  # The id column identifies a property, so repeated sales of one house share it.
  clean$property_id <- trimws(clean$id)
  clean$log_price <- log(clean$price)
  clean$log_living <- log(clean$sqft_living)
  clean$log_lot <- log(clean$sqft_lot)
  clean$age <- as.integer(format(clean$sale_date, "%Y")) - clean$yr_built
  clean$renovated <- as.integer(clean$yr_renovated > 0)
  clean$basement_share <- clean$sqft_basement / clean$sqft_living
  counts <- table(clean$property_id)
  audit <- data.frame(
    check = c("input_rows", "excluded_rows", "retained_rows", "zero_or_negative_price",
              "exact_duplicates", "renovation_before_construction", "repeated_property_groups",
              "unique_properties", "living_area_identity_mismatches"),
    count = c(nrow(raw), nrow(exclusions), nrow(clean), sum(d$price <= 0, na.rm = TRUE),
              sum(duplicate), sum(clean$yr_renovated > 0 & clean$yr_renovated < clean$yr_built),
              sum(counts > 1), length(counts),
              sum(clean$sqft_living != clean$sqft_above + clean$sqft_basement))
  )
  list(data = clean, raw = raw, audit = audit, exclusions = exclusions)
}
