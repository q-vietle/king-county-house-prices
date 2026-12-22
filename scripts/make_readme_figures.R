#!/usr/bin/env Rscript
# Figures of the README and reports/readme_numbers.csv, from data.csv and the CSVs of scripts/run_validation.R.
# Reads reports/latest/ by default (--results outputs reads a fresh run). Needs ggplot2. Takes a few seconds.
script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
if (!length(script_arg)) stop("Run this entry point using Rscript.")
project_root <- dirname(dirname(normalizePath(sub("^--file=", "", script_arg[[1]]), mustWork = TRUE)))
suppressPackageStartupMessages(library(ggplot2))
for (file in c("data.R", "features.R")) source(file.path(project_root, "R", file))

args <- commandArgs(trailingOnly = TRUE)
results <- if (length(args) == 2L && args[[1]] == "--results") args[[2]] else file.path(project_root, "reports", "latest")
read_result <- function(...) utils::read.csv(file.path(results, ...))
figures <- file.path(project_root, "reports", "figures")
dir.create(figures, recursive = TRUE, showWarnings = FALSE)
BOOTSTRAP <- 2000L
SEED <- 42L

blue <- "#257de0"; orange <- "#f47230"; pale <- "#b9cfe8"; grey <- "#9a9a9a"; ink <- "#191919"; line <- "#c2c2c2"
theme_set(theme_minimal(base_size = 11) + theme(
  panel.grid = element_blank(), axis.line.x = element_line(colour = line), text = element_text(colour = ink),
  axis.text = element_text(colour = "#666666"), axis.title = element_text(colour = "#666666"),
  plot.title = element_text(face = "bold", size = 12), plot.title.position = "plot", legend.position = "top", legend.justification = "left"))
save_figure <- function(plot, name, width, height) ggsave(file.path(figures, name), plot, width = width, height = height, dpi = 200, bg = "white")

numbers <- list()
note <- function(name, value, low = NA, high = NA, source) {
  numbers[[length(numbers) + 1L]] <<- data.frame(name = name, value = signif(as.numeric(value), 6), low = signif(as.numeric(low), 6),
                                                 high = signif(as.numeric(high), 6), source = source)
}
median_interval <- function(v) unname(stats::quantile(replicate(BOOTSTRAP, stats::median(v[sample.int(length(v), replace = TRUE)])), c(0.025, 0.975)))
wilson <- function(x, n) 100 * unname(stats::prop.test(x, n, correct = FALSE)$conf.int)

records <- read_housing_data(file.path(project_root, "data.csv"))$data
scored <- read_result("validation", "cv_predictions.csv")
stopifnot(identical(scored$row_id, records$row_id), isTRUE(all.equal(scored$price, records$price)))
records$signed <- 100 * (scored$price / scored$predicted - 1)          # sale price against the prediction, in percent
note("sales", nrow(records), source = "data.csv")

# ----------------------------------------------------------------------------- four models on two splits
scores <- read_result("validation", "split_scores.csv")
for (i in seq_len(nrow(scores))) {
  s <- scores[i, ]
  where <- sprintf("%s, %s split", s$label, s$split)
  note(paste("mean absolute error, $:", where), s$mae_usd, s$mae_low, s$mae_high, "validation/split_scores.csv")
  note(paste("median absolute error, % of price:", where), s$mdape_pct, s$mdape_low, s$mdape_high, "validation/split_scores.csv")
  note(paste("within 20% of the price, %:", where), s$within20_pct, s$within20_low, s$within20_high, "validation/split_scores.csv")
}
contrasts <- read_result("validation", "split_contrasts.csv")
for (i in seq_len(nrow(contrasts))) note(sprintf("lower mean absolute error of XGBoost, %%: against %s, %s split", contrasts$compared_with[i], contrasts$split[i]),
                                         contrasts$mae_reduction_pct[i], contrasts$low[i], contrasts$high[i], "validation/split_contrasts.csv")
mae <- function(split, model) scores$mae_usd[scores$split == split & scores$model == model]
note("higher mean absolute error of XGBoost on later sales, %", 100 * (mae("later", "xgboost") / mae("random", "xgboost") - 1), source = "validation/split_scores.csv")
meta <- read_result("validation", "validation_meta.csv")
note("later sales of a house that was also sold in training", meta$value[meta$key == "later_rows_with_property_in_training"], source = "validation/validation_meta.csv")

# ----------------------------------------------------------------------------- map
shuffled <- records[fe_with_seed(1L, sample(nrow(records))), ]
shuffled$ppsf <- pmin(pmax(shuffled$price / shuffled$sqft_living, 120), 600)
save_figure(ggplot(shuffled, aes(long, lat, colour = ppsf)) + geom_point(size = .35) + coord_quickmap(xlim = c(-122.5, -121.7)) +
  scale_colour_gradientn(colours = c("#dbe8f8", "#8db9ec", "#257de0", "#123f7a"), name = "Dollars per\nsquare foot", breaks = c(150, 300, 450, 600),
                         labels = c("150", "300", "450", "600+"), guide = guide_colourbar(barwidth = 12, barheight = .5)) +
  labs(x = NULL, y = NULL, title = "Sale price per square foot") + theme(axis.text = element_blank(), axis.line.x = element_blank()), "map.png", 6, 6)

# ----------------------------------------------------------------------------- signed error by month, out-of-fold predictions
note("median absolute error over all sales, out-of-fold, % of price", stats::median(100 * abs(scored$predicted / scored$price - 1)), source = "validation/cv_predictions.csv")
month <- format(records$sale_date, "%Y-%m")
by_month <- fe_with_seed(SEED, do.call(rbind, lapply(sort(unique(month)), function(m) {
  v <- records$signed[month == m]
  ci <- median_interval(v)
  data.frame(month = as.Date(paste0(m, "-01")), sales = length(v), signed = stats::median(v), low = ci[1], high = ci[2])
})))
for (i in seq_len(nrow(by_month))) note(paste("sale price against prediction, median %,", format(by_month$month[i], "%Y-%m")), by_month$signed[i], by_month$low[i], by_month$high[i], "validation/cv_predictions.csv")
save_figure(ggplot(by_month, aes(month, signed)) + geom_hline(yintercept = 0, colour = line) + geom_linerange(aes(ymin = low, ymax = high), colour = blue, linewidth = .7) +
  geom_line(colour = blue, linewidth = .9) + geom_point(colour = blue, size = 2.6) + scale_x_date(date_labels = "%b %Y", date_breaks = "2 months") +
  labs(x = "Month of the sale", y = "Sale price above the prediction (%)", title = "Median signed error by month, with 95% intervals"), "months.png", 8, 3.2)

# ----------------------------------------------------------------------------- refitting schedules on the later sales
refit <- read_result("validation", "refit_check.csv")
labels <- c(fit_once = "Fitted once", monthly_all = "Refitted monthly, all past sales", monthly_last3 = "Refitted monthly, last three months",
            monthly_all_date = "Refitted monthly, sale date added")
for (i in seq_len(nrow(refit))) {
  r <- refit[i, ]
  where <- sprintf("%s, %s, %s", r$model, labels[[r$schedule]], if (r$period == "all") "March 10 to May 27" else r$period)
  note(paste("sale price against prediction, median %:", where), r$signed_error_pct, r$signed_low, r$signed_high, "validation/refit_check.csv")
  note(paste("mean absolute error, $:", where), r$mae_usd, r$mae_low, r$mae_high, "validation/refit_check.csv")
}
change <- read_result("validation", "refit_contrasts.csv")
for (i in seq_len(nrow(change))) note(sprintf("change in mean absolute error against fitting once, %%: %s, %s", change$model[i], labels[[change$schedule[i]]]),
                                      change$mae_change_pct[i], change$low[i], change$high[i], "validation/refit_contrasts.csv")
shown <- refit[refit$model == "xgboost" & refit$period != "all", ]
shown$schedule <- factor(labels[shown$schedule], labels)
shown$period <- factor(c("2015-03" = "March 10 to 31", "2015-04" = "April", "2015-05" = "May")[shown$period], c("March 10 to 31", "April", "May"))
dodge <- position_dodge(width = .55)
save_figure(ggplot(shown, aes(period, signed_error_pct, colour = schedule)) + geom_hline(yintercept = 0, colour = line) +
  geom_linerange(aes(ymin = signed_low, ymax = signed_high), position = dodge, linewidth = .8) + geom_point(position = dodge, size = 2.8) +
  scale_colour_manual(values = setNames(c(grey, pale, orange, blue), labels), name = NULL) + guides(colour = guide_legend(nrow = 2)) +
  labs(x = NULL, y = "Sale price above the prediction (%)", title = "Median signed error in spring 2015 under four refitting schedules"), "refit.png", 8, 3.8)

# ----------------------------------------------------------------------------- largest misses and houses sold more than once
sales_of <- table(records$property_id)[records$property_id]
repeated <- as.vector(sales_of) > 1L
low <- records$signed < -40
note("sales more than 40% below the prediction", sum(low), source = "validation/cv_predictions.csv")
for (group in c(TRUE, FALSE)) {
  x <- sum(repeated[low == group]); n <- sum(low == group)
  ci <- wilson(x, n)
  note(sprintf("share of sales of houses sold more than once, %%, %s", if (group) "more than 40% below the prediction" else "all other sales"), 100 * x / n, ci[1], ci[2], "validation/cv_predictions.csv, Wilson interval")
}
described <- setdiff(names(records), c("row_id", "id", "date", "price", "sale_date", "property_id", "signed"))
described <- intersect(described, c(FE_RAW_NUMERIC, "zipcode", "lat", "long"))
twice <- do.call(rbind, lapply(split(records[repeated, ], records$property_id[repeated]), function(h) {
  h <- h[order(h$sale_date), ]
  last <- nrow(h)
  data.frame(first = h$price[1], last = h$price[last], days = as.numeric(h$sale_date[last] - h$sale_date[1]), signed_first = h$signed[1], signed_last = h$signed[last],
             changed = any(vapply(h[described], function(v) length(unique(v)) > 1L, logical(1))))
}))
fe_with_seed(SEED, {
  gain <- 100 * (twice$last / twice$first - 1)
  ci <- median_interval(gain)
  note("houses sold more than once", nrow(twice), source = "data.csv")
  note("median price change from first to last sale, %", stats::median(gain), ci[1], ci[2], "data.csv")
  note("median days between first and last sale", stats::median(twice$days), source = "data.csv")
  note("most days between first and last sale", max(twice$days), source = "data.csv")
  note(sprintf("houses with a change in any of %d recorded attributes", length(described)), sum(twice$changed), source = "data.csv")
  for (which in c("first", "last")) {
    v <- twice[[paste0("signed_", which)]]
    ci <- median_interval(v)
    note(sprintf("sale price against prediction, median %%, %s sale", which), stats::median(v), ci[1], ci[2], "validation/cv_predictions.csv")
  }
})
save_figure(ggplot(twice, aes(first / 1000, last / 1000)) + geom_abline(colour = grey, linetype = 2) + geom_point(colour = blue, alpha = .65, size = 2) +
  scale_x_log10(breaks = c(100, 200, 400, 800, 1600)) + scale_y_log10(breaks = c(100, 200, 400, 800, 1600)) +
  annotate("text", x = 1050, y = 880, label = "equal prices", colour = "#666666", size = 3.4, hjust = 0) +
  labs(x = "First sale (thousand dollars)", y = "Last sale (thousand dollars)", title = sprintf("%d houses sold more than once within 13 months", nrow(twice))), "sold_twice.png", 8, 4.2)

numbers <- do.call(rbind, numbers)
write.csv(numbers, file.path(project_root, "reports", "readme_numbers.csv"), row.names = FALSE, na = "")
print(numbers[, 1:4], right = FALSE, row.names = FALSE)
