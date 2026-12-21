# Display specification for every original numeric feature except sale price.
eda_feature_matrix_spec <- function(records = NULL) {
  spec <- data.frame(
    variable = c("bedrooms", "bathrooms", "sqft_living", "sqft_lot", "floors", "waterfront", "view", "condition",
                 "grade", "sqft_above", "sqft_basement", "yr_built", "yr_renovated", "sqft_living15", "sqft_lot15"),
    label = c("Bedrooms", "Bathrooms", "Living\narea", "Lot\narea", "Floors", "Waterfront", "View\nrating", "Condition",
              "Grade", "Above-ground\narea", "Basement\narea", "Year\nbuilt", "Renovation\nyear", "Nearby\nliving area",
              "Nearby\nlot area"),
    scale = c("linear", "linear", "log", "log", "linear", "linear", "linear", "linear", "linear",
              "log", "log1p", "linear", "linear", "log", "log"),
    stringsAsFactors = FALSE
  )
  # Zero above-ground area is permitted by source validation. Preserve it with
  # an explicitly labeled whole-axis fallback instead of dropping observations.
  if (!is.null(records) && "sqft_above" %in% names(records) && any(records$sqft_above == 0, na.rm = TRUE)) {
    spec$scale[spec$variable == "sqft_above"] <- "log1p"
  }
  spec
}

# Figures for the report.
write_eda_figures <- function(eda, output_dir) {
  figure_dir <- file.path(output_dir, "figures")
  dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)
  d <- eda$data
  navy <- "#173e59"
  teal <- "#27827c"
  orange <- "#d87932"
  cream <- "#fffdf8"
  muted <- "#60717c"
  grid <- "#e4e7e6"
  fmt <- function(x) formatC(x, digits = 0, format = "f", big.mark = ",")
  scope <- paste0("All ", fmt(nrow(d)), " retained records")
  save <- function(name, draw, width = 1800, height = 1120, footer = scope, footer_line = 0.4) {
    grDevices::png(file.path(figure_dir, paste0("eda-", name, ".png")),
                   width = width, height = height, res = 160, pointsize = 14, bg = cream)
    on.exit(grDevices::dev.off(), add = TRUE)
    graphics::par(family = "sans", col = navy, col.axis = muted, col.lab = navy, col.main = navy,
                  bty = "l", las = 1, mar = c(5.4, 6.3, 4.7, 2), oma = c(1.8, 0.3, 0.2, 0.3),
                  mgp = c(3.3, 0.9, 0), tcl = -0.25, cex.main = 1.45, cex.lab = 1.05)
    draw()
    graphics::mtext(footer, side = 1, outer = TRUE, line = footer_line, cex = 0.8, col = muted)
  }
  title <- function(x) graphics::title(main = x, line = 2.4)
  empty <- function(x) {
    graphics::plot.new()
    title(x)
    graphics::text(0.5, 0.5, "Insufficient finite observations", col = muted)
  }
  compact <- function(x, dollars = FALSE) {
    result <- vapply(x, function(value) {
      if (value >= 1e6) paste0(format(value / 1e6, trim = TRUE, scientific = FALSE), "m")
      else if (value >= 1e3) paste0(format(value / 1e3, trim = TRUE, scientific = FALSE), "k")
      else format(value, trim = TRUE, scientific = FALSE)
    }, character(1))
    if (dollars) paste0("$", result) else result
  }
  log_ticks <- function(x, max_n = 8L) {
    x <- x[is.finite(x) & x > 0]
    if (!length(x)) return(numeric())
    limits <- range(x)
    powers <- seq(floor(log10(limits[1])) - 1, ceiling(log10(limits[2])) + 1)
    ticks <- sort(as.vector(outer(c(1, 3), 10^powers)))
    ticks <- ticks[ticks >= limits[1] & ticks <= limits[2]]
    if (length(ticks) < 3L) {
      ticks <- sort(as.vector(outer(c(1, 2, 3, 5, 7), 10^powers)))
      ticks <- ticks[ticks >= limits[1] & ticks <= limits[2]]
    }
    if (length(ticks) > max_n) ticks <- ticks[unique(round(seq(1, length(ticks), length.out = max_n)))]
    ticks
  }
  log_axis <- function(side, x, dollars = FALSE) {
    ticks <- log_ticks(x)
    graphics::axis(side, at = log(ticks), labels = compact(ticks, dollars), tick = FALSE)
    invisible(ticks)
  }

  # 1. Missingness: one compact tile per field, from the complete raw source.
  save("missingness", function() {
    profile <- eda$tables$profile
    if (!nrow(profile)) return(empty("Missing values by field"))
    k <- nrow(profile)
    total_missing <- sum(profile$missing_n)
    graphics::par(mar = c(1, 1, 3.2, 1))
    graphics::plot.new()
    graphics::plot.window(xlim = c(0.5, k + 0.5), ylim = c(-1.6, 1.15))
    has_gap <- profile$missing_n > 0
    graphics::rect(seq_len(k) - 0.46, -0.5, seq_len(k) + 0.46, 0.5, border = NA,
                   col = ifelse(has_gap, orange, grDevices::adjustcolor(teal, 0.85)))
    graphics::text(seq_len(k), 0, ifelse(has_gap, fmt(profile$missing_n), "0"), col = "white", font = 2, cex = 1)
    graphics::text(seq_len(k), -0.62, profile$variable, srt = 45, adj = c(1, 1), xpd = NA, cex = 0.9, col = muted)
    graphics::text((k + 1) / 2, 0.85, if (total_missing == 0L) paste0("No missing values: all ", k, " fields fully populated")
                   else paste0(fmt(total_missing), " missing cells across ", sum(has_gap), " of ", k, " fields"),
                   cex = 1.15, font = 2, col = navy)
    title("Missing values by field")
  }, height = 540, footer = paste0("Raw source  |  all ", fmt(eda$raw_n), " input records  |  tile = missing count  |  populated does not mean verified"))

  # Distributions and pairwise Pearson correlation of every numeric variable.
  dist_spec <- local({
    spec <- eda_feature_matrix_spec(d)
    data.frame(variable = c("date", "price", spec$variable),
               label = c("Sale date", "Price", gsub("\n", " ", spec$label, fixed = TRUE)),
               scale = c("date", "log", spec$scale), stringsAsFactors = FALSE)
  })
  dist_axis <- function(raw, z, scale, dollars = FALSE) {
    if (scale == "date") {
      days <- pretty(as.Date(range(z), origin = "1970-01-01"), 4L)
      keep <- as.numeric(days) >= min(z) & as.numeric(days) <= max(z)
      return(list(at = as.numeric(days)[keep], labels = format(days[keep], "%b %d")))
    }
    if (scale == "linear") {
      u <- sort(unique(z))
      if (length(u) <= 7L) return(list(at = u, labels = format(u, trim = TRUE, scientific = FALSE)))
      at <- pretty(z, 4L)
      at <- at[at >= min(z) & at <= max(z)]
      return(list(at = at, labels = format(at, trim = TRUE, scientific = FALSE)))
    }
    ticks <- log_ticks(raw, 4L)
    at <- if (scale == "log") log(ticks) else log1p(ticks)
    labels <- if (length(ticks)) compact(ticks, dollars) else character()
    if (scale == "log1p" && any(raw == 0)) {
      at <- c(0, at)
      labels <- c("0", labels)
    }
    list(at = at, labels = labels)
  }
  dist_grid <- function(kind) function() {
    graphics::par(mfrow = c(4, 5), mar = c(2.6, 2.6, 2.2, 0.8), oma = c(1.6, 0, 0.2, 0),
                  mgp = c(1.7, 0.35, 0), cex.axis = 0.72)
    for (i in seq_len(nrow(dist_spec))) {
      variable <- dist_spec$variable[i]
      scale <- dist_spec$scale[i]
      raw <- if (variable == "date") as.numeric(d$sale_date) else d[[variable]]
      z <- switch(scale, log = log(raw), log1p = log1p(raw), raw)
      ax <- dist_axis(raw, z, scale, dollars = variable == "price")
      note <- switch(scale, log = " (log)", log1p = " (log1p)", "")
      if (kind == "hist") {
        u <- sort(unique(z))
        breaks <- if (length(u) == 1L) c(u - 0.5, u + 0.5) else if (length(u) <= 12L) {
          w <- min(diff(u))
          sort(unique(round(c(u - w / 2, u + w / 2), 8)))
        } else 25L
        h <- graphics::hist(z, breaks = breaks, plot = FALSE, include.lowest = TRUE)
        xlim <- range(h$breaks)
        graphics::plot.new()
        graphics::plot.window(xlim = xlim, ylim = c(0, max(h$counts) * 1.06), xaxs = "i", yaxs = "i")
        graphics::rect(h$breaks[-length(h$breaks)], 0, h$breaks[-1], h$counts,
                       col = teal, border = cream, lwd = 0.4)
        counts_at <- pretty(c(0, max(h$counts)), 3L)
        graphics::axis(2, at = counts_at, labels = compact(counts_at), tick = FALSE, cex.axis = 0.62)
      } else {
        pad <- max(diff(range(z)) * 0.04, 0.05)
        xlim <- range(z) + c(-pad, pad)
        graphics::plot.new()
        graphics::plot.window(xlim = xlim, ylim = c(0.4, 1.6), xaxs = "i")
        graphics::boxplot(z, horizontal = TRUE, add = TRUE, at = 1, axes = FALSE, boxwex = 0.6,
                          col = grDevices::adjustcolor(teal, 0.3), border = navy, medcol = navy, medlwd = 2,
                          whiskcol = muted, staplecol = muted,
                          outcol = grDevices::adjustcolor(navy, 0.4), outpch = 16, outcex = 0.35)
      }
      if (length(ax$at)) graphics::axis(1, at = ax$at, labels = ax$labels, tick = FALSE)
      graphics::box(col = "#cfdad7", lwd = 0.85)
      graphics::title(main = paste0(dist_spec$label[i], note), cex.main = 0.9, font.main = 2, line = 0.5)
    }
  }
  save("hist-grid", dist_grid("hist"), width = 1800, height = 1300,
       footer = paste(scope, "|  y axis: record counts  |  (log): natural-log spacing, ticks in original units"))
  save("box-grid", dist_grid("box"), width = 1800, height = 1300,
       footer = paste(scope, "|  box: middle 50%; line: median; dots: beyond the whiskers  |  (log): natural-log spacing"))

  # Categorical columns: ZIP code bars, grade and condition counts, and a note for the identifier.
  bar_grid <- function() {
    graphics::par(mfrow = c(2, 2), mar = c(2.8, 7.2, 2.4, 2.2), oma = c(1.6, 0, 0.2, 0),
                  mgp = c(1.7, 0.35, 0), cex.axis = 0.75)
    panel_head <- function(x) graphics::title(main = x, cex.main = 0.9, font.main = 2, line = 0.5)
    top_bars <- function(x, name, keep = 8L) {
      counts <- sort(table(x), decreasing = TRUE)
      shown <- head(counts, keep)
      if (length(counts) > keep) shown <- c(shown, setNames(sum(counts[-seq_len(keep)]),
                                                          paste0("Other (", length(counts) - keep, ")")))
      shown <- rev(shown)
      mids <- graphics::barplot(shown, horiz = TRUE, border = NA, axes = FALSE, names.arg = rep("", length(shown)),
                                col = ifelse(grepl("^Other", names(shown)), muted, teal),
                                xlim = c(0, max(shown) * 1.22), ylim = c(0, max(length(shown) * 1.2, 4)))
      graphics::text(0, mids, names(shown), adj = 1, xpd = NA, cex = 0.78, col = muted)
      graphics::text(shown, mids, fmt(as.numeric(shown)), pos = 4, cex = 0.72, col = navy, xpd = NA)
      panel_head(paste0(name, " (", length(counts), if (length(counts) == 1L) " value)" else " values)"))
    }
    level_bars <- function(x, name) {
      counts <- table(x)
      mids <- graphics::barplot(counts, col = teal, border = NA, space = 0.4, axes = FALSE, ylim = c(0, max(counts) * 1.18))
      graphics::text(mids, counts, fmt(as.numeric(counts)), pos = 3, cex = 0.62, col = navy, xpd = NA)
      panel_head(name)
    }
    top_bars(d$zipcode, "ZIP code")
    level_bars(d$grade, "Grade (1 = lowest, 13 = highest)")
    level_bars(d$condition, "Condition (1 = poor, 5 = excellent)")
    graphics::plot.new()
    graphics::text(0.5, 0.62, paste0("Property id: ", fmt(length(unique(d$id))), " unique values"), cex = 1.05, font = 2, col = navy)
    graphics::text(0.5, 0.44, paste0("across ", fmt(nrow(d)), " records (", fmt(nrow(d) - length(unique(d$id))), " are repeat sales of a house),"), cex = 0.9, col = muted)
    graphics::text(0.5, 0.32, "so it identifies properties and is not charted", cex = 0.9, col = muted)
    panel_head("Property id")
  }
  save("bar-grid", bar_grid, width = 1800, height = 1000,
       footer = paste(scope, "|  categorical columns  |  ZIP code shows the 8 largest groups; the rest are combined"))

  # Lower-triangle Pearson heatmap on the original scale; strong pairs are outlined.
  save("pearson", function() {
    numeric_rows <- dist_spec$scale != "date"
    vars <- dist_spec$variable[numeric_rows]
    labs <- dist_spec$label[numeric_rows]
    r <- stats::cor(d[vars], use = "pairwise.complete.obs")
    k <- length(vars)
    cut <- 0.4
    ramp <- grDevices::colorRampPalette(c("#2b6f9e", "#f8f4ea", orange))(201L)
    col_of <- function(x) ramp[pmin(201L, pmax(1L, round((x + 1) / 2 * 200) + 1L))]
    graphics::par(mar = c(6.2, 8.4, 4.2, 1))
    graphics::plot.new()
    graphics::plot.window(xlim = c(0.5, k + 0.5), ylim = c(0.5, k + 0.5), asp = 1)
    strong_pairs <- 0L
    for (i in seq_len(k)) for (j in seq_len(i)) {
      x <- r[i, j]
      y <- k - i + 1
      strong <- i != j && !is.na(x) && abs(x) > cut
      graphics::rect(j - 0.5, y - 0.5, j + 0.5, y + 0.5, border = cream, lwd = 1.2,
                     col = if (i == j) "#e9f0ee" else if (is.na(x)) "#e4e7e6" else col_of(x))
      if (i == j) next
      if (strong) {
        strong_pairs <- strong_pairs + 1L
        graphics::rect(j - 0.5, y - 0.5, j + 0.5, y + 0.5, col = NA, border = navy, lwd = 2.6)
      }
      graphics::text(j, y, formatC(x, digits = 2, format = "f"), cex = if (strong) 0.9 else 0.68,
                     font = if (strong) 2 else 1,
                     col = if (strong) (if (abs(x) > 0.7) "white" else navy) else muted)
    }
    graphics::text(seq_len(k), 0.3, labs, srt = 45, adj = c(1, 1), xpd = NA, cex = 0.85, col = muted)
    graphics::text(0.38, k - seq_len(k) + 1, labs, adj = 1, xpd = NA, cex = 0.85, col = muted)
    bar_x <- seq(k * 0.5, k - 0.5, length.out = 61L)
    graphics::rect(bar_x[-61L], k - 0.1, bar_x[-1L], k + 0.3, border = NA, col = col_of(seq(-1, 1, length.out = 60L)))
    graphics::text(c(bar_x[1L], mean(range(bar_x)), bar_x[61L]), k - 0.42, c("-1", "0", "+1"), cex = 0.75, col = muted)
    graphics::text(mean(range(bar_x)), k - 1.15, paste0("Outlined cells: |r| > ", format(cut, nsmall = 2L)),
                   cex = 0.95, font = 2, col = navy)
    graphics::text(mean(range(bar_x)), k - 1.85, paste0(strong_pairs, " of ", k * (k - 1L) / 2L, " pairs"),
                   cex = 0.85, col = muted)
    graphics::title(main = "Pearson correlation", line = 2.6)
  }, width = 1500, height = 1300,
  footer = paste(scope, "|  original units, not log-transformed  |  each pair shown once"))

  # Price-focused EDA: distribution, relationships with price, and segments.
  price_stats <- eda$tables$price_summary
  pr <- price_stats[price_stats$variable == "price", ]
  pl <- price_stats[price_stats$variable == "log_price", ]
  usd <- function(x) paste0("$", formatC(round(x), big.mark = ",", format = "d"))
  panel_title <- function(x, line = 0.8) graphics::title(main = x, cex.main = 1.05, font.main = 2, line = line)
  price_ticks <- log_ticks(d$price, 6L)

  save("price-dist", function() {
    price <- d$price
    lp <- log(price)
    graphics::par(mfrow = c(2, 2), mar = c(4.4, 4.8, 3, 1), oma = c(1.6, 0, 0.2, 0), mgp = c(2.7, 0.6, 0), cex.axis = 0.85)
    cap <- unname(stats::quantile(price, 0.99))
    h <- graphics::hist(price[price <= cap], breaks = 40, plot = FALSE)
    graphics::plot.new()
    graphics::plot.window(xlim = range(h$breaks), ylim = c(0, max(h$counts) * 1.08), xaxs = "i", yaxs = "i")
    graphics::rect(h$breaks[-length(h$breaks)], 0, h$breaks[-1], h$counts, col = teal, border = cream, lwd = 0.4)
    ticks <- pretty(range(h$breaks), 5L)
    graphics::axis(1, at = ticks, labels = compact(ticks, TRUE), tick = FALSE)
    counts_at <- pretty(c(0, max(h$counts)), 4L)
    graphics::axis(2, at = counts_at, labels = compact(counts_at), tick = FALSE)
    graphics::abline(v = stats::median(price), col = navy, lwd = 2)
    graphics::abline(v = mean(price), col = orange, lwd = 2, lty = 2)
    graphics::legend("topright", bty = "n", cex = 0.85, lty = c(1, 2), lwd = 2, col = c(navy, orange),
                     legend = c(paste("median", usd(stats::median(price))), paste("mean", usd(mean(price)))))
    graphics::text(graphics::par("usr")[2], max(h$counts) * 0.5, adj = c(1, 0.5), cex = 0.8, col = muted,
                   labels = paste0(fmt(sum(price > cap)), " sales above ", usd(cap), "\nnot shown (max ", usd(max(price)), ")"))
    graphics::box(col = "#cfdad7")
    graphics::title(xlab = "Sale price (raw scale)", ylab = "Sales")
    panel_title(sprintf("Raw price: skewness %.1f", pr$skewness))

    hl <- graphics::hist(lp, breaks = 35, plot = FALSE)
    xs <- seq(min(hl$breaks), max(hl$breaks), length.out = 200)
    normal <- stats::dnorm(xs, mean(lp), stats::sd(lp))
    graphics::plot.new()
    graphics::plot.window(xlim = range(hl$breaks), ylim = c(0, max(hl$density, normal) * 1.08), xaxs = "i", yaxs = "i")
    graphics::rect(hl$breaks[-length(hl$breaks)], 0, hl$breaks[-1], hl$density, col = teal, border = cream, lwd = 0.4)
    graphics::lines(xs, normal, col = orange, lwd = 2.5)
    graphics::axis(1, at = log(price_ticks), labels = compact(price_ticks, TRUE), tick = FALSE)
    graphics::axis(2, tick = FALSE)
    graphics::legend("topright", bty = "n", cex = 0.85, lty = 1, lwd = 2.5, col = orange, legend = "normal, same mean and sd")
    graphics::box(col = "#cfdad7")
    graphics::title(xlab = "Sale price (log scale)", ylab = "Density")
    panel_title(sprintf("Log price: skewness %.2f", pl$skewness))

    q <- stats::qqnorm(lp, plot.it = FALSE)
    graphics::plot(q$x, q$y, pch = 16, cex = 0.35, col = grDevices::adjustcolor(navy, 0.3), axes = FALSE, xlab = "", ylab = "")
    graphics::axis(1, tick = FALSE)
    graphics::axis(2, at = log(price_ticks), labels = compact(price_ticks, TRUE), tick = FALSE)
    stats::qqline(lp, col = orange, lwd = 2)
    graphics::box(col = "#cfdad7")
    graphics::title(xlab = "Normal quantile", ylab = "Sale price (log scale)")
    panel_title("Log price against the normal")

    graphics::boxplot(lp, horizontal = TRUE, axes = FALSE, boxwex = 0.5, col = grDevices::adjustcolor(teal, 0.3), border = navy,
                      medcol = navy, medlwd = 2, whiskcol = muted, staplecol = muted,
                      outcol = grDevices::adjustcolor(navy, 0.4), outpch = 16, outcex = 0.5)
    graphics::axis(1, at = log(price_ticks), labels = compact(price_ticks, TRUE), tick = FALSE)
    graphics::abline(v = c(pl$fence_low, pl$fence_high), col = orange, lty = 2, lwd = 1.6)
    note <- paste0(fmt(pl$below_fence), " below and ", fmt(pl$above_fence), " above the Tukey fences (dashed)
",
                   "raw scale: ", fmt(pr$above_fence), " sales above ", usd(pr$fence_high))
    x0 <- mean(range(lp))
    half_w <- graphics::strwidth(note, cex = 0.8) / 2 + 0.05
    half_h <- graphics::strheight(note, cex = 0.8) / 2 + 0.03
    graphics::rect(x0 - half_w, 1.36 - half_h, x0 + half_w, 1.36 + half_h, col = cream, border = NA)
    graphics::text(x0, 1.36, note, adj = c(0.5, 0.5), cex = 0.8, col = muted)
    graphics::title(xlab = "Sale price (log scale)")
    panel_title("Outliers on the log scale")
  }, width = 1800, height = 1150,
  footer = paste(scope, "|  raw histogram is cut at the 99th percentile  |  Tukey fences (see glossary)"))

  save("corr-price", function() {
    cr <- eda$tables$correlations
    cr <- cr[cr$variable %in% dist_spec$variable, ]
    cr <- cr[order(cr$spearman_price), ]
    n <- nrow(cr)
    labs <- dist_spec$label[match(cr$variable, dist_spec$variable)]
    graphics::par(mar = c(5, 1, 4.2, 1.5), oma = c(1.8, 9.6, 0.2, 0.3))
    graphics::plot.new()
    graphics::plot.window(xlim = c(-0.15, 0.85), ylim = c(0.5, n + 0.5))
    ticks <- seq(-0.2, 0.8, by = 0.2)
    graphics::abline(v = ticks, col = grid)
    graphics::abline(v = 0, col = muted, lwd = 1.6)
    graphics::abline(v = c(-0.4, 0.4), col = orange, lty = 3, lwd = 1.4)
    lows <- pmin(cr$spearman_price, cr$pearson_price, cr$pearson_log_price)
    highs <- pmax(cr$spearman_price, cr$pearson_price, cr$pearson_log_price)
    graphics::segments(lows, seq_len(n), highs, seq_len(n), col = "#b9c6c3", lwd = 2)
    graphics::points(cr$pearson_price, seq_len(n), pch = 1, cex = 1.5, lwd = 2, col = navy)
    graphics::points(cr$pearson_log_price, seq_len(n), pch = 18, cex = 1.7, col = orange)
    graphics::points(cr$spearman_price, seq_len(n), pch = 19, cex = 1.5, col = teal)
    graphics::text(highs + 0.025, seq_len(n), sprintf("%.2f", cr$spearman_price), pos = 4, cex = 0.8, col = teal, font = 2, xpd = NA)
    graphics::axis(1, at = ticks, labels = format(ticks, nsmall = 1), tick = FALSE)
    graphics::mtext(labs, side = 2, at = seq_len(n), las = 1, line = 0.6, cex = 0.9, col = muted)
    graphics::legend("bottomright", bty = "n", cex = 0.85, pch = c(19, 1, 18), col = c(teal, navy, orange), pt.lwd = 2,
                     legend = c("Spearman with price (value shown)", "Pearson with price", "Pearson with log price"))
    graphics::title(xlab = "Correlation (dotted lines: +/- 0.40)")
    graphics::title(main = "Correlation of each feature with price", line = 1.6)
  }, width = 1800, height = 1000,
  footer = paste(scope, "|  Spearman is rank-based, so it is not distorted by the price skew and outliers"))

  save("scatter-key", function() {
    cr <- eda$tables$correlations
    cr <- cr[cr$variable %in% dist_spec$variable, ]
    top <- head(cr$variable[order(-abs(cr$spearman_price))], 6L)
    lp <- log(d$price)
    graphics::par(mfrow = c(2, 3), mar = c(4.4, 4.9, 3, 0.8), oma = c(1.6, 0, 0.2, 0), mgp = c(2.8, 0.6, 0), cex.axis = 0.85)
    for (v in top) {
      i <- match(v, dist_spec$variable)
      scale <- dist_spec$scale[i]
      raw <- d[[v]]
      z <- switch(scale, log = log(raw), log1p = log1p(raw), raw)
      ax <- dist_axis(raw, z, scale)
      graphics::plot(z, lp, pch = 16, cex = 0.3, col = grDevices::adjustcolor(navy, 0.25), axes = FALSE, xlab = "", ylab = "")
      levels_z <- sort(unique(z))
      if (length(levels_z) <= 12L) {
        med <- vapply(levels_z, function(u) stats::median(lp[z == u]), numeric(1))
        graphics::lines(levels_z, med, type = "b", col = orange, lwd = 2.5, pch = 18, cex = 1.6)
      } else {
        graphics::lines(stats::lowess(z, lp), col = orange, lwd = 3)
      }
      if (length(ax$at)) graphics::axis(1, at = ax$at, labels = ax$labels, tick = FALSE)
      graphics::axis(2, at = log(price_ticks), labels = compact(price_ticks, TRUE), tick = FALSE)
      graphics::box(col = "#cfdad7")
      note <- switch(scale, log = " (log scale)", log1p = " (log1p scale)", "")
      graphics::title(xlab = paste0(dist_spec$label[i], note), ylab = "Sale price (log scale)")
      panel_title(sprintf("%s: Spearman %.2f", dist_spec$label[i], cr$spearman_price[cr$variable == v]))
    }
  }, width = 1800, height = 1100,
  footer = paste(scope, "|  orange: smooth trend curve, or the median per value for features with 12 or fewer values"))

  # Map of sale prices: each sale is a dot at its coordinates, coloured by price percentile.
  downtown <- c(lat = 47.6062, long = -122.3321)   # downtown Seattle
  eastside <- c(lat = 47.6101, long = -122.2015)   # downtown Bellevue
  save("price-map", function() {
    pct <- rank(d$price, ties.method = "average") / nrow(d)
    ramp <- grDevices::colorRampPalette(c("#2b6f9e", "#8fb8a8", "#f4e9b8", "#e9a35b", "#b8421f"))(100)
    shade <- ramp[pmax(1L, ceiling(pct * 100))]
    first <- order(d$price)                               # expensive homes are drawn last, on top
    graphics::par(mar = c(4.4, 4.8, 3.4, 7.4))
    graphics::plot(d$long[first], d$lat[first], pch = 16, cex = 0.4, col = shade[first], axes = FALSE, xlab = "", ylab = "", xlim = range(d$long) + c(-0.12, 0),
                   asp = 1 / cos(mean(d$lat) * pi / 180))
    graphics::axis(1, tick = FALSE, line = -0.6)
    graphics::axis(2, tick = FALSE, line = -0.6)
    graphics::box(col = "#cfdad7")
    graphics::title(xlab = "Longitude", ylab = "Latitude")
    graphics::title(main = "Where the sales are, coloured by price", line = 1.4)
    graphics::points(c(downtown[["long"]], eastside[["long"]]), c(downtown[["lat"]], eastside[["lat"]]), pch = 21, bg = "white", col = navy, cex = 1.6, lwd = 2)
    graphics::text(downtown[["long"]], downtown[["lat"]], "Downtown Seattle", pos = 2, cex = 0.8, col = navy, font = 2)
    graphics::text(eastside[["long"]], eastside[["lat"]], "Bellevue", pos = 4, cex = 0.8, col = navy, font = 2)
    # colour bar in the right margin
    usr <- graphics::par("usr")
    x0 <- usr[2] + 0.04 * (usr[2] - usr[1])
    x1 <- x0 + 0.035 * (usr[2] - usr[1])
    ys <- seq(usr[3], usr[4], length.out = 101L)
    graphics::rect(x0, ys[-101L], x1, ys[-1L], col = ramp, border = NA, xpd = NA)
    marks <- c(0.05, 0.25, 0.5, 0.75, 0.95)
    graphics::text(x1, usr[3] + marks * (usr[4] - usr[3]), compact(signif(stats::quantile(d$price, marks, names = FALSE), 2), TRUE), pos = 4, cex = 0.8, col = muted, xpd = NA)
    graphics::text((x0 + x1) / 2, usr[4] + 0.03 * (usr[4] - usr[3]), "Price", cex = 0.85, col = navy, font = 2, xpd = NA)
  }, width = 1500, height = 1300,
  footer = paste(scope, "|  colour = price percentile; scale labels mark the 5th to 95th percentile"))

  zip_rows <- sum(eda$tables$zip_summary$n >= 20)
  save("price-zip", function() {
    z <- eda$tables$zip_summary
    z <- z[z$n >= 20, ]
    z <- z[order(z$median_price), ]
    k <- nrow(z)
    graphics::par(mar = c(4.6, 1, 3.4, 1.5), oma = c(1.8, 5.5, 0.2, 0.3))
    xr <- log(range(c(z$q25_price, z$q75_price)))
    graphics::plot.new()
    graphics::plot.window(xlim = xr + c(-0.05, 0.05), ylim = c(0.5, k + 0.5))
    ticks <- log_ticks(c(z$q25_price, z$q75_price), 6L)
    graphics::abline(v = log(ticks), col = grid)
    graphics::abline(v = log(stats::median(d$price)), col = orange, lty = 2, lwd = 1.6)
    graphics::segments(log(z$q25_price), seq_len(k), log(z$q75_price), seq_len(k), col = teal, lwd = 3)
    graphics::points(log(z$median_price), seq_len(k), pch = 19, col = navy, cex = 0.9)
    graphics::axis(1, at = log(ticks), labels = compact(ticks, TRUE), tick = FALSE)
    graphics::mtext(paste0(z$zipcode, " (", z$n, ")"), side = 2, at = seq_len(k),
                    las = 1, line = 0.4, cex = 0.62, col = muted)
    graphics::title(xlab = "Sale price (log scale)")
    graphics::title(main = "Sale price by ZIP code (number of sales in parentheses)", line = 1.4)
  }, width = 1700, height = 360 + 27 * zip_rows,
  footer = paste0("ZIP codes with 20+ sales: ", zip_rows, " of ", nrow(eda$tables$zip_summary), " (",
                  sprintf("%.0f%%", 100 * sum(eda$tables$zip_summary$n[eda$tables$zip_summary$n >= 20]) / nrow(d)),
                  " of records)  |  dot: median; bar: middle 50%; dashed: overall median"))

  save("price-year", function() {
    dd <- eda$tables$decade_summary
    f <- factor(10 * (d$yr_built %/% 10), levels = dd$decade)
    labs <- paste0(dd$decade, "s")
    graphics::par(mfrow = c(1, 3), mar = c(5.6, 4.9, 3.2, 0.8), oma = c(1.6, 0, 0.2, 0), mgp = c(3.2, 0.6, 0), cex.axis = 0.85)
    graphics::boxplot(log(d$price) ~ f, axes = FALSE, xlab = "", ylab = "", col = grDevices::adjustcolor(teal, 0.3), border = navy,
                      medcol = navy, medlwd = 2, whiskcol = muted, staplecol = muted,
                      outcol = grDevices::adjustcolor(navy, 0.4), outpch = 16, outcex = 0.3)
    graphics::axis(2, at = log(price_ticks), labels = compact(price_ticks, TRUE), tick = FALSE)
    graphics::axis(1, at = seq_along(labs), labels = labs, las = 2, tick = FALSE)
    graphics::box(col = "#cfdad7")
    graphics::title(ylab = "Sale price (log scale)")
    panel_title("Price by decade built")
    line_panel <- function(values, ylab, main, dollars) {
      graphics::plot(seq_along(labs), values, type = "b", pch = 19, cex = 1.3, col = teal, lwd = 2.5, axes = FALSE,
                     xlab = "", ylab = "", ylim = c(0, max(values) * 1.1))
      graphics::axis(1, at = seq_along(labs), labels = labs, las = 2, tick = FALSE)
      at <- pretty(c(0, max(values)), 4L)
      graphics::axis(2, at = at, labels = if (dollars) compact(at, TRUE) else format(at, big.mark = ","), tick = FALSE)
      graphics::box(col = "#cfdad7")
      graphics::title(ylab = ylab)
      panel_title(main)
    }
    line_panel(dd$median_price_per_sqft, "Median price per sq ft", "Price per square foot", TRUE)
    line_panel(dd$median_sqft_living, "Median living area (sq ft)", "Living area", FALSE)
  }, width = 1800, height = 760,
  footer = paste(scope, "|  decade of construction (yr_built)  |  box: middle 50%; line: median"))

  save("price-quality", function() {
    graphics::par(mfrow = c(2, 2), mar = c(5, 4.9, 4, 0.8), oma = c(1.6, 0, 0.2, 0), mgp = c(2.8, 0.6, 0), cex.axis = 0.85)
    quality_panel <- function(variable, main, level_labels = NULL, label_cex = 0.85) {
      f <- factor(d[[variable]])
      n <- as.vector(table(f))
      med <- as.vector(tapply(d$price, f, stats::median))
      graphics::boxplot(log(d$price) ~ f, axes = FALSE, xlab = "", ylab = "", col = grDevices::adjustcolor(teal, 0.3), border = navy,
                        medcol = navy, medlwd = 2, whiskcol = muted, staplecol = muted,
                        outcol = grDevices::adjustcolor(navy, 0.4), outpch = 16, outcex = 0.3)
      at <- seq_along(n)
      lab <- if (is.null(level_labels)) levels(f) else level_labels
      graphics::axis(1, at = at, labels = paste0(lab, "\nn=", fmt(n)), tick = FALSE, padj = 0.5, cex.axis = label_cex, gap.axis = -1)
      graphics::axis(3, at = at, labels = compact(signif(med, 3), TRUE), tick = FALSE, cex.axis = min(0.75, label_cex), line = -0.4, gap.axis = -1)
      graphics::axis(2, at = log(price_ticks), labels = compact(price_ticks, TRUE), tick = FALSE)
      graphics::box(col = "#cfdad7")
      graphics::title(ylab = "Sale price (log scale)")
      panel_title(main, line = 1.9)
    }
    quality_panel("condition", "Condition (1 = poor, 5 = excellent)")
    quality_panel("grade", "Grade (1 = lowest, 13 = highest)", label_cex = 0.6)
    quality_panel("view", "View rating (0 = none, 4 = best)")
    quality_panel("waterfront", "Waterfront", c("No", "Yes"))
  }, width = 1800, height = 1500,
  footer = paste("box: middle 50%; line: median; top axis: median price; n under each category"))

  # Deeper EDA: VIF for the full feature set and after removing the exact sum.
  save("vif", function() {
    vif <- eda$tables$vif
    models <- c(all_features = paste0("All ", length(unique(vif$variable)), " features"), without_sqft_living = "Without sqft_living")
    labels <- rev(unique(vif$variable))
    finite <- vif$vif[is.finite(vif$vif)]
    if (!length(labels)) return(empty("Variance inflation factors"))
    upper <- max(20, finite) * 1.6
    ticks <- c(1, 2, 5, 10, 20, 50, 100, 200, 500)
    ticks <- ticks[ticks <= upper]
    amber <- "#c9a227"
    graphics::par(mfrow = c(1, 2), mar = c(5.4, 1, 4.2, 1.2), oma = c(1.8, 9.4, 1.6, 0.3))
    for (m in names(models)) {
      rows <- vif[vif$model == m & !is.na(vif$vif), ]
      pos <- match(rows$variable, labels)
      exact <- !is.finite(rows$vif)
      shown <- pmin(rows$vif, upper)
      color <- ifelse(exact | rows$vif >= 10, orange, ifelse(rows$vif >= 5, amber, teal))
      graphics::plot.new()
      graphics::plot.window(xlim = log(c(1, upper)), ylim = c(0.5, length(labels) + 0.5))
      graphics::abline(v = log(ticks), col = grid)
      graphics::abline(v = log(c(5, 10)), col = c(amber, orange), lty = 2, lwd = 1.6)
      graphics::segments(0, pos, log(shown), pos, col = color, lwd = 5)
      graphics::points(log(shown), pos, pch = ifelse(exact, 17, 19), col = color, cex = 1.3)
      graphics::text(log(shown), pos, ifelse(exact, "Inf: exact sum", formatC(rows$vif, digits = 2, format = "f")),
                     pos = ifelse(exact, 3, 4), offset = 0.45, cex = 0.78, col = ifelse(exact, orange, navy), font = 2, xpd = NA)
      removed <- setdiff(labels, rows$variable)
      if (length(removed)) graphics::text(0, match(removed, labels), "removed", pos = 4, cex = 0.78, col = muted, font = 3)
      graphics::axis(1, at = log(ticks), labels = ticks, tick = FALSE)
      if (m == names(models)[1]) graphics::mtext(labels, side = 2, at = seq_along(labels), las = 1,
                                                 line = 0.6, cex = 0.9, col = muted)
      graphics::title(xlab = "VIF (logarithmic scale)")
      graphics::title(main = models[[m]], line = 1.2, cex.main = 1.15)
    }
    graphics::mtext("Variance inflation factors", side = 3, outer = TRUE, line = -0.2, cex = 1.35, font = 2, col = navy)
  }, width = 2000, height = 1150,
  footer = paste(scope, "|  raw feature scale  |  dashed lines: VIF 5 and 10"))
  # Outlier band used by the feature-engineering section (only when its CSVs exist).
  if (dir.exists(file.path(output_dir, "feature_engineering"))) {
    save("fe-ppsf", function() {
      ppsf <- d$price / d$sqft_living
      band <- unname(stats::quantile(ppsf, c(0.01, 0.99)))
      h <- graphics::hist(log(ppsf), breaks = 60, plot = FALSE)
      outside <- h$mids < log(band[1]) | h$mids > log(band[2])
      graphics::par(mar = c(4.8, 4.8, 3.4, 1.2))
      graphics::plot.new()
      graphics::plot.window(xlim = range(h$breaks), ylim = c(0, max(h$counts) * 1.08), xaxs = "i", yaxs = "i")
      graphics::rect(h$breaks[-length(h$breaks)], 0, h$breaks[-1], h$counts, col = ifelse(outside, orange, teal), border = cream, lwd = 0.4)
      graphics::abline(v = log(band), col = navy, lty = 2, lwd = 2)
      ticks <- log_ticks(ppsf, 7L)
      graphics::axis(1, at = log(ticks), labels = compact(ticks, TRUE), tick = FALSE)
      counts_at <- pretty(c(0, max(h$counts)), 4L)
      graphics::axis(2, at = counts_at, labels = compact(counts_at), tick = FALSE)
      graphics::box(col = "#cfdad7")
      graphics::text(log(band[1]), max(h$counts) * 0.96, pos = 2, cex = 0.85, col = navy, labels = paste0("lower edge ", paste0("$", round(band[1])), " per sq ft"))
      graphics::text(log(band[2]), max(h$counts) * 0.96, pos = 4, cex = 0.85, col = navy, labels = paste0("upper edge ", paste0("$", round(band[2])), " per sq ft"))
      graphics::title(xlab = "Price per square foot of living area (log scale)", ylab = "Sales")
      graphics::title(main = paste0(fmt(sum(ppsf < band[1] | ppsf > band[2])), " sales fall outside the band (orange)"), line = 1.2)
    }, width = 1800, height = 760,
    footer = paste(scope, "|  illustration on all sales; each fold learns its own band from its training rows only"))
  }

  invisible(NULL)
}
