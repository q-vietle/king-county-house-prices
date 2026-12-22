# Checks on the saved validation results in reports/latest/validation/ (scripts/run_validation.R). Base R only.
run_validation_tests <- function(project_root, records, check, assert_close) {
  source(file.path(project_root, "R", "features.R"), local = TRUE)
  saved <- function(name) utils::read.csv(file.path(project_root, "reports", "latest", "validation", name))

  check("Saved predictions reproduce the table of four models on both splits", {
    scores <- saved("split_scores.csv")
    predictions <- saved("split_predictions.csv")
    stopifnot(nrow(scores) == 8L, setequal(scores$model, c("median", "ols", "rf", "xgboost")))
    for (i in seq_len(nrow(scores))) {
      rows <- predictions[predictions$split == scores$split[i], ]
      m <- fe_metrics(rows$price, rows[[scores$model[i]]])
      assert_close(c(m[["mae_usd"]], m[["mdape_pct"]], m[["within20_pct"]]),
                   c(scores$mae_usd[i], scores$mdape_pct[i], scores$within20_pct[i]), tolerance = 1e-5)
    }
  })

  check("The later-sales test holds only sales from the cut day on, and the random split separates houses", {
    predictions <- saved("split_predictions.csv")
    later <- fe_time_split(records$sale_date, 0.2)
    random <- fe_holdout_split(records$property_id, 0.2, 42L)
    stopifnot(setequal(predictions$row_id[predictions$split == "later"], records$row_id[later$test]),
              max(records$sale_date[later$train]) < min(records$sale_date[later$test]),
              setequal(predictions$row_id[predictions$split == "random"], records$row_id[random$test]),
              !length(intersect(records$property_id[random$train], records$property_id[random$test])))
  })

  check("Out-of-fold predictions cover every sale and keep all sales of a house in one fold", {
    oof <- saved("cv_predictions.csv")
    stopifnot(identical(oof$row_id, records$row_id), all(is.finite(oof$predicted)), all(oof$predicted > 0),
              all(tapply(oof$fold, records$property_id, function(f) length(unique(f))) == 1L))
  })
}
