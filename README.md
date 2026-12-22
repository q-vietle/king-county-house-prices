# King County house prices: regression analysis

What drives house sale prices in King County, Washington (the Seattle area),
and how well can they be predicted? The project audits the data, explores it,
compares feature-engineering choices and model families, tunes the tree models,
and interprets the final model with SHAP values.

The data (`data.csv`) holds 21,613 house sales from 2 May 2014 to 27 May 2015
across 70 ZIP codes.

**Analysis report: [reports/latest/eda.html](reports/latest/eda.html).**
It covers data quality, exploration, feature engineering, model comparison,
tuning, diagnostics and interpretation in one document.

Published report: [GitHub Pages](https://q-vietle.github.io/projects/king-county/).

## Result

On 4,328 held-out sales (random split, grouped so a property never appears on
both sides), the tuned XGBoost model compares with predicting the training
median as follows:

| Model | RMSE | MAE | Median abs. error | R² | Within 20% of sale price |
|---|---|---|---|---|---|
| Median price | $393,849 | $226,408 | $150,000 | -0.06 | 31.0% |
| XGBoost (tuned) | $131,898 | $62,059 | $35,668 | 0.88 | 84.5% |

**A harder and more realistic test: predicting later sales.** The table above mixes
early and late sales. When the models learn from sales before 10 March 2015 and
predict the 4,331 sales from then on, the untuned XGBoost model's mean absolute error
is $76,094, against $65,027 for the same model on the random split (17% higher). The
time-based figure is the better guide to how the model would do on new listings.

Source: `reports/latest/final/final_metrics.csv` and `reports/latest/modeling/ev_test.csv`. All metrics are in US dollars;
the models fit log1p price and predictions are transformed back.

## Pipeline

| Step | What | Entry point |
|---|---|---|
| 1 | Feature-engineering comparison: five feature sets (A raw numeric, B + row-wise features, C + ZIP target encoding, D + hot-ZIP flag and price tier, E + coordinates and distance to downtown Seattle and Bellevue) | `scripts/run_features.R` |
| 2 | Model comparison: OLS, ridge, lasso, elastic net, random forest, gbm and XGBoost, under a random split and a time split, with repeated 5-fold cross-validation grouped by property | `scripts/run_models.R` |
| 3 | Random-search tuning of the three tree models (20 trials each by default) | `scripts/run_tuning.R` |
| 4 | Final model: test-set diagnostics, learning curve, feature importance and SHAP values | `scripts/run_final.R` |
| 5 | Source audit, exploratory summaries, figures and the HTML report | `scripts/run_eda.R` |

Every step that learns from data (imputation medians, scaling, ZIP encodings,
ZIP grouping, the outlier band) is fitted on training rows only.

## Run it

R 4.5.2 was used for the saved results. The data audit and exploratory code are
base R; the modelling steps need `glmnet`, `ranger`, `xgboost` and `gbm`.

```bash
Rscript -e "install.packages(c('glmnet', 'ranger', 'xgboost', 'gbm'))"

Rscript tests/run_tests.R

Rscript scripts/run_features.R
Rscript scripts/run_models.R
Rscript scripts/run_tuning.R
Rscript scripts/run_final.R
Rscript scripts/run_eda.R
```

Run `run_eda.R` last: it builds the report from the CSVs the other steps
write, and omits a section when its CSVs are missing. Results go to `outputs/`,
which is not tracked; `outputs/eda.html` is the report.

Every script accepts `--data PATH` and `--output PATH`. The modelling scripts
also accept `--seed N` (default 42); `run_models.R` accepts `--repeats N` and
`run_tuning.R` accepts `--trials N`.

Without the modelling packages, the test suite runs its data-quality and
exploratory checks and skips the model-fitting ones.

## Layout

```
data.csv            # King County house sales
R/                  # data validation, EDA, features, models, report and figures
scripts/            # one entry point per pipeline step
tests/              # dependency-free test runner and checks
reports/latest/     # reviewed snapshot of a full run: report, figures and CSVs
.github/workflows/  # CI on Ubuntu and Windows
```

## History

This began as a class project in regression analysis and was later rebuilt
around the full King County dataset. The original PDF write-ups are in the git
history before the restructure.
