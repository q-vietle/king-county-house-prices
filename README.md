# Why does a house-price model miss?

21,613 houses were sold around Seattle between May 2014 and May 2015. I built a model that predicts the price of each one and is typically off by 8%. When it is wrong, why?

<p align="center"><img src="reports/figures/map.png" width="520" alt="Map of 21,613 sales coloured by price per square foot. Prices are highest by the water and near downtown"></p>

[Full report](https://q-vietle.github.io/projects/king-county/)

## The model

I compared seven models on houses they had not seen, always keeping all sales of one house on the same side.

| 4,328 unseen sales | Typical error | Average error | Within 20% of the price |
|---|---:|---:|---:|
| Middle price of all houses | $150,000 | $226,408 | 31% |
| XGBoost, tuned | **$35,668** | **$62,059** | **84%** |

Location carries most of the information, then size, then the quality grade.

<p align="center"><img src="reports/latest/figures/eda-final-diag.png" width="820" alt="Predicted against actual prices, error by predicted price, error distribution and error by price group"></p>

## The worst misses

142 houses sold for more than 40% below the prediction. Nothing in the file explains why: they are ordinary, mostly older houses. But 8% of them appear in the file a second time, against 1.6% of the rest. Here is every house that was sold twice:

<p align="center"><img src="reports/figures/sold_twice.png" width="760" alt="First and last price of 176 houses sold twice. Most points are far above the line of equal prices"></p>

A typical one gained **54% in six months**, while the market moved by a few percent. Someone probably bought it cheap, fixed it up and sold it.

The file does not show that. Size, grade, condition and renovation year are the same at both sales, for all 176 houses. It seems to hold one description per house and not one per sale. The model gets the same inputs for two very different prices, so it is about 23% too high on the first sale and 16% too low on the last. Better tuning cannot fix that.

## Then spring came

<p align="center"><img src="reports/figures/months.png" width="760" alt="Median difference between sale price and prediction by month. Near zero until January 2015, then rising to 7 percent in May"></p>

For nine months the model is about right. From February 2015 houses sell for more than it expects, 7% more by May. It could be the season or a rising market. With only one full spring in the file, I cannot tell.

It does explain why a random test looks too good. Trained on sales before 10 March 2015 and tested on later ones, the average error of the untuned model is $76,094 and not $65,027, or 17% higher. That is the better guide for new listings.

## What I would ask for

The state of the house on the day of each sale, and a few more years. Until then I would not use the model on a house that was just renovated, and I would check its prices against recent sales every month.

## Pipeline and code

<details>
<summary>Five steps, from features to report</summary>

| Step | What | Entry point |
|---|---|---|
| 1 | Feature-engineering comparison: five feature sets (A raw numeric, B + row-wise features, C + ZIP target encoding, D + hot-ZIP flag and price tier, E + coordinates and distance to downtown Seattle and Bellevue) | `scripts/run_features.R` |
| 2 | Model comparison: OLS, ridge, lasso, elastic net, random forest, gbm and XGBoost, under a random split and a time split, with repeated 5-fold cross-validation grouped by property | `scripts/run_models.R` |
| 3 | Random-search tuning of the three tree models (20 trials each by default) | `scripts/run_tuning.R` |
| 4 | Final model: test-set diagnostics, learning curve, feature importance and SHAP values | `scripts/run_final.R` |
| 5 | Source audit, exploratory summaries, figures and the HTML report | `scripts/run_eda.R` |

Every step that learns from data (imputation medians, scaling, ZIP encodings,
ZIP grouping, the outlier band) is fitted on training rows only.

Results: `reports/latest/final/final_metrics.csv` and `reports/latest/modeling/ev_test.csv`. The models fit log price and are scored in dollars.

</details>

<details>
<summary>Run it</summary>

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

</details>

<details>
<summary>Layout</summary>

```
data.csv            # King County house sales
R/                  # data validation, EDA, features, models, report and figures
scripts/            # one entry point per pipeline step
tests/              # dependency-free test runner and checks
reports/figures/    # figures on this page
reports/latest/     # reviewed snapshot of a full run: report, figures and CSVs
.github/workflows/  # CI on Ubuntu and Windows
```

</details>

This began as a class project in regression analysis and was later rebuilt
around the full King County dataset. The original PDF write-ups are in the git
history before the restructure.
