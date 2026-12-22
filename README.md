# Predicting house prices in King County, Washington

This project predicts the sale price of 21,613 houses sold around Seattle between May 2014 and May 2015. On the 4,331 most recent sales, a tuned XGBoost model has a median absolute error of 10.0% and a mean absolute error of $74,100, which is 13% below linear regression. Two sources of error stand out: prices rose in spring 2015 faster than the model followed, and the file describes a resold house with one fixed record. Adding the sale date and refitting monthly lowers the mean absolute error to $66,900.

Methods: R, seven model families, cross-validation grouped by property, a time-based test set, bootstrap intervals and SHAP values. [Full report](https://q-vietle.github.io/projects/king-county/)

<p align="center"><img src="reports/figures/map.png" width="500" alt="Map of 21,613 sales colored by price per square foot. Prices are highest by the water and near downtown Seattle"></p>

## Model comparison

The models use size, quality grade, age, ZIP code, coordinates and distance to downtown Seattle and Bellevue. I tested them in two ways. The later-sales test trains on sales before March 10, 2015 and predicts the rest, which is how such a model would be used. The random test holds out 20% of the houses, with all sales of a house on the same side. The random forest and XGBoost were tuned separately for each test, on its training sales only.

| Model | Later sales: mean absolute error | Later sales: median error | Random split: mean absolute error | Random split: median error |
|---|---:|---:|---:|---:|
| Median price of the training sales | $224,800 | 33.0% | $226,400 | 34.4% |
| Linear regression (OLS) | $85,100 | 11.2% | $77,700 | 10.7% |
| Random forest | $80,200 | 10.1% | $69,500 | 8.5% |
| XGBoost | $74,100 | 10.0% | $62,100 | 8.0% |

On later sales, the 95% interval for XGBoost is $70,800 to $77,500, and its error is 13% below linear regression (11% to 15%). The random split looks better for every model except the overall median. XGBoost loses the most, with a 19% higher error on later sales. In that test, 90 of the later sales are of houses that were also sold in the training period, so the split is by time only.

## Price drift in spring 2015

To see where the error comes from, I predicted every sale with a model fitted to the other four fifths of the houses and compared the sale price with the prediction by month.

<p align="center"><img src="reports/figures/months.png" width="760" alt="Median signed error by month with 95 percent intervals. Within 2 percent of zero until January 2015, then rising to 8 percent in May"></p>

Until January 2015 the median difference stays within 2% of zero. By May, houses sell for 7.9% more than predicted. The file holds only one full spring, so a seasonal effect and a rising market cannot be separated.

The same shortfall appears on later sales, where the median sale is 7.2% above the prediction (6.6% to 7.7%). Refitting is the usual remedy, so I tested three monthly schedules against fitting once.

<p align="center"><img src="reports/figures/refit.png" width="760" alt="Median signed error in March, April and May 2015 under four refitting schedules. Adding the sale date brings it closest to zero"></p>

| Schedule | Sale price above prediction, median | Mean absolute error |
|---|---:|---:|
| Fitted once | 7.2% | $74,100 |
| Refitted monthly on all past sales | 6.8% | $72,900 |
| Refitted monthly on the last three months | 4.4% | $76,200 |
| Refitted monthly on all past sales, with sale date as an input | 1.9% | $66,900 |

Refitting alone changes little, because older sales still dominate and the model has no information about time. A three-month window reduces the shortfall but discards most of the training data. Adding the sale date keeps all the data and lowers the mean absolute error by 10% (8% to 11%). The schedules were compared on a single spring, so the gain should be confirmed on another year.

## The largest misses

Of all sales, 139 ended more than 40% below the prediction. Among these, 12% (8% to 19%) are of houses that appear in the file more than once, compared with 1.6% of the other sales. This led to a closer look at all 176 houses sold more than once.

<p align="center"><img src="reports/figures/sold_twice.png" width="740" alt="First and last price of 176 houses sold more than once. Most points are far above the line of equal prices"></p>

Their price rose by a median of 54% (48% to 60%) between the first and the last sale, with a median of 178 days in between. All 18 recorded attributes, including grade, condition and year of renovation, are identical at both sales for every house. The file appears to store one description per house, so the model sees the same inputs for two very different prices. The first sale is typically 24% below its prediction and the last one 15% above. Renovation between the sales is a plausible reason that the file cannot confirm, and further tuning cannot remove this error.

Houses resold within a year are a selected group. The 54% describes them and is not an estimate of the return on a typical house.

## Limitations

The data cover one county and 13 months that ended in 2015. Recording the condition of the house at each sale and adding more years would address the two problems above. Without them, predictions for recently renovated houses need a manual check, and signed error by month should be monitored.

## Code

R 4.5 with glmnet, ranger, xgboost, gbm and ggplot2. Everything that learns from data (imputation, scaling, ZIP encoding, outlier limits, tuning) is fitted on training rows only.

| Script | Purpose |
|---|---|
| `scripts/run_features.R` | compares five feature sets |
| `scripts/run_models.R` | compares seven models on both tests |
| `scripts/run_tuning.R` | random search for the three tree models |
| `scripts/run_final.R` | final model, learning curve, SHAP values |
| `scripts/run_validation.R` | tables above and out-of-fold predictions for all sales |
| `scripts/run_eda.R` | data audit and HTML report; run last |
| `scripts/make_readme_figures.R` | figures above and [`reports/readme_numbers.csv`](reports/readme_numbers.csv) |

```sh
git clone https://github.com/q-vietle/king-county-house-prices.git
cd king-county-house-prices
Rscript tests/run_tests.R
Rscript scripts/make_readme_figures.R
```

The other scripts write to `outputs/`. A reviewed snapshot is in [`reports/latest/`](reports/latest), including [scores with intervals](reports/latest/validation/split_scores.csv).
