# Seoul Bike Sharing Operational Analytics

An R coursework project connecting hourly demand analysis, forecasting and an illustrative fleet allocation model.

## Business question

How can a bike-sharing operator anticipate demand and allocate a limited fleet across hours?

## Approach

1. Describe rental patterns by time, weather and operating status.
2. Compare seasonal-naive benchmarks, linear regression, random forest and gradient boosting on a chronological validation split. The project also explores SARIMA.
3. Use validation forecasts to illustrate scenario-based fleet allocation with a mixed-integer optimization model.

## Results

The recorded validation comparison selected gradient boosting by RMSE (150.12 rentals per hour), with MAE 103.06 and R² 0.9409. These are results from the coursework run, using functioning hours from September through November 2018 for validation. See [model comparison](model_comparison.csv) and [comparison chart](fig03_model_comparison_rmse_mae.png).

The optimization uses assumed fleet size, rental duration and cost penalties. Its outputs are illustrative and do not establish real-world savings. The model is system-wide and does not represent station routing.

## Run locally

Install R and the packages used by the scripts.

```r
install.packages(c("dplyr", "tidyr", "ggplot2", "lubridate", "zoo",
                   "randomForest", "gbm", "car", "corrplot", "flextable",
                   "officer", "scales", "lpSolve", "readr"))
```

From the repository root run each script in order.

```sh
Rscript 01_descriptive.R
Rscript 02_predictive.R
Rscript 03_prescriptive.R
```

The predictive script writes the validation predictions consumed by the prescriptive script. Generated outputs go to `outputs/` and `prescriptive_outputs/`. Model training may take time.

## Data

[Seoul Bike Sharing Demand, UCI Machine Learning Repository](https://archive.ics.uci.edu/dataset/560/seoul+bike+sharing+demand), licensed [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The included CSV is the course input. Analysis and interpretation are educational.
