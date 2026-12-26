# Forecasting Florida residential electricity use in R

Does a forecast of cooling demand improve monthly electricity forecasts? In the 2023 test year, the two leading models finished almost level. SARIMA achieved the lowest root mean squared error (RMSE), beating the seasonal naïve baseline by **14.7%**. Adding forecast cooling degree days changed RMSE by just **0.26 GWh**.

[Read the full report](report.pdf) · [View the R analysis](forecast.R) · [Inspect the monthly data](data/florida_monthly_electricity.csv)

![Actual and predicted electricity use in Florida in 2023, with RMSE for all six models](infographic.png)

## What the models got right

SARIMA captured the summer peak in August but underestimated its size. The largest gains came from accounting for the annual cycle. A simple baseline that repeated each month's value from the previous year outperformed both nonseasonal models.

| Model | RMSE (GWh) | MAE (GWh) | MAPE |
|---|---:|---:|---:|
| SARIMA | **517.32** | 447.28 | 3.940% |
| SARIMAX | 517.58 | **446.97** | 3.924% |
| STL + ARIMA | 566.02 | 464.96 | **3.918%** |
| Seasonal naïve | 606.80 | 549.95 | 4.870% |
| ARIMAX | 1,102.79 | 832.40 | 6.910% |
| ARIMA | 2,371.46 | 1,965.57 | 16.871% |

Lower values are better. RMSE gives more weight to large errors. Mean absolute error (MAE) measures the average miss in GWh, while mean absolute percentage error (MAPE) expresses it relative to actual use. The best model depends on which error matters most.

## How the forecasts were tested

1. Use January 1990 through December 2022 for training (396 months). Reserve all 12 months of 2023 for evaluation.
2. Inspect trend and seasonality with STL decomposition. Check stationarity with ADF and KPSS tests, compare candidate models and assess residual autocorrelation.
3. Forecast cooling degree days using only training data. This keeps observed 2023 weather out of the ARIMAX and SARIMAX forecasts.
4. Compare all six forecasts with actual 2023 consumption. Select SARIMA(1,0,2)(0,1,1) with a 12-month seasonal period by RMSE.
5. Refit using all 408 months. The report's 2024 projections show what could have been forecast in December 2023.

One test year gives limited evidence about future performance. Rolling forecasts across several summers would help establish whether the small gap between SARIMA and SARIMAX persists.

## Run the analysis

Download and extract the repository. From its root directory, run the following command with R installed.

```sh
Rscript forecast.R
```

In RStudio, open `forecast.R` and click **Source**. Keep the CSV inside `data/`. The script installs missing R packages (`forecast`, `tseries` and `jsonlite`) from CRAN, which requires internet access on first use.

The script creates `outputs/`. Start with `tables/13_holdout_accuracy.csv` for the ranking and `tables/12_holdout_forecasts_2023.csv` for monthly errors. The figures, fitted models and R session information are also saved there.

## Data and attribution

The [Electricity Consumption Dataset](https://www.kaggle.com/datasets/naveedtaimoor/electricity-consumption-dataset) by Naveed Taimoor, version 2, is the source of the included Florida extract. The extract is shared under [CC BY-SA 4.0](https://creativecommons.org/licenses/by-sa/4.0/).

The extract keeps Florida residential consumption and cooling degree days, adds monthly dates and retains both raw and converted electricity values. Although the workbook labels consumption as GWh, its values are consistent with MWh. Dividing by 1,000 gives a 2023 total of 135,805 GWh, matching the rounded state total discussed in the report.

## Author

**Md Anwarul Karim**  
MS in Data Science and Analytics, East West University  
DSA5021 · Time Series Analysis and Forecasting
