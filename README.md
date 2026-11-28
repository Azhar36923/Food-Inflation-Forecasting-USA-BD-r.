# Forecasting Food Price Inflation in R: United States vs Bangladesh

Comparing four time series forecasting models (Naive, Seasonal Naive, ETS, and ARIMA/SARIMA) on 24.5 years of monthly food price inflation for a developed economy (United States) and a developing economy (Bangladesh). The best model for each country, chosen by its error on unseen data, was then used for a 24-month forecast.

Course project for **DSCI-725 Data Mining for Competitive Advantage**, MBA in Business Analytics, University of South Dakota (Spring 2026).

## Business problem

Food price inflation affects household purchasing power, retail pricing and procurement, and policy decisions such as subsidies and interest rates. The goal was to find which forecasting approach gives the most reliable short-term forecast for each country, and whether a more complex model is worth it.

## Data

| Item | Detail |
|---|---|
| Source | [Food Price Inflation dataset on Kaggle](https://www.kaggle.com/datasets/umitka/food-price-inflation), from World Bank Data360 (FAO Consumer Price Index, indicator `FAO_CP_23014`) |
| Scope used | United States and Bangladesh, monthly, January 2001 to June 2025 (294 months per country, no missing values) |
| Variables | `REF_AREA`, `REF_AREA_LABEL`, `TIME_PERIOD`, `OBS_VALUE` (food price inflation, %) |

The dataset is not included in this repository. Download it from Kaggle (see How to run). The [Result](Result) folder holds the tables the script produced from it.

| Country | Mean | Std. dev. | Min | Max |
|---|---|---|---|---|
| Bangladesh | 7.06% | 2.83 | 1.26% | 15.45% |
| United States | 2.57% | 2.89 | -2.86% | 13.53% |

![Food price inflation, United States vs Bangladesh](Plot/01_trend_comparison.png)

## Approach

1. **Data preparation and validation:** date conversion, country filter, missing value and date continuity checks.
2. **Exploratory analysis:** trend plots, seasonal and monthly subseries plots, and 12-month rolling volatility.
3. **Stationarity testing:** ADF and KPSS tests on the original, first-differenced, and seasonally differenced series.
4. **Train/validation split:** the last 24 months of each series held out for validation.
5. **Four models per country:** Naive (baseline), Seasonal Naive, ETS, and ARIMA/SARIMA (`auto.arima()` with a full search).
6. **Evaluation:** RMSE, MAE, MAPE, MASE and Theil's U on the validation set, plus AIC/BIC, ACF/PACF, and Ljung-Box residual tests.
7. **Final forecast:** the model with the lowest validation RMSE was refit on the full series to forecast July 2025 to June 2027, with 80% and 95% prediction intervals.

## Results (24-month validation set)

| Country | Model | RMSE | MAE | MAPE | MASE |
|---|---|---|---|---|---|
| United States | Naive | 2.955 | 2.869 | 214.5% | 1.087 |
| United States | Seasonal Naive | 9.055 | 8.535 | 606.0% | 3.232 |
| United States | ETS | 0.899 | 0.647 | 34.5% | 0.245 |
| United States | **ARIMA** | **0.671** | **0.606** | 42.5% | **0.229** |
| Bangladesh | **Naive** | **1.849** | **1.389** | **12.4%** | **0.526** |
| Bangladesh | Seasonal Naive | 2.975 | 2.471 | 21.5% | 0.936 |
| Bangladesh | ETS | 1.849 | 1.389 | 12.4% | 0.526 |
| Bangladesh | ARIMA | 3.323 | 2.700 | 23.2% | 1.022 |

Full training and validation metrics: [accuracy_training_validation_full.csv](Result/accuracy_training_validation_full.csv)

![United States: actual, fitted and forecast values (ARIMA)](Plot/14_us_arima_actual_fitted_forecast.png)

## Key findings

- **ARIMA was best for the United States.** Its validation RMSE of 0.67 was 77% lower than the naive baseline (2.95) and 25% lower than ETS (0.90). ARIMA residuals passed the Ljung-Box test (p = 0.70), while ETS residuals did not (p < 0.001).
- **The simplest model was best for Bangladesh.** The naive forecast (RMSE 1.85) beat ARIMA (RMSE 3.32), even though ARIMA fit the training data better. A better in-sample fit did not mean better forecasts.
- **ETS added nothing over Naive for Bangladesh.** Both had practically identical validation errors, so the simpler model was kept.
- **Seasonality was too weak to forecast with.** Seasonal Naive was among the two weakest models in both countries.
- **Bangladesh runs at a much higher level.** Average food inflation was 7.06% vs 2.57% in the U.S., with similar overall variability (SD 2.83 vs 2.89). Bangladesh never had deflation; the U.S. fell as low as -2.86%.
- **24-month forecast (July 2025 to June 2027):** U.S. food inflation is projected to ease from about 2.8% to around 2.0 to 2.2%. The naive forecast for Bangladesh holds at 7.39%, the last observed value. Prediction intervals widen a lot over the horizon, so later months are uncertain. See [us_24_month_forecast.csv](Result/us_24_month_forecast.csv) and [bangladesh_24_month_forecast.csv](Result/bangladesh_24_month_forecast.csv).

<p float="left">
  <img src="Plot/16_us_final_forecast.png" width="48%" alt="Final 24-month forecast, United States (ARIMA)"/>
  <img src="Plot/17_bd_final_forecast.png" width="48%" alt="Final 24-month forecast, Bangladesh (Naive)"/>
</p>

## Limitations and next steps

- Univariate models only. Drivers such as exchange rates, energy prices, or policy rates could improve the forecasts.
- Shocks such as the 2008 financial crisis and COVID-19 were not modeled explicitly. Intervention analysis or regime-switching models are a natural next step.
- A single 24-month holdout. Rolling-origin cross-validation would give a more stable comparison.

## Tools

R, RStudio, forecast, tseries, dplyr, tidyr, zoo, lubridate, ggplot2, gridExtra, flextable, readr

## Repository structure

```
├── Code/
│   └── Inflation_Project_01.R          # full analysis: preparation, EDA, tests, models, forecasts
├── Plot/                               # 18 charts produced by the script
├── Report/
│   └── DSCI_725_INFLATION_Project.pdf  # full written report
└── Result/                             # 12 result tables (CSV) produced by the script
```

Full report: [DSCI_725_INFLATION_Project.pdf](Report/DSCI_725_INFLATION_Project.pdf)

## How to run

1. Install [R](https://cran.r-project.org/) and [RStudio](https://posit.co/download/rstudio-desktop/).
2. Download the CSV from [Kaggle](https://www.kaggle.com/datasets/umitka/food-price-inflation).
3. Open [Code/Inflation_Project_01.R](Code/Inflation_Project_01.R) and, in section 3.1, set `file_path` to where you saved the CSV.
4. Run the script. Missing packages install automatically. Result tables and plots are saved to the working directory.

## Author

**Azharul Islam**, MBA in Business Analytics candidate (December 2026), University of South Dakota.
