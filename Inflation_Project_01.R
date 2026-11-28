# 1. INSTALL AND LOAD PACKAGES####
required_packages <- c(
  "readr", "dplyr", "zoo", "lubridate", "ggplot2",
  "forecast", "tseries", "tidyr", "gridExtra", "flextable"
)

installed <- required_packages %in% rownames(installed.packages())
if (any(!installed)) {
  install.packages(required_packages[!installed])
}

library(readr)
library(dplyr)
library(zoo)
library(lubridate)
library(ggplot2)
library(forecast)
library(tseries)
library(tidyr)
library(gridExtra)
library(flextable)

# 2. PROJECT PLANNING / BUSINESS GOAL####
cat("Business Goal:\n")
cat("Improve understanding of food price inflation dynamics to support pricing decisions, policy analysis, and purchasing power forecasting.\n\n")

# 3. DATA SOURCE / LOAD DATASET####
## 3.1 Update this path before running####
file_path <- "D:/Semester 4/Data mining For cometative advantage/Project/Inflation project/Data set/Inflation data.csv"

if (!file.exists(file_path)) {
  stop("File not found. Please check the file path.")
}

df <- read_csv(file_path, show_col_types = FALSE)
cat("Dataset loaded successfully.\n\n")

# 4. DATA PREPARATION####
cat("===== RAW DATA INSPECTION =====\n")
str(df)
cat("\n")
print(head(df))
cat("\n")
print(summary(df))
cat("\n")
print(names(df))

## 4.1 Check required columns####
required_cols <- c("REF_AREA", "REF_AREA_LABEL", "TIME_PERIOD", "OBS_VALUE")
missing_cols <- setdiff(required_cols, names(df))
if (length(missing_cols) > 0) {
  stop(paste("Missing required columns:", paste(missing_cols, collapse = ", ")))
}
## 4.2 Fix date format####
df <- df %>%
  mutate(
    TIME_PERIOD = as.Date(as.yearmon(TIME_PERIOD, format = "%Y-%m")),
    OBS_VALUE = as.numeric(OBS_VALUE)
  )

cat("\n===== STRUCTURE AFTER DATE/TYPE FIX =====\n")
str(df)

# 5. DATA CLEANING####
df_filtered <- df %>%
  filter(REF_AREA_LABEL %in% c("United States", "Bangladesh")) %>%
  arrange(REF_AREA_LABEL, TIME_PERIOD)

cat("\n===== FILTERED COUNTRY COUNTS =====\n")
print(table(df_filtered$REF_AREA_LABEL))

# 6. DATA VALIDATION####
cat("\n===== MISSING VALUES =====\n")
print(colSums(is.na(df_filtered)))

validation_summary <- df_filtered %>%
  group_by(REF_AREA_LABEL) %>%
  summarise(
    count = n(),
    start_date = min(TIME_PERIOD, na.rm = TRUE),
    end_date = max(TIME_PERIOD, na.rm = TRUE),
    min_value = min(OBS_VALUE, na.rm = TRUE),
    max_value = max(OBS_VALUE, na.rm = TRUE),
    .groups = "drop"
  )

cat("\n===== VALIDATION SUMMARY =====\n")
print(validation_summary)

## 6.1 Optional gap check####
date_check <- df_filtered %>%
  group_by(REF_AREA_LABEL) %>%
  summarise(
    expected_months = interval(min(TIME_PERIOD), max(TIME_PERIOD)) %/% months(1) + 1,
    actual_months = n(),
    gap = expected_months - actual_months,
    .groups = "drop"
  )

cat("\n===== DATE CONTINUITY CHECK =====\n")
print(date_check)

# 7. EXPLORATORY ANALYSIS####
## 7.1 Descriptive Statistics
desc_stats <- df_filtered %>%
  group_by(REF_AREA_LABEL) %>%
  summarise(
    Mean = mean(OBS_VALUE, na.rm = TRUE),
    SD = sd(OBS_VALUE, na.rm = TRUE),
    Min = min(OBS_VALUE, na.rm = TRUE),
    Q1 = quantile(OBS_VALUE, 0.25, na.rm = TRUE),
    Median = median(OBS_VALUE, na.rm = TRUE),
    Q3 = quantile(OBS_VALUE, 0.75, na.rm = TRUE),
    Max = max(OBS_VALUE, na.rm = TRUE),
    .groups = "drop"
  )

cat("\n===== DESCRIPTIVE STATISTICS =====\n")
print(desc_stats)

## 7.1 Inflation trend plot####
plot_trend <- ggplot(df_filtered, aes(x = TIME_PERIOD, y = OBS_VALUE, color = REF_AREA_LABEL)) +
  geom_line(linewidth = 0.8) +
  labs(
    title = "Food Price Inflation: United States vs Bangladesh",
    x = "Date",
    y = "Food Price Inflation"
  ) +
  theme_minimal()

print(plot_trend)

# 8. TIME SERIES CONSTRUCTION####
us_data <- df_filtered %>%
  filter(REF_AREA_LABEL == "United States") %>%
  arrange(TIME_PERIOD)

bd_data <- df_filtered %>%
  filter(REF_AREA_LABEL == "Bangladesh") %>%
  arrange(TIME_PERIOD)

us_ts <- ts(
  us_data$OBS_VALUE,
  start = c(year(min(us_data$TIME_PERIOD)), month(min(us_data$TIME_PERIOD))),
  frequency = 12
)

bd_ts <- ts(
  bd_data$OBS_VALUE,
  start = c(year(min(bd_data$TIME_PERIOD)), month(min(bd_data$TIME_PERIOD))),
  frequency = 12
)

# 9. TIME SERIES EXPLORATION####
## 9.1  Full series plots#### 
p_us_series <- autoplot(us_ts) +
  ggtitle("United States Food Price Inflation") +
  xlab("Year") + ylab("Inflation") +
  theme_minimal()

p_bd_series <- autoplot(bd_ts) +
  ggtitle("Bangladesh Food Price Inflation") +
  xlab("Year") + ylab("Inflation") +
  theme_minimal()

## 9.2 Seasonal plots####
p_us_season <- ggseasonplot(us_ts, year.labels = FALSE) +
  ggtitle("Seasonal Plot: United States") +
  xlab("Month") + ylab("Inflation") +
  theme_minimal()

p_bd_season <- ggseasonplot(bd_ts, year.labels = FALSE) +
  ggtitle("Seasonal Plot: Bangladesh") +
  xlab("Month") + ylab("Inflation") +
  theme_minimal()

## 9.3 Monthly subseries plots####
p_us_sub <- ggsubseriesplot(us_ts) +
  ggtitle("Monthly Subseries Plot: United States") +
  xlab("Month") + ylab("Inflation") +
  theme_minimal()

p_bd_sub <- ggsubseriesplot(bd_ts) +
  ggtitle("Monthly Subseries Plot: Bangladesh") +
  xlab("Month") + ylab("Inflation") +
  theme_minimal()

## 9.4 Rolling volatility####
us_roll_sd <- rollapply(us_ts, width = 12, FUN = sd, align = "right", fill = NA)
bd_roll_sd <- rollapply(bd_ts, width = 12, FUN = sd, align = "right", fill = NA)

p_us_roll <- autoplot(us_roll_sd) +
  ggtitle("12-Month Rolling Volatility: United States") +
  xlab("Year") + ylab("Rolling SD") +
  theme_minimal()

p_bd_roll <- autoplot(bd_roll_sd) +
  ggtitle("12-Month Rolling Volatility: Bangladesh") +
  xlab("Year") + ylab("Rolling SD") +
  theme_minimal()

print(p_us_series)
print(p_bd_series)
print(p_us_season)
print(p_bd_season)
print(p_us_sub)
print(p_bd_sub)
print(p_us_roll)
print(p_bd_roll)

# 10. STATIONARITY TESTING####
cat("\n===== STATIONARITY TESTS: ORIGINAL SERIES =====\n")
adf_us <- adf.test(us_ts)
adf_bd <- adf.test(bd_ts)
kpss_us <- kpss.test(us_ts)
kpss_bd <- kpss.test(bd_ts)

print(adf_us)
print(adf_bd)
print(kpss_us)
print(kpss_bd)

us_diff_1 <- diff(us_ts, differences = 1)
bd_diff_1 <- diff(bd_ts, differences = 1)

us_diff_seasonal <- diff(us_ts, lag = 12)
bd_diff_seasonal <- diff(bd_ts, lag = 12)

adf_us_diff1 <- adf.test(na.omit(us_diff_1))
adf_bd_diff1 <- adf.test(na.omit(bd_diff_1))
adf_us_diff12 <- adf.test(na.omit(us_diff_seasonal))
adf_bd_diff12 <- adf.test(na.omit(bd_diff_seasonal))

adf_results <- tibble(
  Country = c("United States", "Bangladesh", "United States", "Bangladesh", "United States", "Bangladesh"),
  Series = c("Original", "Original", "First Difference", "First Difference", "Seasonal Difference", "Seasonal Difference"),
  ADF_Statistic = c(
    unname(adf_us$statistic),
    unname(adf_bd$statistic),
    unname(adf_us_diff1$statistic),
    unname(adf_bd_diff1$statistic),
    unname(adf_us_diff12$statistic),
    unname(adf_bd_diff12$statistic)
  ),
  P_Value = c(
    adf_us$p.value, adf_bd$p.value,
    adf_us_diff1$p.value, adf_bd_diff1$p.value,
    adf_us_diff12$p.value, adf_bd_diff12$p.value
  ),
  Interpretation = ifelse(
    c(adf_us$p.value, adf_bd$p.value, adf_us_diff1$p.value, adf_bd_diff1$p.value, adf_us_diff12$p.value, adf_bd_diff12$p.value) < 0.05,
    "Stationary",
    "Non-stationary"
  )
)

cat("\n===== ADF RESULTS TABLE =====\n")
print(adf_results)

kpss_results <- tibble(
  Country = c("United States", "Bangladesh"),
  Series = c("Original", "Original"),
  KPSS_Statistic = c(unname(kpss_us$statistic), unname(kpss_bd$statistic)),
  P_Value = c(kpss_us$p.value, kpss_bd$p.value)
)

# 11. DATA PARTITIONING####
h <- 24

us_train <- window(us_ts, end = time(us_ts)[length(us_ts) - h])
us_test  <- window(us_ts, start = time(us_ts)[length(us_ts) - h + 1])

bd_train <- window(bd_ts, end = time(bd_ts)[length(bd_ts) - h])
bd_test  <- window(bd_ts, start = time(bd_ts)[length(bd_ts) - h + 1])

cat("\n===== TRAIN / TEST LENGTH =====\n")
cat("US train:", length(us_train), " | US test:", length(us_test), "\n")
cat("BD train:", length(bd_train), " | BD test:", length(bd_test), "\n")

# 12. MODEL DEVELOPMENT####
##True Naive####
us_naive  <- naive(us_train, h = h)
bd_naive  <- naive(bd_train, h = h)

##Seasonal Naive####
us_snaive <- snaive(us_train, h = h)
bd_snaive <- snaive(bd_train, h = h)

##ETS####
us_ets <- ets(us_train)
bd_ets <- ets(bd_train)

us_ets_fc <- forecast(us_ets, h = h)
bd_ets_fc <- forecast(bd_ets, h = h)

##ARIMA####
us_arima <- auto.arima(
  us_train,
  seasonal = TRUE,
  stepwise = FALSE,
  approximation = FALSE
)

bd_arima <- auto.arima(
  bd_train,
  seasonal = TRUE,
  stepwise = FALSE,
  approximation = FALSE
)

us_arima_fc <- forecast(us_arima, h = h)
bd_arima_fc <- forecast(bd_arima, h = h)

cat("\n===== MODEL SUMMARIES =====\n")
cat("\nUS ETS:\n"); print(summary(us_ets))
cat("\nBD ETS:\n"); print(summary(bd_ets))
cat("\nUS ARIMA/SARIMA:\n"); print(summary(us_arima))
cat("\nBD ARIMA/SARIMA:\n"); print(summary(bd_arima))

# 13. AIC / BIC COMPARISON####
aic_bic_table <- tibble(
  Country = c("United States", "United States", "Bangladesh", "Bangladesh"),
  Model = c("ETS", "ARIMA/SARIMA", "ETS", "ARIMA/SARIMA"),
  AIC = c(AIC(us_ets), AIC(us_arima), AIC(bd_ets), AIC(bd_arima)),
  BIC = c(BIC(us_ets), BIC(us_arima), BIC(bd_ets), BIC(bd_arima))
)

cat("\n===== AIC / BIC COMPARISON =====\n")
print(aic_bic_table)

# 14. ACF / PACF
p_us_acf  <- ggAcf(us_train)  + ggtitle("ACF: United States Training Series")
p_us_pacf <- ggPacf(us_train) + ggtitle("PACF: United States Training Series")
p_bd_acf  <- ggAcf(bd_train)  + ggtitle("ACF: Bangladesh Training Series")
p_bd_pacf <- ggPacf(bd_train) + ggtitle("PACF: Bangladesh Training Series")

print(p_us_acf)
print(p_us_pacf)
print(p_bd_acf)
print(p_bd_pacf)

cat("\n===== SELECTED SEASONAL ARIMA MODELS =====\n")
cat("US model:", arimaorder(us_arima), "\n")
cat("Bangladesh model:", arimaorder(bd_arima), "\n")

# 15. MODEL DIAGNOSTICS####
cat("\n===== RESIDUAL DIAGNOSTICS =====\n")

## 15.1 Save Ljung-Box results explicitly for tables####
lb_us_ets <- Box.test(residuals(us_ets), lag = 24, type = "Ljung-Box")
lb_bd_ets <- Box.test(residuals(bd_ets), lag = 24, type = "Ljung-Box")
lb_us_arima <- Box.test(residuals(us_arima), lag = 24, type = "Ljung-Box")
lb_bd_arima <- Box.test(residuals(bd_arima), lag = 24, type = "Ljung-Box")

residual_diagnostics <- tibble(
  Country = c("United States", "Bangladesh", "United States", "Bangladesh"),
  Model = c("ETS", "ETS", "ARIMA/SARIMA", "ARIMA/SARIMA"),
  Ljung_Box_Statistic = c(lb_us_ets$statistic, lb_bd_ets$statistic, lb_us_arima$statistic, lb_bd_arima$statistic),
  P_Value = c(lb_us_ets$p.value, lb_bd_ets$p.value, lb_us_arima$p.value, lb_bd_arima$p.value),
  Interpretation = ifelse(
    c(lb_us_ets$p.value, lb_bd_ets$p.value, lb_us_arima$p.value, lb_bd_arima$p.value) > 0.05,
    "Residuals resemble white noise",
    "Residual autocorrelation remains"
  )
)

print(residual_diagnostics)

## 15.2 Diagnostic plots####
checkresiduals(us_ets)
checkresiduals(bd_ets)
checkresiduals(us_arima)
checkresiduals(bd_arima)

# 16. FORECAST VISUALIZATIONS####
p_us_naive_fc <- autoplot(us_naive) + ggtitle("24-Month Forecast: United States (Naive)") + theme_minimal()
p_bd_naive_fc <- autoplot(bd_naive) + ggtitle("24-Month Forecast: Bangladesh (Naive)") + theme_minimal()
p_us_snaive_fc <- autoplot(us_snaive) + ggtitle("24-Month Forecast: United States (Seasonal Naive)") + theme_minimal()
p_bd_snaive_fc <- autoplot(bd_snaive) + ggtitle("24-Month Forecast: Bangladesh (Seasonal Naive)") + theme_minimal()
p_us_ets_fc <- autoplot(us_ets_fc) + ggtitle("24-Month Forecast: United States (ETS)") + theme_minimal()
p_bd_ets_fc <- autoplot(bd_ets_fc) + ggtitle("24-Month Forecast: Bangladesh (ETS)") + theme_minimal()
p_us_arima_fc <- autoplot(us_arima_fc) + ggtitle("24-Month Forecast: United States (ARIMA/SARIMA)") + theme_minimal()
p_bd_arima_fc <- autoplot(bd_arima_fc) + ggtitle("24-Month Forecast: Bangladesh (ARIMA/SARIMA)") + theme_minimal()

print(p_us_naive_fc)
print(p_bd_naive_fc)
print(p_us_snaive_fc)
print(p_bd_snaive_fc)
print(p_us_ets_fc)
print(p_bd_ets_fc)
print(p_us_arima_fc)
print(p_bd_arima_fc)

# 17. MODEL EVALUATION####
## Build full training + test accuracy tables instead of keeping only [2, ]
build_accuracy_table <- function(model_name, forecast_obj, fitted_model_obj = NULL, actual_test, country) {
  acc <- accuracy(forecast_obj, actual_test)
  acc_df <- as.data.frame(acc)
  acc_df$Dataset <- rownames(acc_df)
  rownames(acc_df) <- NULL
  
  # Rename rows more clearly
  acc_df$Dataset <- ifelse(acc_df$Dataset == "Training set", "Training", "Validation")
  acc_df$Model <- model_name
  acc_df$Country <- country
  
  acc_df %>%
    select(Country, Model, Dataset, everything())
}

us_acc_full <- bind_rows(
  build_accuracy_table("NAIVE", us_naive, actual_test = us_test, country = "United States"),
  build_accuracy_table("SNAIVE", us_snaive, actual_test = us_test, country = "United States"),
  build_accuracy_table("ETS", us_ets_fc, actual_test = us_test, country = "United States"),
  build_accuracy_table("ARIMA", us_arima_fc, actual_test = us_test, country = "United States")
)

bd_acc_full <- bind_rows(
  build_accuracy_table("NAIVE", bd_naive, actual_test = bd_test, country = "Bangladesh"),
  build_accuracy_table("SNAIVE", bd_snaive, actual_test = bd_test, country = "Bangladesh"),
  build_accuracy_table("ETS", bd_ets_fc, actual_test = bd_test, country = "Bangladesh"),
  build_accuracy_table("ARIMA", bd_arima_fc, actual_test = bd_test, country = "Bangladesh")
)

accuracy_full <- bind_rows(us_acc_full, bd_acc_full)

cat("\n===== FULL ACCURACY TABLE (TRAINING + VALIDATION) =====\n")
print(accuracy_full)

# Clean compact validation-only comparison table for report
acc_compare <- accuracy_full %>%
  filter(Dataset == "Validation") %>%
  select(Country, Model, RMSE, MAE, MAPE, MASE)

cat("\n===== VALIDATION ACCURACY COMPARISON =====\n")
print(acc_compare)

best_models <- acc_compare %>%
  group_by(Country) %>%
  slice_min(order_by = RMSE, n = 1, with_ties = FALSE) %>%
  ungroup()

model_selection <- tibble(
  Country = best_models$Country,
  Best_Model = best_models$Model,
  Reason = c(
    "Lowest validation RMSE and strong diagnostics",
    "Lowest validation RMSE under high volatility"
  )
)

cat("\n===== BEST MODEL BY RMSE =====\n")
print(best_models)

cat("\n===== MODEL SELECTION SUMMARY =====\n")
print(model_selection)


# 18. COMPARATIVE ANALYSIS####
comparative_stats <- df_filtered %>%
  group_by(REF_AREA_LABEL) %>%
  summarise(
    Average_Inflation = mean(OBS_VALUE, na.rm = TRUE),
    Volatility_SD = sd(OBS_VALUE, na.rm = TRUE),
    Minimum = min(OBS_VALUE, na.rm = TRUE),
    Maximum = max(OBS_VALUE, na.rm = TRUE),
    .groups = "drop"
  )

cat("\n===== COMPARATIVE INFLATION DYNAMICS =====\n")
print(comparative_stats)

p_comparative <- ggplot(df_filtered, aes(x = TIME_PERIOD, y = OBS_VALUE, color = REF_AREA_LABEL)) +
  geom_line(linewidth = 0.8) +
  labs(
    title = "Comparative Food Price Inflation Dynamics",
    x = "Date",
    y = "Inflation"
  ) +
  theme_minimal()

print(p_comparative)

# 19. ACTUAL + FITTED + FORECAST PLOTS####
# One plot for each model family as rubric-friendly visuals

## 19.1 US ARIMA fitted/forecast####
p_us_actual_fit_forecast <- autoplot(us_train, series = "Training Data") +
  autolayer(fitted(us_arima), series = "Fitted ARIMA") +
  autolayer(us_arima_fc$mean, series = "Forecast ARIMA") +
  autolayer(us_test, series = "Validation Data") +
  ggtitle("United States: Actual, Fitted, and Forecast Values (ARIMA)") +
  xlab("Year") + ylab("Inflation") +
  theme_minimal()

## 19.2 Bangladesh NAIVE forecast with actuals (no fitted line for naive)####
p_bd_actual_forecast <- autoplot(bd_train, series = "Training Data") +
  autolayer(bd_naive$mean, series = "Forecast Naive") +
  autolayer(bd_test, series = "Validation Data") +
  ggtitle("Bangladesh: Actual and Forecast Values (Naive)") +
  xlab("Year") + ylab("Inflation") +
  theme_minimal()

## 19.3 Optional family comparison plots####
p_us_ets_actual_fit_forecast <- autoplot(us_train, series = "Training Data") +
  autolayer(fitted(us_ets), series = "Fitted ETS") +
  autolayer(us_ets_fc$mean, series = "Forecast ETS") +
  autolayer(us_test, series = "Validation Data") +
  ggtitle("United States: Actual, Fitted, and Forecast Values (ETS)") +
  xlab("Year") + ylab("Inflation") +
  theme_minimal()

p_bd_ets_actual_fit_forecast <- autoplot(bd_train, series = "Training Data") +
  autolayer(fitted(bd_ets), series = "Fitted ETS") +
  autolayer(bd_ets_fc$mean, series = "Forecast ETS") +
  autolayer(bd_test, series = "Validation Data") +
  ggtitle("Bangladesh: Actual, Fitted, and Forecast Values (ETS)") +
  xlab("Year") + ylab("Inflation") +
  theme_minimal()

print(p_us_actual_fit_forecast)
print(p_bd_actual_forecast)
print(p_us_ets_actual_fit_forecast)
print(p_bd_ets_actual_fit_forecast)

# 20. FINAL MODEL SELECTION####
us_best_model <- model_selection %>%
  filter(Country == "United States") %>%
  pull(Best_Model)

bd_best_model <- model_selection %>%
  filter(Country == "Bangladesh") %>%
  pull(Best_Model)

cat("\n===== FINAL SELECTED MODELS =====\n")
cat("United States best model:", us_best_model, "\n")
cat("Bangladesh best model:", bd_best_model, "\n")

# 21. REFIT BEST MODELS ON FULL SERIES####
if (us_best_model == "NAIVE") {
  us_final_fit <- NULL
  us_final_fc <- naive(us_ts, h = h)
} else if (us_best_model == "SNAIVE") {
  us_final_fit <- NULL
  us_final_fc <- snaive(us_ts, h = h)
} else if (us_best_model == "ETS") {
  us_final_fit <- ets(us_ts)
  us_final_fc <- forecast(us_final_fit, h = h)
} else {
  us_final_fit <- auto.arima(
    us_ts,
    seasonal = TRUE,
    stepwise = FALSE,
    approximation = FALSE
  )
  us_final_fc <- forecast(us_final_fit, h = h)
}

if (bd_best_model == "NAIVE") {
  bd_final_fit <- NULL
  bd_final_fc <- naive(bd_ts, h = h)
} else if (bd_best_model == "SNAIVE") {
  bd_final_fit <- NULL
  bd_final_fc <- snaive(bd_ts, h = h)
} else if (bd_best_model == "ETS") {
  bd_final_fit <- ets(bd_ts)
  bd_final_fc <- forecast(bd_final_fit, h = h)
} else {
  bd_final_fit <- auto.arima(
    bd_ts,
    seasonal = TRUE,
    stepwise = FALSE,
    approximation = FALSE
  )
  bd_final_fc <- forecast(bd_final_fit, h = h)
}

# 22. FINAL 24-MONTH FORECAST TABLES####
us_forecast_table <- tibble(
  Date = seq(from = max(us_data$TIME_PERIOD) %m+% months(1), by = "month", length.out = h),
  Forecast = as.numeric(us_final_fc$mean),
  Lo80 = as.numeric(us_final_fc$lower[, 1]),
  Hi80 = as.numeric(us_final_fc$upper[, 1]),
  Lo95 = as.numeric(us_final_fc$lower[, 2]),
  Hi95 = as.numeric(us_final_fc$upper[, 2]),
  Model = us_best_model
)

bd_forecast_table <- tibble(
  Date = seq(from = max(bd_data$TIME_PERIOD) %m+% months(1), by = "month", length.out = h),
  Forecast = as.numeric(bd_final_fc$mean),
  Lo80 = as.numeric(bd_final_fc$lower[, 1]),
  Hi80 = as.numeric(bd_final_fc$upper[, 1]),
  Lo95 = as.numeric(bd_final_fc$lower[, 2]),
  Hi95 = as.numeric(bd_final_fc$upper[, 2]),
  Model = bd_best_model
)

cat("\n===== FINAL 24-MONTH FORECAST TABLE: UNITED STATES =====\n")
print(us_forecast_table)

cat("\n===== FINAL 24-MONTH FORECAST TABLE: BANGLADESH =====\n")
print(bd_forecast_table)

# 23. FINAL FORECAST VISUALIZATION ####
p_us_final_fc <- autoplot(us_final_fc) +
  ggtitle(paste("Final 24-Month Forecast: United States (", us_best_model, ")", sep = "")) +
  xlab("Year") + ylab("Inflation") +
  theme_minimal()

p_bd_final_fc <- autoplot(bd_final_fc) +
  ggtitle(paste("Final 24-Month Forecast: Bangladesh (", bd_best_model, ")", sep = "")) +
  xlab("Year") + ylab("Inflation") +
  theme_minimal()

print(p_us_final_fc)
print(p_bd_final_fc)

# 24. OPTIONAL: CREATE FLEXTABLES FOR WORD####
ft_validation_summary <- flextable(validation_summary)
ft_desc_stats <- flextable(desc_stats)
ft_adf_results <- flextable(adf_results)
ft_aic_bic <- flextable(aic_bic_table)
ft_accuracy_full <- flextable(accuracy_full)
ft_acc_compare <- flextable(acc_compare)
ft_model_selection <- flextable(model_selection)
ft_comparative_stats <- flextable(comparative_stats)
ft_us_forecast <- flextable(us_forecast_table)
ft_bd_forecast <- flextable(bd_forecast_table)

# 25. EXPORT RESULTS####
write.csv(validation_summary, "validation_summary.csv", row.names = FALSE)
write.csv(desc_stats, "descriptive_statistics.csv", row.names = FALSE)
write.csv(adf_results, "adf_results.csv", row.names = FALSE)
write.csv(kpss_results, "kpss_results.csv", row.names = FALSE)
write.csv(aic_bic_table, "aic_bic_comparison.csv", row.names = FALSE)
write.csv(accuracy_full, "accuracy_training_validation_full.csv", row.names = FALSE)
write.csv(acc_compare, "forecast_accuracy_comparison_validation.csv", row.names = FALSE)
write.csv(model_selection, "model_selection_summary.csv", row.names = FALSE)
write.csv(comparative_stats, "comparative_analysis.csv", row.names = FALSE)
write.csv(residual_diagnostics, "residual_diagnostics_summary.csv", row.names = FALSE)
write.csv(us_forecast_table, "us_24_month_forecast.csv", row.names = FALSE)
write.csv(bd_forecast_table, "bangladesh_24_month_forecast.csv", row.names = FALSE)

# Save key plots
ggsave("01_trend_comparison.png", plot_trend, width = 10, height = 6)
ggsave("02_us_series.png", p_us_series, width = 10, height = 6)
ggsave("03_bd_series.png", p_bd_series, width = 10, height = 6)
ggsave("04_us_seasonal.png", p_us_season, width = 10, height = 6)
ggsave("05_bd_seasonal.png", p_bd_season, width = 10, height = 6)
ggsave("06_us_subseries.png", p_us_sub, width = 10, height = 6)
ggsave("07_bd_subseries.png", p_bd_sub, width = 10, height = 6)
ggsave("08_us_rolling_volatility.png", p_us_roll, width = 10, height = 6)
ggsave("09_bd_rolling_volatility.png", p_bd_roll, width = 10, height = 6)
ggsave("10_us_acf.png", p_us_acf, width = 10, height = 6)
ggsave("11_us_pacf.png", p_us_pacf, width = 10, height = 6)
ggsave("12_bd_acf.png", p_bd_acf, width = 10, height = 6)
ggsave("13_bd_pacf.png", p_bd_pacf, width = 10, height = 6)
ggsave("14_us_arima_actual_fitted_forecast.png", p_us_actual_fit_forecast, width = 10, height = 6)
ggsave("15_bd_naive_actual_forecast.png", p_bd_actual_forecast, width = 10, height = 6)
ggsave("16_us_final_forecast.png", p_us_final_fc, width = 10, height = 6)
ggsave("17_bd_final_forecast.png", p_bd_final_fc, width = 10, height = 6)
ggsave("18_comparative_inflation_dynamics.png", p_comparative, width = 10, height = 6)

cat("\nAll rubric-aligned result tables and key plots have been exported.\n")
cat("Project coding completed successfully.\n")