# ============================================================
# WEEK 5 PROJECT: CONNECTICUT RIVER PREDICTIVE ANALYTICS
# Student: Kenneth Vaughan
# Course: ESCI 620 - Big Data and Environmental Science
#
# Research Question:
# How have E. coli concentrations in monitored locations
# throughout the Connecticut River watershed changed from
# 2019 through 2023, and to what extent are these changes
# associated with precipitation and streamflow?
#
# Model: Multiple Linear Regression
# Response Variable: Log10 E. coli concentration
# Predictors:
#   1. Approximate two-day precipitation total (inches)
#   2. Daily mean streamflow (thousands of cubic feet/second)
# ============================================================


# ============================================================
# 1. LOAD REQUIRED PACKAGES
# ============================================================

library(tidyverse)
library(lubridate)


# ============================================================
# 2. IMPORT AND CLEAN E. COLI DATA
# ============================================================

ecoli_raw <- read_csv(
  "C:/Users/Kennie/Desktop/Big Data in Enviremental/projects/Is it Clean Connecticut River.csv",
  col_names = FALSE,
  show_col_types = FALSE
)

# Identify the starting column for each of the 12 monitoring
# location groups. Each group contains five data columns.
location_starts <- seq(1, 67, by = 6)

# Combine all monitoring locations into one dataset.
ecoli_clean <- map_dfr(location_starts, function(start_col) {
  
  group <- ecoli_raw %>%
    select(all_of(start_col:(start_col + 4))) %>%
    slice(-1)
  
  tibble(
    City_town = as.character(group[[1]]),
    Date = as.Date(substr(as.character(group[[2]]), 1, 10)),
    Weather = as.character(group[[3]]),
    Status = as.character(group[[4]]),
    CFU_100mL = readr::parse_number(as.character(group[[5]]))
  )
  
}) %>%
  mutate(
    City_town = str_squish(City_town),
    Weather = str_to_lower(str_squish(Weather)),
    Status = str_squish(Status),
    City_town = str_replace(
      City_town,
      regex("^Rockey Hill", ignore_case = TRUE),
      "Rocky Hill"
    )
  ) %>%
  filter(
    !is.na(City_town),
    !is.na(Date),
    !is.na(CFU_100mL),
    City_town != ""
  ) %>%
  arrange(Date, City_town)

# Review cleaned E. coli observations.
cat("Cleaned E. coli dataset dimensions:\n")
print(dim(ecoli_clean))

cat("\nMonitoring locations:\n")
print(unique(ecoli_clean$City_town))

cat("\nE. coli concentration summary:\n")
print(summary(ecoli_clean$CFU_100mL))


# Restrict observations to the 2019-2023 study period.
ecoli_project <- ecoli_clean %>%
  filter(
    Date >= as.Date("2019-01-01"),
    Date <= as.Date("2023-12-31")
  )


# ============================================================
# 3. IMPORT AND CLEAN PRECIPITATION DATA
# ============================================================

precip_raw <- read_csv(
  "C:/Users/Kennie/Desktop/Big Data in Enviremental/projects/CONNECTICUT_RIVER_PRECIPITATION_CLEANED_2026.csv",
  show_col_types = FALSE
)

# Retain the date and daily precipitation measurements.
# Precipitation is measured in inches.
precip_clean <- precip_raw %>%
  select(DATE, PRCP) %>%
  mutate(
    Date = as.Date(DATE),
    Precipitation = as.numeric(PRCP)
  ) %>%
  select(Date, Precipitation) %>%
  filter(!is.na(Date)) %>%
  arrange(Date)

cat("\nPrecipitation dataset dimensions:\n")
print(dim(precip_clean))

cat("\nPrecipitation summary:\n")
print(summary(precip_clean$Precipitation))


# ============================================================
# 4. IMPORT AND CLEAN STREAMFLOW DATA
# ============================================================

streamflow_raw <- read_csv(
  "C:/Users/Kennie/Desktop/Big Data in Enviremental/projects/STREAMFLOW_CLEANED_2026.csv",
  show_col_types = FALSE
)

# Retain date, daily mean discharge, and data qualifier.
# Streamflow is measured in cubic feet per second (ft^3/s).
streamflow_clean <- streamflow_raw %>%
  select(time, value, qualifier) %>%
  mutate(
    Date = as.Date(substr(time, 1, 10)),
    Streamflow = as.numeric(value)
  ) %>%
  select(Date, Streamflow, qualifier) %>%
  filter(
    !is.na(Date),
    !is.na(Streamflow)
  ) %>%
  arrange(Date)

cat("\nStreamflow dataset dimensions:\n")
print(dim(streamflow_clean))

cat("\nStreamflow summary:\n")
print(summary(streamflow_clean$Streamflow))


# ============================================================
# 5. CALCULATE APPROXIMATE TWO-DAY PRECIPITATION
# ============================================================

# Create a previous-day precipitation value for each date.
# The calculation combines precipitation from the sampling
# date and the preceding calendar day.
#
# This is an approximate two-day total, not an exact rolling
# 48-hour measurement.

precip_previous <- precip_clean %>%
  transmute(
    Date = Date + days(1),
    Previous_Day_Precipitation = Precipitation
  )

precip_48h <- precip_clean %>%
  left_join(precip_previous, by = "Date") %>%
  mutate(
    Precipitation_48h = Precipitation +
      Previous_Day_Precipitation
  )

cat("\nTwo-day precipitation summary:\n")
print(summary(precip_48h$Precipitation_48h))


# ============================================================
# 6. COMBINE DATASETS AND PREPARE MODELING VARIABLES
# ============================================================

# Match E. coli observations with precipitation and streamflow
# measurements using their corresponding calendar dates.

model_data <- ecoli_project %>%
  left_join(precip_48h, by = "Date") %>%
  left_join(streamflow_clean, by = "Date") %>%
  filter(
    !is.na(Precipitation_48h),
    !is.na(Streamflow)
  ) %>%
  mutate(
    Log_Ecoli = log10(CFU_100mL),
    Streamflow_1000 = Streamflow / 1000
  )

# The Status variable is not included as a predictor because
# it is derived from E. coli concentrations and could cause
# information leakage.

cat("\nE. coli observations during study period:\n")
print(dim(ecoli_project))

cat("\nFinal modeling dataset dimensions:\n")
print(dim(model_data))

cat("\nModeling dataset summary:\n")
print(summary(model_data))


# ============================================================
# 7. CREATE CHRONOLOGICAL TRAINING AND TESTING DATA
# ============================================================

# Arrange observations chronologically and use a cumulative
# observation count to identify an approximately 80/20 split.
#
# Keeping the testing period later than the training period
# provides a more realistic evaluation of future predictions.

daily_counts <- model_data %>%
  count(Date) %>%
  arrange(Date) %>%
  mutate(Cumulative = cumsum(n))

split_date <- daily_counts %>%
  filter(Cumulative >= nrow(model_data) * 0.80) %>%
  slice(1) %>%
  pull(Date)

train_data <- model_data %>%
  filter(Date <= split_date)

test_data <- model_data %>%
  filter(Date > split_date)

cat("\nChronological split date:\n")
print(split_date)

cat("\nTraining observations:\n")
print(nrow(train_data))

cat("\nTesting observations:\n")
print(nrow(test_data))


# ============================================================
# 8. BUILD MULTIPLE LINEAR REGRESSION MODEL
# ============================================================

# Model the relationship between log-transformed E. coli
# concentrations, approximate two-day precipitation, and
# daily mean streamflow.
#
# Monitoring location is excluded as a predictor because
# Northampton, MA, appears in the testing period but was not
# represented in the training data. The model therefore does
# not adjust for site-specific differences.

ecoli_model <- lm(
  Log_Ecoli ~ Precipitation_48h +
    Streamflow_1000,
  data = train_data
)

cat("\nMultiple linear regression model results:\n")
print(summary(ecoli_model))


# ============================================================
# 9. GENERATE E. COLI PREDICTIONS
# ============================================================

# Generate predictions for the chronologically held-out data.

predictions <- predict(
  ecoli_model,
  newdata = test_data
)

actual <- test_data$Log_Ecoli

cat("\nNumber of predictions generated:\n")
print(length(predictions))


# ============================================================
# 10. VALIDATE MODEL PERFORMANCE
# ============================================================

# Calculate prediction error using the held-out testing data.
# All three metrics are calculated on the log10 E. coli scale.

RMSE <- sqrt(mean((actual - predictions)^2))

MAE <- mean(abs(actual - predictions))

R_squared <- 1 -
  sum((actual - predictions)^2) /
  sum((actual - mean(actual))^2)

# Organize model validation metrics.
validation_results <- tibble(
  Metric = c("R-squared", "RMSE", "MAE"),
  Value = c(R_squared, RMSE, MAE)
)

cat("\nHeld-out testing performance:\n")
print(validation_results)


# ============================================================
# 11. REVIEW PREDICTION RESULTS
# ============================================================

# Compare observed and predicted log-transformed E. coli values.

prediction_results <- test_data %>%
  mutate(
    Predicted_Log_Ecoli = predictions,
    Prediction_Error = Log_Ecoli - Predicted_Log_Ecoli
  ) %>%
  select(
    City_town,
    Date,
    CFU_100mL,
    Log_Ecoli,
    Predicted_Log_Ecoli,
    Prediction_Error
  )

cat("\nFirst six prediction results:\n")
print(head(prediction_results))


# ============================================================
# 12. FINAL DATA AND MODEL CHECKS
# ============================================================

cat("\nFINAL MODEL VALIDATION SUMMARY\n")

cat(
  "Training observations:",
  nrow(train_data),
  "\n"
)

cat(
  "Testing observations:",
  nrow(test_data),
  "\n"
)

cat(
  "Predictions generated:",
  length(predictions),
  "\n"
)

cat(
  "Test R-squared:",
  round(R_squared, 3),
  "\n"
)

cat(
  "Test RMSE:",
  round(RMSE, 3),
  "\n"
)

cat(
  "Test MAE:",
  round(MAE, 3),
  "\n"
)

# Confirm that every testing observation received a prediction.
stopifnot(length(predictions) == nrow(test_data))

cat("\nAnalysis completed successfully.\n")

# ============================================================
# END OF WEEK 5 PREDICTIVE ANALYTICS PROJECT
# ============================================================

