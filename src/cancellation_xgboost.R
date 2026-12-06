# ============================================================
# STAT 628 - SHARED DATA IMPORT AND FEATURE ENGINEERING
# Used by the cancellation and taxi-time scripts
# ============================================================

library(tidyverse)
library(lubridate)
library(caret)
library(xgboost)
library(Matrix)
library(pROC)
library(PRROC)

# ------------------------------------------------------------
# 1. LOAD DATA
# ------------------------------------------------------------

# Update this path if your data.csv is stored elsewhere.
DATA_PATH <- "data/data.csv"

data <- readr::read_csv(DATA_PATH, show_col_types = FALSE)
names(data) <- tolower(names(data))

if ("reporting_airline" %in% names(data) &&
    !"airline" %in% names(data)) {
  data <- data %>% rename(airline = reporting_airline)
}

if ("dest" %in% names(data) &&
    !"destination" %in% names(data)) {
  data <- data %>% rename(destination = dest)
}

stopifnot(
  all(c("date", "airline", "origin", "destination", "cancelled") %in%
        names(data))
)

data <- data %>%
  mutate(
    date = as.Date(date),
    cancelled = as.integer(as.character(cancelled))
  )

# Keep the airlines and airports used in the project.
list_of_airports <- c(
  "ATL", "DFW", "ORD", "DEN", "LAX",
  "JFK", "MCO", "LAS", "MIA", "SFO"
)

data <- data %>%
  filter(
    airline %in% c("AA", "DL", "UA"),
    origin %in% list_of_airports,
    destination %in% list_of_airports
  )

# Convert HHMM scheduled times to minutes after midnight.
hhmm_to_minutes <- function(x) {
  x <- suppressWarnings(as.numeric(as.character(x)))
  hours <- x %/% 100
  minutes <- x %% 100
  ((hours * 60) + minutes) %% 1440
}

if ("scheduled_departure_time" %in% names(data)) {
  data$scheduled_departure_time_min <-
    hhmm_to_minutes(data$scheduled_departure_time)
}

if ("scheduled_arrival_time" %in% names(data)) {
  data$scheduled_arrival_time_min <-
    hhmm_to_minutes(data$scheduled_arrival_time)
}

# Calendar features.
data <- data %>%
  mutate(
    year = lubridate::year(date),
    month = lubridate::month(date),
    day = lubridate::day(date),
    weekday = factor(
      lubridate::wday(date, week_start = 1),
      levels = 1:7,
      labels = c(
        "Monday", "Tuesday", "Wednesday", "Thursday",
        "Friday", "Saturday", "Sunday"
      )
    )
  )

# Derive season if it is not already present.
if (!"season" %in% names(data)) {
  data <- data %>%
    mutate(
      season = case_when(
        month %in% c(12, 1, 2) ~ "Winter",
        month %in% c(3, 4, 5) ~ "Spring",
        month %in% c(6, 7, 8) ~ "Summer",
        TRUE ~ "Fall"
      )
    )
}

# Derive departure period if it is not already present.
if (!"departure_period" %in% names(data) &&
    "scheduled_departure_time_min" %in% names(data)) {
  data <- data %>%
    mutate(
      dep_hour = scheduled_departure_time_min %/% 60,
      departure_period = cut(
        dep_hour,
        breaks = c(-Inf, 6, 12, 18, Inf),
        labels = c(
          "Early Morning", "Morning", "Afternoon", "Evening"
        ),
        right = FALSE
      )
    )
}

# Holiday indicators: 0 = regular day, 1 = within five days,
# 2 = actual holiday; holiday_window = 1 for either holiday case.
if ("holiday" %in% names(data)) {
  holiday_text <- tolower(trimws(as.character(data$holiday)))
  holiday_dates <- unique(
    data$date[
      !is.na(data$date) &
        !is.na(holiday_text) &
        !holiday_text %in% c("no", "none", "0", "false", "")
    ]
  )

  data <- data %>%
    mutate(
      holiday = case_when(
        date %in% holiday_dates ~ 2L,
        vapply(
          date,
          function(d) {
            if (is.na(d) || length(holiday_dates) == 0) return(FALSE)
            any(abs(as.numeric(d - holiday_dates)) <= 5)
          },
          logical(1)
        ) ~ 1L,
        TRUE ~ 0L
      ),
      holiday_window = as.integer(holiday %in% c(1, 2))
    )
}

# Optional origin traffic proxy. This is a descriptive count based on
# the observed schedule in each airport/date/hour group.
if (all(c(
  "origin_hub", "scheduled_departure_time_min",
  "year", "month", "day"
) %in% names(data))) {
  data <- data %>%
    mutate(dep_hour = scheduled_departure_time_min %/% 60) %>%
    group_by(origin_hub, year, month, day, dep_hour) %>%
    mutate(hourly_origin_traffic = n()) %>%
    ungroup()
}

# Route feature.
data <- data %>%
  mutate(route = paste(origin, destination, sep = "-"))

cat("Rows after filtering:", nrow(data), "\n")
cat("Date range:", min(data$date, na.rm = TRUE), "to",
    max(data$date, na.rm = TRUE), "\n")


# ============================================================
# FLIGHT CANCELLATION PREDICTION - XGBOOST CLASSIFICATION
# ============================================================

set.seed(628)

# ------------------------------------------------------------
# 2. CHRONOLOGICAL TRAIN / VALIDATION SPLIT
# ------------------------------------------------------------

data <- data %>% arrange(date)

split_index <- floor(0.70 * nrow(data))
train_data <- data[seq_len(split_index), , drop = FALSE]
valid_data <- data[(split_index + 1):nrow(data), , drop = FALSE]

# Group routes with fewer than 30 training observations into Other.
route_counts <- train_data %>% count(route)
common_routes <- route_counts %>%
  filter(n >= 30) %>%
  pull(route) %>%
  as.character()

train_data <- train_data %>%
  mutate(
    route = if_else(route %in% common_routes, route, "Other")
  )

valid_data <- valid_data %>%
  mutate(
    route = if_else(route %in% common_routes, route, "Other")
  )

cat("\nTraining rows:", nrow(train_data),
    "| Validation rows:", nrow(valid_data), "\n")
cat("Training cancellation rate:",
    mean(train_data$cancelled, na.rm = TRUE), "\n")
cat("Validation cancellation rate:",
    mean(valid_data$cancelled, na.rm = TRUE), "\n")

# ------------------------------------------------------------
# 3. FEATURES AND COMPLETE CASES
# ------------------------------------------------------------

features <- c(
  "airline", "season", "holiday", "holiday_window",
  "departure_period", "origin_hub", "destination_hub",
  "year", "scheduled_departure_time_min",
  "scheduled_arrival_time_min", "route", "month", "day",
  "distance", "distance_group", "hourly_origin_traffic"
)

features <- intersect(features, names(data))
stopifnot(length(features) > 0)

train_clean <- train_data %>%
  select(cancelled, all_of(features)) %>%
  drop_na()

valid_clean <- valid_data %>%
  select(cancelled, all_of(features)) %>%
  drop_na()

y_train <- as.integer(train_clean$cancelled)
y_valid <- as.integer(valid_clean$cancelled)

stopifnot(
  all(y_train %in% c(0L, 1L)),
  all(y_valid %in% c(0L, 1L)),
  length(unique(y_train)) == 2,
  length(unique(y_valid)) == 2
)

# Treat year as numeric and categorical variables as factors.
if ("year" %in% features) {
  train_clean$year <- as.numeric(as.character(train_clean$year))
  valid_clean$year <- as.numeric(as.character(valid_clean$year))
}

categorical_features <- intersect(
  c(
    "airline", "season", "holiday", "holiday_window",
    "departure_period", "origin_hub", "destination_hub", "route"
  ),
  features
)

# Build a common one-hot encoded feature matrix so train and validation
# have identical columns, including levels first observed in validation.
combined <- bind_rows(
  train_clean %>% select(all_of(features)) %>% mutate(.split = "train"),
  valid_clean %>% select(all_of(features)) %>% mutate(.split = "valid")
) %>%
  mutate(across(all_of(categorical_features), as.factor))

X_all <- model.matrix(~ . - .split - 1, data = combined)
X_train <- X_all[combined$.split == "train", , drop = FALSE]
X_valid <- X_all[combined$.split == "valid", , drop = FALSE]

stopifnot(identical(colnames(X_train), colnames(X_valid)))

# ------------------------------------------------------------
# 4. CALIBRATION SPLIT AND CLASS IMBALANCE
# ------------------------------------------------------------

set.seed(628)
cal_index <- caret::createDataPartition(
  y = y_train, p = 0.80, list = FALSE
)

fit_X <- X_train[cal_index, , drop = FALSE]
cal_X <- X_train[-cal_index, , drop = FALSE]
fit_y <- y_train[cal_index]
cal_y <- y_train[-cal_index]

d_fit <- xgb.DMatrix(fit_X, label = fit_y)
d_cal <- xgb.DMatrix(cal_X, label = cal_y)
d_valid <- xgb.DMatrix(X_valid, label = y_valid)

imbalance_ratio <- sum(fit_y == 0) / sum(fit_y == 1)
class_weight <- sqrt(imbalance_ratio)

cat("\nNegative-to-positive ratio:", round(imbalance_ratio, 2),
    "| scale_pos_weight:", round(class_weight, 2), "\n")

# ------------------------------------------------------------
# 5. CROSS-VALIDATION AND MODEL FIT
# ------------------------------------------------------------

params <- list(
  objective = "binary:logistic",
  eval_metric = "aucpr",
  scale_pos_weight = class_weight,
  max_depth = 5,
  eta = 0.03,
  subsample = 0.8,
  colsample_bytree = 0.7,
  min_child_weight = 10,
  gamma = 1,
  lambda = 1,
  alpha = 0
)

set.seed(628)
cv_res <- xgb.cv(
  params = params,
  data = d_fit,
  nrounds = 1500,
  nfold = 5,
  stratified = TRUE,
  early_stopping_rounds = 30,
  maximize = TRUE,
  verbose = 1
)

best_nrounds <- cv_res$best_iteration
if (is.null(best_nrounds) || length(best_nrounds) == 0 ||
    is.na(best_nrounds) || best_nrounds < 1) {
  best_nrounds <- which.max(cv_res$evaluation_log$test_aucpr_mean)
}
best_nrounds <- as.integer(best_nrounds)

set.seed(628)
m_xgb_cancel <- xgb.train(
  params = params,
  data = d_fit,
  nrounds = best_nrounds,
  verbose = 1
)

cat("Best boosting rounds:", best_nrounds, "\n")

# ------------------------------------------------------------
# 6. SELECT CLASSIFICATION THRESHOLD ON CALIBRATION DATA
# ------------------------------------------------------------

cal_prob <- predict(m_xgb_cancel, d_cal)
thresholds <- seq(0.001, 0.20, by = 0.001)

threshold_results <- purrr::map_dfr(thresholds, function(t) {
  pred <- as.integer(cal_prob >= t)
  tp <- sum(pred == 1 & cal_y == 1)
  fp <- sum(pred == 1 & cal_y == 0)
  fn <- sum(pred == 0 & cal_y == 1)
  tn <- sum(pred == 0 & cal_y == 0)

  precision <- ifelse(tp + fp == 0, 0, tp / (tp + fp))
  recall <- ifelse(tp + fn == 0, 0, tp / (tp + fn))
  f1 <- ifelse(
    precision + recall == 0, 0,
    2 * precision * recall / (precision + recall)
  )

  tibble(
    threshold = t, TP = tp, FP = fp, TN = tn, FN = fn,
    precision = precision, recall = recall, F1 = f1
  )
})

best_thresh <- threshold_results$threshold[
  which.max(threshold_results$F1)
]
cat("Selected threshold:", best_thresh, "\n")

# ------------------------------------------------------------
# 7. VALIDATION PERFORMANCE
# ------------------------------------------------------------

valid_prob <- predict(m_xgb_cancel, d_valid)
pred_class <- as.integer(valid_prob >= best_thresh)

TP <- sum(pred_class == 1 & y_valid == 1)
FP <- sum(pred_class == 1 & y_valid == 0)
FN <- sum(pred_class == 0 & y_valid == 1)
TN <- sum(pred_class == 0 & y_valid == 0)

precision <- ifelse(TP + FP == 0, 0, TP / (TP + FP))
recall <- ifelse(TP + FN == 0, 0, TP / (TP + FN))
specificity <- ifelse(TN + FP == 0, 0, TN / (TN + FP))
accuracy <- (TP + TN) / length(y_valid)
F1 <- ifelse(
  precision + recall == 0, 0,
  2 * precision * recall / (precision + recall)
)

roc_valid <- pROC::roc(y_valid, valid_prob, quiet = TRUE)
pr_valid <- PRROC::pr.curve(
  scores.class0 = valid_prob[y_valid == 1],
  scores.class1 = valid_prob[y_valid == 0],
  curve = TRUE
)

performance <- tibble(
  Metric = c(
    "Accuracy", "Precision", "Recall", "Specificity",
    "F1 Score", "ROC-AUC", "PR-AUC"
  ),
  Value = c(
    accuracy, precision, recall, specificity, F1,
    as.numeric(pROC::auc(roc_valid)), pr_valid$auc.integral
  )
)

cat("\nValidation confusion matrix (rows = predicted, columns = actual):\n")
print(table(
  Predicted = factor(pred_class, levels = c(0, 1)),
  Actual = factor(y_valid, levels = c(0, 1))
))
cat("\nValidation metrics:\n")
print(performance)

# Threshold sensitivity table on validation data (diagnostic only).
validation_thresholds <- c(
  0.001, 0.002, 0.005, 0.01, 0.015, 0.02,
  0.03, 0.05, 0.075, 0.10, 0.15, 0.20
)

validation_threshold_results <- purrr::map_dfr(
  validation_thresholds,
  function(t) {
    pred <- as.integer(valid_prob >= t)
    tp <- sum(pred == 1 & y_valid == 1)
    fp <- sum(pred == 1 & y_valid == 0)
    fn <- sum(pred == 0 & y_valid == 1)
    precision <- ifelse(tp + fp == 0, 0, tp / (tp + fp))
    recall <- ifelse(tp + fn == 0, 0, tp / (tp + fn))
    f1 <- ifelse(
      precision + recall == 0, 0,
      2 * precision * recall / (precision + recall)
    )
    tibble(
      threshold = t, precision = precision, recall = recall,
      F1 = f1, TP = tp, FP = fp, FN = fn
    )
  }
)

cat("\nValidation threshold sensitivity:\n")
print(validation_threshold_results)

# ------------------------------------------------------------
# 8. DIAGNOSTIC PLOTS AND FEATURE IMPORTANCE
# ------------------------------------------------------------

roc_plot <- plot(
  roc_valid,
  main = "XGBoost Flight Cancellation ROC Curve",
  legacy.axes = TRUE,
  print.auc = TRUE
)

probability_data <- tibble(
  actual = factor(
    y_valid, levels = c(0, 1),
    labels = c("Not Cancelled", "Cancelled")
  ),
  probability = valid_prob
)

print(
  ggplot(probability_data, aes(x = probability, fill = actual)) +
    geom_density(alpha = 0.4) +
    labs(
      title = "Predicted Flight Cancellation Probabilities",
      x = "Predicted Cancellation Probability",
      y = "Density",
      fill = "Actual Outcome"
    ) +
    theme_minimal()
)

importance_cancel <- xgb.importance(
  model = m_xgb_cancel,
  feature_names = colnames(fit_X)
)

cat("\nTop 20 cancellation predictors:\n")
print(head(importance_cancel, 20))
xgb.plot.importance(importance_cancel, top_n = 20)

# ------------------------------------------------------------
# 9. SAVE MODEL OUTPUTS
# ------------------------------------------------------------

cancellation_results <- list(
  model = m_xgb_cancel,
  performance = performance,
  threshold = best_thresh,
  threshold_calibration = threshold_results,
  threshold_validation = validation_threshold_results,
  feature_importance = importance_cancel,
  validation_probabilities = valid_prob,
  validation_actual = y_valid,
  best_nrounds = best_nrounds
)

saveRDS(cancellation_results, "xgboost_cancellation_results.rds")
write.csv(performance, "cancellation_validation_metrics.csv", row.names = FALSE)

cat("\nSaved xgboost_cancellation_results.rds and",
    "cancellation_validation_metrics.csv\n")
