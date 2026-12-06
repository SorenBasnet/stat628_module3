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
# TAXI-OUT / TAXI-IN TIME PREDICTION - XGBOOST REGRESSION
# ============================================================

# ------------------------------------------------------------
# 2. IDENTIFY TAXI OUTCOME COLUMNS
# ------------------------------------------------------------

find_taxi_column <- function(data, candidates) {
  normalized_names <- tolower(gsub("[^a-z0-9]", "", names(data)))
  normalized_candidates <- tolower(gsub("[^a-z0-9]", "", candidates))
  match_index <- match(normalized_candidates, normalized_names)
  match_index <- match_index[!is.na(match_index)]

  if (length(match_index) == 0) {
    stop(
      "Could not find any of these columns: ",
      paste(candidates, collapse = ", ")
    )
  }

  names(data)[match_index[1]]
}

taxi_out_var <- find_taxi_column(
  data, c("taxi_out", "taxiout", "taxi_out_time", "taxiouttime")
)
taxi_in_var <- find_taxi_column(
  data, c("taxi_in", "taxiin", "taxi_in_time", "taxiintime")
)

cat("Taxi-out outcome:", taxi_out_var, "\n")
cat("Taxi-in outcome:", taxi_in_var, "\n")

# ------------------------------------------------------------
# 3. PREPARE COMPLETED FLIGHTS AND CHRONOLOGICAL SPLIT
# ------------------------------------------------------------

taxi_data <- data
taxi_data <- taxi_data %>%
  filter(cancelled == 0) %>%
  arrange(date)

taxi_features <- c(
  "airline", "origin", "destination", "season", "holiday",
  "holiday_window", "departure_period", "year", "month",
  "weekday", "origin_hub", "destination_hub",
  "scheduled_departure_time_min", "distance"
)
taxi_features <- intersect(taxi_features, names(taxi_data))
stopifnot(length(taxi_features) > 0)

taxi_split <- floor(0.70 * nrow(taxi_data))
taxi_train <- taxi_data[seq_len(taxi_split), , drop = FALSE]
taxi_valid <- taxi_data[(taxi_split + 1):nrow(taxi_data), , drop = FALSE]

cat("\nTaxi training rows:", nrow(taxi_train),
    "| Validation rows:", nrow(taxi_valid), "\n")

# ------------------------------------------------------------
# 4. EXPLORATORY DATA ANALYSIS
# ------------------------------------------------------------

taxi_long <- taxi_data %>%
  select(all_of(c(taxi_out_var, taxi_in_var))) %>%
  pivot_longer(
    cols = everything(),
    names_to = "taxi_type",
    values_to = "taxi_time"
  ) %>%
  filter(
    !is.na(taxi_time),
    is.finite(taxi_time),
    taxi_time >= 0
  )

print(
  ggplot(taxi_long, aes(x = taxi_time)) +
    geom_histogram(bins = 50, fill = "steelblue", color = "white") +
    facet_wrap(~ taxi_type, scales = "free") +
    labs(
      title = "Distribution of Taxi Times",
      x = "Taxi Time (minutes)",
      y = "Number of Flights"
    ) +
    theme_minimal()
)

taxi_summary <- taxi_data %>%
  summarise(
    taxi_out_mean = mean(.data[[taxi_out_var]], na.rm = TRUE),
    taxi_out_median = median(.data[[taxi_out_var]], na.rm = TRUE),
    taxi_out_sd = sd(.data[[taxi_out_var]], na.rm = TRUE),
    taxi_in_mean = mean(.data[[taxi_in_var]], na.rm = TRUE),
    taxi_in_median = median(.data[[taxi_in_var]], na.rm = TRUE),
    taxi_in_sd = sd(.data[[taxi_in_var]], na.rm = TRUE)
  )

cat("\nTaxi time summary:\n")
print(taxi_summary)

# ------------------------------------------------------------
# 5. REUSABLE XGBOOST REGRESSION FUNCTION
# ------------------------------------------------------------

fit_taxi_xgboost <- function(
  outcome,
  outcome_name,
  train_data,
  valid_data,
  features
) {
  cat("\n====================================\n")
  cat("XGBOOST:", outcome_name, "\n")
  cat("====================================\n")

  train_clean <- train_data %>%
    select(all_of(outcome), all_of(features)) %>%
    rename(y = all_of(outcome)) %>%
    filter(!is.na(y), is.finite(y), y >= 0) %>%
    drop_na()

  valid_clean <- valid_data %>%
    select(all_of(outcome), all_of(features)) %>%
    rename(y = all_of(outcome)) %>%
    filter(!is.na(y), is.finite(y), y >= 0) %>%
    drop_na()

  stopifnot(nrow(train_clean) > 0, nrow(valid_clean) > 0)

  # Year is numeric so a new calendar year does not create a new factor level.
  if ("year" %in% features) {
    train_clean$year <- as.numeric(as.character(train_clean$year))
    valid_clean$year <- as.numeric(as.character(valid_clean$year))
  }

  categorical_features <- intersect(
    c(
      "airline", "origin", "destination", "season", "holiday",
      "holiday_window", "departure_period", "month", "weekday",
      "origin_hub", "destination_hub"
    ),
    features
  )

  # Combine predictors before one-hot encoding to guarantee identical columns.
  combined <- bind_rows(
    train_clean %>% mutate(.split = "train"),
    valid_clean %>% mutate(.split = "valid")
  ) %>%
    mutate(across(all_of(categorical_features), as.factor))

  X_all <- model.matrix(~ . - y - .split - 1, data = combined)
  X_train <- X_all[combined$.split == "train", , drop = FALSE]
  X_valid <- X_all[combined$.split == "valid", , drop = FALSE]

  y_train <- train_clean$y
  y_valid <- valid_clean$y

  dtrain <- xgb.DMatrix(X_train, label = y_train)
  dvalid <- xgb.DMatrix(X_valid, label = y_valid)

  params <- list(
    objective = "reg:squarederror",
    eval_metric = "rmse",
    max_depth = 5,
    eta = 0.03,
    subsample = 0.8,
    colsample_bytree = 0.8,
    min_child_weight = 10,
    lambda = 1,
    alpha = 0.1
  )

  set.seed(628)
  xgb_model <- xgb.train(
    params = params,
    data = dtrain,
    nrounds = 1500,
    watchlist = list(train = dtrain, validation = dvalid),
    early_stopping_rounds = 50,
    maximize = FALSE,
    verbose = 1
  )

  xgb_pred <- predict(xgb_model, dvalid)

  rmse <- sqrt(mean((y_valid - xgb_pred)^2))
  mae <- mean(abs(y_valid - xgb_pred))
  r_squared <- 1 -
    sum((y_valid - xgb_pred)^2) /
    sum((y_valid - mean(y_valid))^2)

  evaluation <- tibble(
    Outcome = outcome_name,
    Model = "XGBoost",
    RMSE = rmse,
    MAE = mae,
    R_squared = r_squared
  )

  cat("\nValidation performance:\n")
  print(evaluation)

  prediction_data <- tibble(
    actual = y_valid,
    predicted = xgb_pred
  )

  print(
    ggplot(prediction_data, aes(x = actual, y = predicted)) +
      geom_point(alpha = 0.2) +
      geom_abline(
        intercept = 0, slope = 1,
        linetype = "dashed"
      ) +
      labs(
        title = paste("XGBoost Actual vs Predicted:", outcome_name),
        x = "Actual Taxi Time (minutes)",
        y = "Predicted Taxi Time (minutes)"
      ) +
      theme_minimal()
  )

  residual_data <- tibble(
    fitted = xgb_pred,
    residual = y_valid - xgb_pred
  )

  print(
    ggplot(residual_data, aes(x = fitted, y = residual)) +
      geom_point(alpha = 0.2) +
      geom_hline(yintercept = 0, linetype = "dashed") +
      geom_smooth(method = "loess", se = FALSE) +
      labs(
        title = paste("XGBoost Residuals:", outcome_name),
        x = "Predicted Taxi Time (minutes)",
        y = "Residual (actual - predicted)"
      ) +
      theme_minimal()
  )

  importance <- xgb.importance(
    model = xgb_model,
    feature_names = colnames(X_train)
  )

  cat("\nTop 20 important predictors:\n")
  print(head(importance, 20))
  xgb.plot.importance(importance, top_n = 20)

  list(
    model = xgb_model,
    evaluation = evaluation,
    importance = importance,
    predictions = prediction_data,
    actual = y_valid,
    predicted = xgb_pred
  )
}

# ------------------------------------------------------------
# 6. FIT TAXI-OUT AND TAXI-IN MODELS
# ------------------------------------------------------------

taxi_out_results <- fit_taxi_xgboost(
  outcome = taxi_out_var,
  outcome_name = "Taxi-Out",
  train_data = taxi_train,
  valid_data = taxi_valid,
  features = taxi_features
)

taxi_in_results <- fit_taxi_xgboost(
  outcome = taxi_in_var,
  outcome_name = "Taxi-In",
  train_data = taxi_train,
  valid_data = taxi_valid,
  features = taxi_features
)

taxi_model_comparison <- bind_rows(
  taxi_out_results$evaluation,
  taxi_in_results$evaluation
)

cat("\nFinal taxi model comparison:\n")
print(taxi_model_comparison)

# ------------------------------------------------------------
# 7. SAVE MODEL OUTPUTS
# ------------------------------------------------------------

taxi_results <- list(
  taxi_out = taxi_out_results,
  taxi_in = taxi_in_results,
  comparison = taxi_model_comparison,
  features = taxi_features
)

saveRDS(taxi_results, "xgboost_taxi_results.rds")
write.csv(
  taxi_model_comparison,
  "taxi_validation_metrics.csv",
  row.names = FALSE
)

cat("\nSaved xgboost_taxi_results.rds and taxi_validation_metrics.csv\n")
