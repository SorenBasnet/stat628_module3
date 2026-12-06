# ============================================================
# STAT 628 - SHARED DATA IMPORT AND FEATURE ENGINEERING
# Used by the cancellation and taxi-time scripts
#
# Taxi Time Contribution: Whether taxi-out or taxi-in time 
# is a significant contributing factor to departure or arrival 
# delays, respectively.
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
# EDA 

colnames(data)

# taxi-out distribution 
ggplot(data, aes(x = taxi_out)) +
  geom_histogram(
    bins = 60,
    fill = "#2463A6",
    color = "white"
  ) +
  labs(
    title = "Distribution of Taxi-Out Times",
    x = "Taxi-Out Time (minutes)",
    y = "Number of Flights"
  ) +
  theme_minimal()

ggplot(data, aes(x = log(taxi_out))) +
  geom_histogram(
    bins = 60,
    fill = "#2463A6",
    color = "white"
  ) +
  labs(
    title = "Distribution of Log-Taxi-Out Times",
    x = "Log-Taxi-Out Time (minutes)",
    y = "Number of Flights"
  ) +
  theme_minimal()



# taxi-in distribution 
ggplot(data, aes(x = taxi_in)) +
  geom_histogram(
    bins = 60,
    fill = "#2463A6",
    color = "white"
  ) +
  labs(
    title = "Distribution of Taxi-In Times",
    x = "Taxi-In Time (minutes)",
    y = "Number of Flights"
  ) +
  theme_minimal()

ggplot(data, aes(x = log(taxi_in))) +
  geom_histogram(
    bins = 60,
    fill = "#2463A6",
    color = "white"
  ) +
  labs(
    title = "Distribution of Log-Taxi-In Times",
    x = "Log-Taxi-In Time (minutes)",
    y = "Number of Flights"
  ) +
  theme_minimal()



# ============================================================
# TAXI TIME CONTRIBUTION SUMMARY
# ============================================================

library(tidyverse)

# ------------------------------------------------------------
# 1. Create taxi-time groups
# ------------------------------------------------------------

taxi_data <- taxi_data %>%
  mutate(
    taxi_out_group = cut(
      taxi_out,
      breaks = c(0, 5, 10, 15, 20, 30, 45, 60, Inf),
      labels = c(
        "0-5", "5-10", "10-15", "15-20",
        "20-30", "30-45", "45-60", "60+"
      ),
      right = FALSE
    ),
    
    taxi_in_group = cut(
      taxi_in,
      breaks = c(0, 5, 10, 15, 20, 30, 45, 60, Inf),
      labels = c(
        "0-5", "5-10", "10-15", "15-20",
        "20-30", "30-45", "45-60", "60+"
      ),
      right = FALSE
    ),
    
    departure_delayed = departure_delay > 15,
    arrival_delayed = arrival_delay > 15
  )

# ------------------------------------------------------------
# 2. Taxi-Out Summary
# ------------------------------------------------------------

taxi_out_summary <- taxi_data %>%
  filter(!is.na(taxi_out_group)) %>%
  group_by(taxi_out_group) %>%
  summarise(
    flights = n(),
    mean_taxi_out = mean(taxi_out, na.rm = TRUE),
    mean_departure_delay = mean(departure_delay, na.rm = TRUE),
    median_departure_delay = median(departure_delay, na.rm = TRUE),
    departure_delay_rate = mean(departure_delayed, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    departure_delay_rate = round(departure_delay_rate * 100, 2)
  )

# ------------------------------------------------------------
# 3. Taxi-In Summary
# ------------------------------------------------------------

taxi_in_summary <- taxi_data %>%
  filter(!is.na(taxi_in_group)) %>%
  group_by(taxi_in_group) %>%
  summarise(
    flights = n(),
    mean_taxi_in = mean(taxi_in, na.rm = TRUE),
    mean_arrival_delay = mean(arrival_delay, na.rm = TRUE),
    median_arrival_delay = median(arrival_delay, na.rm = TRUE),
    arrival_delay_rate = mean(arrival_delayed, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    arrival_delay_rate = round(arrival_delay_rate * 100, 2)
  )

# ------------------------------------------------------------
# 4. Print Results
# ------------------------------------------------------------

print(taxi_out_summary)
print(taxi_in_summary)



library(ggplot2)

ggplot(taxi_out_summary,
       aes(x = taxi_out_group, y = mean_departure_delay)) +
  
  geom_col(fill = "#2463A6", width = 0.7) +
  
  geom_text(
    aes(label = round(mean_departure_delay, 1)),
    vjust = -0.5,
    size = 3.5
  ) +
  
  labs(
    title = "Average Departure Delay by Taxi-Out Time",
    subtitle = "Departure delay across different taxi-out duration groups",
    x = "Taxi-Out Time (minutes)",
    y = "Average Departure Delay (minutes)"
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    panel.grid.minor = element_blank()
  )




ggplot(taxi_out_summary,
       aes(x = taxi_out_group, y = departure_delay_rate)) +
  
  geom_col(fill = "#D97706", width = 0.7) +
  
  geom_text(
    aes(label = paste0(round(departure_delay_rate, 1), "%")),
    vjust = -0.5,
    size = 3.5
  ) +
  
  labs(
    title = "Departure Delay Rate by Taxi-Out Time",
    subtitle = "Percentage of flights departing more than 15 minutes late",
    x = "Taxi-Out Time (minutes)",
    y = "Departure Delay Rate (%)"
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )


ggplot(taxi_out_summary,
       aes(x = taxi_out_group, y = flights)) +
  
  geom_col(fill = "#64748B", width = 0.7) +
  
  labs(
    title = "Flight Distribution Across Taxi-Out Groups",
    x = "Taxi-Out Time (minutes)",
    y = "Number of Flights"
  ) +
  
  theme_minimal(base_size = 12)








library(ggplot2)

# 1. Average Arrival Delay by Taxi-In Time
ggplot(taxi_in_summary,
       aes(x = taxi_in_group, y = mean_arrival_delay)) +
  
  geom_col(fill = "#2463A6", width = 0.7) +
  
  geom_text(
    aes(label = round(mean_arrival_delay, 1)),
    vjust = -0.5,
    size = 3.5
  ) +
  
  labs(
    title = "Average Arrival Delay by Taxi-In Time",
    subtitle = "Arrival delay across different taxi-in duration groups",
    x = "Taxi-In Time (minutes)",
    y = "Average Arrival Delay (minutes)"
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    panel.grid.minor = element_blank()
  )


# 2. Arrival Delay Rate by Taxi-In Time
ggplot(taxi_in_summary,
       aes(x = taxi_in_group, y = arrival_delay_rate)) +
  
  geom_col(fill = "#D97706", width = 0.7) +
  
  geom_text(
    aes(label = paste0(round(arrival_delay_rate, 1), "%")),
    vjust = -0.5,
    size = 3.5
  ) +
  
  labs(
    title = "Arrival Delay Rate by Taxi-In Time",
    subtitle = "Percentage of flights arriving more than 15 minutes late",
    x = "Taxi-In Time (minutes)",
    y = "Arrival Delay Rate (%)"
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )


# 3. Flight Distribution Across Taxi-In Groups
ggplot(taxi_in_summary,
       aes(x = taxi_in_group, y = flights)) +
  
  geom_col(fill = "#64748B", width = 0.7) +
  
  labs(
    title = "Flight Distribution Across Taxi-In Groups",
    x = "Taxi-In Time (minutes)",
    y = "Number of Flights"
  ) +
  
  theme_minimal(base_size = 12)



## departure delay based on taxi in and out 

# ============================================================
# DEPARTURE DELAY BY TAXI-OUT AND TAXI-IN TIME
# ============================================================

# Taxi-Out
taxi_out_departure_summary <- taxi_data %>%
  filter(!is.na(taxi_out_group), !is.na(departure_delay)) %>%
  group_by(taxi_out_group) %>%
  summarise(
    flights = n(),
    mean_taxi_time = mean(taxi_out, na.rm = TRUE),
    mean_departure_delay = mean(departure_delay, na.rm = TRUE),
    median_departure_delay = median(departure_delay, na.rm = TRUE),
    departure_delay_rate = mean(departure_delayed, na.rm = TRUE) * 100,
    .groups = "drop"
  )

# Taxi-In
taxi_in_departure_summary <- taxi_data %>%
  filter(!is.na(taxi_in_group), !is.na(departure_delay)) %>%
  group_by(taxi_in_group) %>%
  summarise(
    flights = n(),
    mean_taxi_time = mean(taxi_in, na.rm = TRUE),
    mean_departure_delay = mean(departure_delay, na.rm = TRUE),
    median_departure_delay = median(departure_delay, na.rm = TRUE),
    departure_delay_rate = mean(departure_delayed, na.rm = TRUE) * 100,
    .groups = "drop"
  )

# Inspect results
taxi_out_departure_summary
taxi_in_departure_summary


library(ggplot2)

# Taxi-Out
ggplot(taxi_out_departure_summary,
       aes(x = taxi_out_group, y = mean_departure_delay)) +
  
  geom_col(fill = "#2463A6", width = 0.7) +
  
  geom_text(
    aes(label = round(mean_departure_delay, 1)),
    vjust = -0.5,
    size = 3.5
  ) +
  
  labs(
    title = "Average Departure Delay by Taxi-Out Time",
    subtitle = "Departure delay across taxi-out duration groups",
    x = "Taxi-Out Time (minutes)",
    y = "Average Departure Delay (minutes)"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )


# Taxi-In
ggplot(taxi_in_departure_summary,
       aes(x = taxi_in_group, y = mean_departure_delay)) +
  
  geom_col(fill = "#D97706", width = 0.7) +
  
  geom_text(
    aes(label = round(mean_departure_delay, 1)),
    vjust = -0.5,
    size = 3.5
  ) +
  
  labs(
    title = "Average Departure Delay by Taxi-In Time",
    subtitle = "Departure delay across taxi-in duration groups",
    x = "Taxi-In Time (minutes)",
    y = "Average Departure Delay (minutes)"
  ) +
  
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )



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


# Taxi-Out
ggplot(taxi_out_departure_summary,
       aes(x = taxi_out_group, y = departure_delay_rate)) +
  
  geom_col(fill = "#2463A6", width = 0.7) +
  
  geom_text(
    aes(label = paste0(round(departure_delay_rate, 1), "%")),
    vjust = -0.5,
    size = 3.5
  ) +
  
  labs(
    title = "Departure Delay Rate by Taxi-Out Time",
    x = "Taxi-Out Time (minutes)",
    y = "Departure Delay Rate (%)"
  ) +
  
  theme_minimal(base_size = 12)


# Taxi-In
ggplot(taxi_in_departure_summary,
       aes(x = taxi_in_group, y = departure_delay_rate)) +
  
  geom_col(fill = "#D97706", width = 0.7) +
  
  geom_text(
    aes(label = paste0(round(departure_delay_rate, 1), "%")),
    vjust = -0.5,
    size = 3.5
  ) +
  
  labs(
    title = "Departure Delay Rate by Taxi-In Time",
    x = "Taxi-In Time (minutes)",
    y = "Departure Delay Rate (%)"
  ) +
  
  theme_minimal(base_size = 12)


# ============================================================
# MULTIPLE LINEAR REGRESSION
# Departure Delay ~ Taxi-Out + Taxi-In
# ============================================================

taxi_departure_data <- taxi_data %>%
  select(
    departure_delay,
    taxi_out,
    taxi_in
  ) %>%
  na.omit()

m_taxi_departure <- lm(
  departure_delay ~ taxi_out + taxi_in,
  data = taxi_departure_data
)


## arrival delay based on taxi out and taxi in 

# ============================================================
# ARRIVAL DELAY ANALYSIS BY TAXI-IN AND TAXI-OUT
# ============================================================

# ============================================================
# MULTIPLE LINEAR REGRESSION
# Arrival Delay ~ Taxi-Out + Taxi-In
# ============================================================

taxi_arrival_data <- taxi_data %>%
  select(
    arrival_delay,
    taxi_out,
    taxi_in
  ) %>%
  na.omit()

m_taxi_arrival <- lm(
  arrival_delay ~ taxi_out + taxi_in,
  data = taxi_arrival_data
)

summary(m_taxi_arrival)


#####

taxi_data <- taxi_data %>%
  mutate(
    arrival_delayed = ifelse(
      is.na(arrival_delay),
      NA,
      as.integer(arrival_delay > 15)
    )
  )



# Taxi-Out arrival delay summary
taxi_out_arrival_summary <- taxi_data %>%
  filter(
    !is.na(.data[[taxi_out_var]]),
    !is.na(arrival_delay),
    !is.na(arrival_delayed),
    is.finite(.data[[taxi_out_var]])
  ) %>%
  mutate(
    taxi_out_group = cut(
      .data[[taxi_out_var]],
      breaks = c(-Inf, 10, 20, 30, 40, Inf),
      labels = c("0-10", "11-20", "21-30", "31-40", "40+")
    )
  ) %>%
  group_by(taxi_out_group) %>%
  summarise(
    flights = n(),
    delayed_flights = sum(arrival_delayed == 1),
    arrival_delay_rate = mean(arrival_delayed == 1) * 100,
    .groups = "drop"
  )


# Taxi-In arrival delay summary
taxi_in_arrival_summary <- taxi_data %>%
  filter(
    !is.na(.data[[taxi_in_var]]),
    !is.na(arrival_delay),
    is.finite(.data[[taxi_in_var]])
  ) %>%
  mutate(
    taxi_in_group = cut(
      .data[[taxi_in_var]],
      breaks = c(-Inf, 5, 10, 15, 20, Inf),
      labels = c("0-5", "6-10", "11-15", "16-20", "20+")
    )
  ) %>%
  group_by(taxi_in_group) %>%
  summarise(
    flights = n(),
    delayed_flights = sum(arrival_delayed == 1),
    arrival_delay_rate = mean(arrival_delayed == 1) * 100,
    .groups = "drop"
  )



ggplot(taxi_out_arrival_summary,
       aes(x = taxi_out_group, y = arrival_delay_rate)) +
  
  geom_col(fill = "#2463A6", width = 0.7) +
  
  geom_text(
    aes(label = paste0(round(arrival_delay_rate, 1), "%")),
    vjust = -0.5,
    size = 3.5
  ) +
  
  labs(
    title = "Arrival Delay Rate by Taxi-Out Time",
    subtitle = "Percentage of flights arriving more than 15 minutes late",
    x = "Taxi-Out Time (minutes)",
    y = "Arrival Delay Rate (%)"
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )




print(taxi_out_arrival_summary)
print(taxi_in_arrival_summary)













# ============================================================
# ARRIVAL DELAY ANALYSIS BY TAXI-IN AND TAXI-OUT
# ============================================================

# ------------------------------------------------------------
# 1. IDENTIFY TAXI COLUMNS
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

cat("Taxi-out variable:", taxi_out_var, "\n")
cat("Taxi-in variable:", taxi_in_var, "\n")


# ------------------------------------------------------------
# 2. PREPARE COMPLETED FLIGHTS AND CHRONOLOGICAL SPLIT
# ------------------------------------------------------------

taxi_data <- data %>%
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

taxi_valid <- taxi_data[
  (taxi_split + 1):nrow(taxi_data), ,
  drop = FALSE
]

cat(
  "\nTaxi training rows:", nrow(taxi_train),
  "| Validation rows:", nrow(taxi_valid), "\n"
)


# ------------------------------------------------------------
# 3. EXPLORATORY DATA ANALYSIS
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
    geom_histogram(
      bins = 50,
      fill = "steelblue",
      color = "white"
    ) +
    facet_wrap(~ taxi_type, scales = "free") +
    labs(
      title = "Distribution of Taxi Times",
      x = "Taxi Time (minutes)",
      y = "Number of Flights"
    ) +
    theme_minimal()
)


# ------------------------------------------------------------
# 4. TAXI TIME SUMMARY
# ------------------------------------------------------------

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
# 5. ARRIVAL DELAY SUMMARY BY TAXI-OUT AND TAXI-IN
# ------------------------------------------------------------

# Taxi-Out
taxi_out_arrival_summary <- taxi_data %>%
  filter(
    !is.na(.data[[taxi_out_var]]),
    !is.na(arrival_delay),
    is.finite(.data[[taxi_out_var]])
  ) %>%
  mutate(
    taxi_out_group = cut(
      .data[[taxi_out_var]],
      breaks = c(-Inf, 10, 20, 30, 40, Inf),
      labels = c("0-10", "11-20", "21-30", "31-40", "40+")
    )
  ) %>%
  group_by(taxi_out_group) %>%
  summarise(
    flights = n(),
    mean_taxi_out = mean(.data[[taxi_out_var]], na.rm = TRUE),
    mean_arrival_delay = mean(arrival_delay, na.rm = TRUE),
    median_arrival_delay = median(arrival_delay, na.rm = TRUE),
    arrival_delay_rate = mean(arrival_delayed, na.rm = TRUE) * 100,
    .groups = "drop"
  )


# Taxi-In
taxi_in_arrival_summary <- taxi_data %>%
  filter(
    !is.na(.data[[taxi_in_var]]),
    !is.na(arrival_delay),
    is.finite(.data[[taxi_in_var]])
  ) %>%
  mutate(
    taxi_in_group = cut(
      .data[[taxi_in_var]],
      breaks = c(-Inf, 5, 10, 15, 20, Inf),
      labels = c("0-5", "6-10", "11-15", "16-20", "20+")
    )
  ) %>%
  group_by(taxi_in_group) %>%
  summarise(
    flights = n(),
    mean_taxi_in = mean(.data[[taxi_in_var]], na.rm = TRUE),
    mean_arrival_delay = mean(arrival_delay, na.rm = TRUE),
    median_arrival_delay = median(arrival_delay, na.rm = TRUE),
    arrival_delay_rate = mean(arrival_delayed, na.rm = TRUE) * 100,
    .groups = "drop"
  )

cat("\nTaxi-Out Arrival Summary:\n")
print(taxi_out_arrival_summary)

cat("\nTaxi-In Arrival Summary:\n")
print(taxi_in_arrival_summary)


# ------------------------------------------------------------
# 6. VISUALIZE ARRIVAL DELAY RATE
# ------------------------------------------------------------

# Taxi-Out
ggplot(taxi_out_arrival_summary,
       aes(x = taxi_out_group, y = arrival_delay_rate)) +

  geom_col(fill = "#2463A6", width = 0.7) +

  geom_text(
    aes(label = paste0(round(arrival_delay_rate, 1), "%")),
    vjust = -0.5,
    size = 3.5
  ) +

  labs(
    title = "Arrival Delay Rate by Taxi-Out Time",
    subtitle = "Percentage of flights arriving more than 15 minutes late",
    x = "Taxi-Out Time (minutes)",
    y = "Arrival Delay Rate (%)"
  ) +

  theme_minimal(base_size = 12) +

  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )


# Taxi-In
ggplot(taxi_in_arrival_summary,
       aes(x = taxi_in_group, y = arrival_delay_rate)) +

  geom_col(fill = "#D97706", width = 0.7) +

  geom_text(
    aes(label = paste0(round(arrival_delay_rate, 1), "%")),
    vjust = -0.5,
    size = 3.5
  ) +

  labs(
    title = "Arrival Delay Rate by Taxi-In Time",
    subtitle = "Percentage of flights arriving more than 15 minutes late",
    x = "Taxi-In Time (minutes)",
    y = "Arrival Delay Rate (%)"
  ) +

  theme_minimal(base_size = 12) +

  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )
taxi_arrival_data <- taxi_data %>%
  select(
    arrival_delay,
    taxi_out,
    taxi_in
  ) %>%
  na.omit()

m_taxi_arrival <- lm(
  arrival_delay ~ taxi_out + taxi_in,
  data = taxi_arrival_data
)

summary(m_taxi_arrival)

