library(shiny)
library(ggplot2)
library(tidyverse)
library(readr)
library(bslib)
library(plotly)
library(xgboost)
library(broom)

# ====================================================================
# 1. FAST STARTUP DATA LOADING & PRECOMPUTATION
# ====================================================================

data_file <- c(
  "stat628_airplanes/data.csv",
  "../stat628_airplanes/data.csv",
  "data/data.csv",
  "../data/data.csv"
)
data_file <- data_file[file.exists(data_file)][1]

list_of_airports <- c("ATL", "DFW", "ORD", "DEN", "LAX",
                      "JFK", "MCO", "LAS", "MIA", "SFO")

hub_lookup <- list(
  AA = c("DFW", "ORD", "LAX", "JFK", "MIA"),
  DL = c("ATL", "LAX", "JFK"),
  UA = c("DEN", "ORD", "LAX", "SFO")
)

# Load only the columns needed by the app.
if (length(data_file) > 0 && !is.na(data_file)) {
  
  hdr <- names(read_csv(data_file, n_max = 0, show_col_types = FALSE))
  
  keep_rx <- paste0(
    "^(date|airline|reporting_airline|origin|dest|destination|",
    "cancelled|taxi_out|taxi_in|departure_delay|arrival_delay|distance|",
    "scheduled_duration)$"
  )
  
  cols_to_read <- hdr[grepl(keep_rx, tolower(hdr))]
  
  data <- read_csv(
    data_file,
    col_select = all_of(cols_to_read),
    show_col_types = FALSE
  )
  
  names(data) <- tolower(names(data))
  
  if ("reporting_airline" %in% names(data) &&
      !"airline" %in% names(data)) {
    data <- data %>% rename(airline = reporting_airline)
  }
  
  if ("dest" %in% names(data) &&
      !"destination" %in% names(data)) {
    data <- data %>% rename(destination = dest)
  }
  
  data <- data %>%
    mutate(
      date = as.Date(date),
      cancelled = as.integer(as.character(cancelled))
    ) %>%
    filter(
      airline %in% c("AA", "DL", "UA"),
      origin %in% list_of_airports,
      destination %in% list_of_airports
    )
  
} else {
  data <- NULL
}

# --------------------------------------------------------------------
# Load saved models. No XGBoost training or cross-validation occurs here.
# --------------------------------------------------------------------

model_dir_candidates <- c("models", "../models", ".")
model_dir_candidates <- model_dir_candidates[
  dir.exists(model_dir_candidates)
]

model_dir <- model_dir_candidates[1]

if (length(model_dir) == 0 || is.na(model_dir)) {
  stop("Could not find the models folder.")
}

dep_model_path <- file.path(model_dir, "departure_models.rds")
arr_model_path <- file.path(model_dir, "arrival_models.rds")

if (!file.exists(dep_model_path)) {
  stop("Missing models/departure_models.rds")
}

if (!file.exists(arr_model_path)) {
  stop("Missing models/arrival_models.rds")
}

dep_models <- readRDS(dep_model_path)
arrival_models <- readRDS(arr_model_path)

# --------------------------------------------------------------------
# Load the saved holiday-aware cancellation model bundle. This only
# deserializes the fitted model; the application never retrains it.
# --------------------------------------------------------------------
cancellation_bundle_path <- file.path(model_dir, "cancellation_model_bundle.rds")
cancellation_bundle <- if (file.exists(cancellation_bundle_path)) {
  readRDS(cancellation_bundle_path)
} else {
  NULL
}

# Precompute route summaries and taxi tables once at startup.
if (!is.null(data)) {
  # Route distance lookup.
  route_stats_lookup <- data %>%
    group_by(origin, destination) %>%
    summarise(
      med_distance = if ("distance" %in% names(data)) {
        median(distance, na.rm = TRUE)
      } else {
        1000
      },
      .groups = "drop"
    )
  
  route_stats_lookup$med_distance[
    !is.finite(route_stats_lookup$med_distance)
  ] <- 1000
  
  # Taxi analysis data.
  taxi_clean <- data %>%
    filter(cancelled == 0) %>%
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
      departure_delayed = as.integer(departure_delay > 15),
      arrival_delayed = as.integer(arrival_delay > 15)
    )
  
  compute_taxi_bundle <- function(df, scope_label) {
    
    out_sum <- df %>%
      filter(!is.na(taxi_out_group), !is.na(departure_delayed)) %>%
      group_by(taxi_out_group) %>%
      summarise(
        departure_delay_rate = mean(departure_delayed) * 100,
        .groups = "drop"
      )
    
    in_sum <- df %>%
      filter(!is.na(taxi_in_group), !is.na(arrival_delayed)) %>%
      group_by(taxi_in_group) %>%
      summarise(
        arrival_delay_rate = mean(arrival_delayed) * 100,
        .groups = "drop"
      )
    
    stats_tbl <- tibble(
      Metric = c(
        "Taxi-Out Time (Origin)",
        "Taxi-In Time (Destination)"
      ),
      Mean_Min = round(
        c(
          mean(df$taxi_out, na.rm = TRUE),
          mean(df$taxi_in, na.rm = TRUE)
        ), 2
      ),
      Median_Min = round(
        c(
          median(df$taxi_out, na.rm = TRUE),
          median(df$taxi_in, na.rm = TRUE)
        ), 2
      ),
      SD_Min = round(
        c(
          sd(df$taxi_out, na.rm = TRUE),
          sd(df$taxi_in, na.rm = TRUE)
        ), 2
      )
    )
    
    # Fit Multiple Linear Regression models on the active flight scope
    dep_reg_df <- df %>%
      select(departure_delay, taxi_out, taxi_in) %>%
      filter(
        is.finite(departure_delay),
        is.finite(taxi_out),
        is.finite(taxi_in)
      )
    
    arr_reg_df <- df %>%
      select(arrival_delay, taxi_out, taxi_in) %>%
      filter(
        is.finite(arrival_delay),
        is.finite(taxi_out),
        is.finite(taxi_in)
      )
    
    m_dep <- lm(departure_delay ~ taxi_out + taxi_in, data = dep_reg_df)
    m_arr <- lm(arrival_delay ~ taxi_out + taxi_in, data = arr_reg_df)
    
    format_reg_coefs <- function(mod, outcome_label) {
      broom::tidy(mod, conf.int = TRUE) %>%
        mutate(
          Outcome = outcome_label,
          Term = dplyr::recode(
            term,
            "(Intercept)" = "Intercept",
            "taxi_out" = "Taxi-Out Time (min)",
            "taxi_in" = "Taxi-In Time (min)"
          ),
          Estimate = round(estimate, 3),
          `Std. Error` = round(std.error, 3),
          `95% CI` = sprintf("[%.3f, %.3f]", conf.low, conf.high),
          `t-stat` = round(statistic, 2),
          `p-value` = ifelse(p.value < 0.001, "< 0.001", sprintf("%.3f", p.value))
        ) %>%
        select(Outcome, Term, Estimate, `Std. Error`, `95% CI`, `t-stat`, `p-value`)
    }
    
    format_reg_fit <- function(mod, outcome_label) {
      broom::glance(mod) %>%
        transmute(
          Model = outcome_label,
          `Observations (n)` = format(nobs, big.mark = ","),
          `R-squared` = sprintf("%.4f", r.squared),
          `Adj. R-squared` = sprintf("%.4f", adj.r.squared),
          `Residual SE` = round(sigma, 2),
          `F-statistic` = round(statistic, 1),
          `Model p-value` = ifelse(p.value < 0.001, "< 0.001", sprintf("%.3f", p.value))
        )
    }
    
    list(
      n = nrow(df),
      scope = scope_label,
      out_sum = out_sum,
      in_sum = in_sum,
      stats_tbl = stats_tbl,
      lm_tbl = bind_rows(
        format_reg_coefs(m_dep, "Departure Delay"),
        format_reg_coefs(m_arr, "Arrival Delay")
      ),
      fit_tbl = bind_rows(
        format_reg_fit(m_dep, "Departure Delay ~ Taxi-Out + Taxi-In"),
        format_reg_fit(m_arr, "Arrival Delay ~ Taxi-Out + Taxi-In")
      )
    )
  }
  
  taxi_cache <- new.env(parent = emptyenv())
  
  taxi_cache[["ALL"]] <- compute_taxi_bundle(
    taxi_clean,
    sprintf(
      "All network flights (n = %s)",
      format(nrow(taxi_clean), big.mark = ",")
    )
  )
  
} else {
  
  route_stats_lookup <- NULL
  taxi_clean <- NULL
  taxi_cache <- NULL
}

# --------------------------------------------------------------------
# Prebuild saved cancellation model metrics and importance plot.
# --------------------------------------------------------------------

cancellation_metrics_df <- NULL
cancellation_imp_plot <- NULL

if (!is.null(cancellation_bundle)) {
  cancellation_metrics_df <- cancellation_bundle$validation
  importance_data <- tryCatch(
    xgb.importance(model = cancellation_bundle$model),
    error = function(e) NULL
  )
  
  if (!is.null(importance_data) &&
      nrow(importance_data) > 0) {
    
    cancellation_imp_plot <- ggplot(
      head(importance_data, 12),
      aes(x = reorder(Feature, Gain), y = Gain)
    ) +
      geom_col(fill = "#2463A6", width = 0.7) +
      coord_flip() +
      labs(
        title = "Top Cancellation Predictors (XGBoost Gain)",
        x = NULL,
        y = "Relative Gain"
      ) +
      theme_minimal(base_size = 12) +
      theme(plot.title = element_text(face = "bold"))
  }
}


# ====================================================================
# 2. HELPER FUNCTIONS
# ====================================================================

interactive_plots <- TRUE

parse_hhmm <- function(x) {
  
  x <- trimws(as.character(x))
  
  m <- regmatches(
    x,
    regexec("^([01]?[0-9]|2[0-3]):?([0-5][0-9])$", x)
  )[[1]]
  
  if (length(m) == 0) {
    return(NA_real_)
  }
  
  as.numeric(m[2]) * 100 + as.numeric(m[3])
}

to_hour <- function(hhmm) {
  (hhmm %/% 100 + (hhmm %% 100) / 60) %% 24
}

nth_weekday <- function(y, m, weekday, n) {
  
  first <- lubridate::make_date(y, m, 1)
  
  first +
    (weekday - lubridate::wday(first, week_start = 1)) %% 7 +
    7 * (n - 1)
}

holiday_period_for <- function(date) {
  
  y <- lubridate::year(date)
  
  for (yy in c(y - 1, y)) {
    
    labor <- nth_weekday(yy, 9, 1, 1)
    thanks <- nth_weekday(yy, 11, 4, 4)
    xmas <- lubridate::make_date(yy, 12, 25)
    
    if (date == labor) {
      return("Labor Day")
    }
    
    if (abs(as.numeric(date - thanks)) <= 3) {
      return(
        if (date <= thanks) {
          "Thanksgiving before"
        } else {
          "Thanksgiving after"
        }
      )
    }
    
    if (abs(as.numeric(date - xmas)) <= 7) {
      return(
        if (date <= xmas) {
          "Christmas before"
        } else {
          "Christmas after"
        }
      )
    }
  }
  
  "No"
}

# The bundle contains its own holiday calendar, feature recipe, imputation,
# and saved matrix schema. Passing this function app inputs avoids a second,
# drifting copy of preprocessing code in the Shiny app.

make_flight_row <- function(
    airline,
    origin,
    destination,
    date,
    dep_hhmm,
    arr_hhmm
) {
  
  dep_hour <- to_hour(dep_hhmm)
  arr_hour <- to_hour(arr_hhmm)
  
  tibble(
    airline = airline,
    origin = origin,
    destination = destination,
    origin_hub = origin %in% hub_lookup[[airline]],
    destination_hub = destination %in% hub_lookup[[airline]],
    weekday = factor(
      lubridate::wday(date, week_start = 1),
      levels = 1:7,
      labels = c(
        "Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"
      )
    ),
    year = factor(
      "2025",
      levels = c("2023", "2024", "2025")
    ),
    holiday_period = factor(
      holiday_period_for(date),
      levels = c(
        "No",
        "Labor Day",
        "Thanksgiving before",
        "Thanksgiving after",
        "Christmas before",
        "Christmas after"
      )
    ),
    dep_sin24 = sin(2 * pi * dep_hour / 24),
    dep_cos24 = cos(2 * pi * dep_hour / 24),
    dep_sin12 = sin(4 * pi * dep_hour / 24),
    dep_cos12 = cos(4 * pi * dep_hour / 24),
    arr_sin24 = sin(2 * pi * arr_hour / 24),
    arr_cos24 = cos(2 * pi * arr_hour / 24),
    arr_sin12 = sin(4 * pi * arr_hour / 24),
    arr_cos12 = cos(4 * pi * arr_hour / 24)
  )
}

predict_saved <- function(mod, newdata) {
  
  mf <- model.frame(
    mod$terms,
    newdata,
    xlev = mod$xlevels
  )
  
  X <- model.matrix(
    mod$terms,
    mf,
    contrasts.arg = mod$contrasts
  )
  
  eta <- unname(drop(X %*% mod$coef_prob))
  
  se <- sqrt(
    rowSums((X %*% mod$vcov_prob) * X)
  )
  
  q <- unname(
    t(apply(X %*% mod$coef_delay, 1, sort))
  )
  
  tibble(
    p_on_time = plogis(eta),
    p_low = plogis(eta - qnorm(0.975) * se),
    p_high = plogis(eta + qnorm(0.975) * se),
    q05 = q[, 1],
    q50 = q[, 2],
    q95 = q[, 3]
  )
}

minutes_words <- function(m) {
  
  m <- round(m)
  
  if (m < 0) {
    paste(-m, "min early")
  } else if (m == 0) {
    "on schedule"
  } else {
    paste(m, "min late")
  }
}

estimate_words <- function(m) {
  
  if (round(m) == 0) {
    "on schedule"
  } else {
    paste("about", minutes_words(m))
  }
}

flight_label <- function(details) {
  
  hhmm_text <- function(x) {
    sprintf("%02d:%02d", x %/% 100, x %% 100)
  }
  
  sprintf(
    "%s &middot; %s &rarr; %s &middot; %s &middot; %s &rarr; %s",
    details$airline,
    details$origin,
    details$destination,
    format(as.Date(details$flight_date), "%b %d, %Y"),
    hhmm_text(parse_hhmm(details$dep_time)),
    hhmm_text(parse_hhmm(details$arr_time))
  )
}

info_icon <- function(text) {
  
  bslib::tooltip(
    span(
      HTML("&#9432;"),
      style = paste(
        "cursor: help;",
        "color: #2463A6;",
        "font-size: 0.8em;",
        "margin-left: 4px;"
      )
    ),
    text,
    placement = "right"
  )
}

prediction_ui <- function(pred, verb, holiday, flight) {
  
  noun <- if (verb == "depart") "departure" else "arrival"
  
  small <- "color: #64748b; font-size: 14px;"
  
  disagree <- (
    pred$p_on_time < 0.5 & pred$q50 < 15
  ) | (
    pred$p_on_time > 0.5 & pred$q50 >= 15
  )
  
  tagList(
    p(
      strong(HTML(flight)),
      style = "color: #2463A6;"
    ),
    
    h4(
      sprintf(
        "Chance to %s on time: %.0f%%",
        verb,
        100 * pred$p_on_time
      ),
      style = "margin-bottom: 2px;"
    ),
    
    p(
      HTML(sprintf(
        "Estimated range for this chance: %.0f%%&ndash;%.0f%%",
        100 * pred$p_low,
        100 * pred$p_high
      )),
      info_icon(
        "This is a 95% confidence interval for the estimated on-time probability."
      ),
      HTML(" &middot; On time = less than 15 min late"),
      style = small
    ),
    
    h4(
      paste0(
        "Estimated ",
        noun,
        ": ",
        estimate_words(pred$q50)
      ),
      info_icon(sprintf(
        "This is the predicted median: about half of flights like this %s earlier, half later.",
        verb
      )),
      style = "margin-bottom: 2px;"
    ),
    
    h5(
      sprintf(
        "Likely range: %s to %s",
        minutes_words(pred$q05),
        minutes_words(pred$q95)
      ),
      info_icon(
        "This is a 90% prediction interval: the predicted 5th to 95th percentiles of the delay."
      ),
      style = "margin-bottom: 2px;"
    ),
    
    p(
      "Estimated to cover about 90% of cases; your flight could still fall outside this range.",
      style = small
    ),
    
    if (holiday != "No") {
      p(
        paste0(
          "Note: this date is in a holiday period (",
          holiday,
          "). Holiday delays vary a lot from year to year, so delays may be longer than predicted."
        ),
        style = "color: #B45309;"
      )
    },
    
    if (disagree) {
      p(
        sprintf(
          "The on-time chance and estimated %s above disagree for this flight. Please treat these results with caution.",
          noun
        ),
        style = "color: #B45309;"
      )
    }
  )
}

interval_plot <- function(pred, label) {
  
  ggplot(pred) +
    geom_vline(xintercept = 0, colour = "grey55") +
    geom_vline(
      xintercept = 15,
      linetype = 2,
      colour = "#C0392B"
    ) +
    annotate(
      "text",
      x = 0,
      y = 1.62,
      label = "on schedule",
      colour = "grey35",
      hjust = 1.05,
      size = 3.8
    ) +
    annotate(
      "text",
      x = 15,
      y = 1.62,
      label = "15 min late",
      colour = "#C0392B",
      hjust = -0.05,
      size = 3.8
    ) +
    geom_segment(
      aes(x = q05, xend = q95, y = 1, yend = 1),
      linewidth = 9,
      colour = "#9DBBE0",
      lineend = "round"
    ) +
    geom_point(
      aes(x = q05, y = 1),
      size = 3,
      colour = "#2463A6"
    ) +
    geom_point(
      aes(x = q95, y = 1),
      size = 3,
      colour = "#2463A6"
    ) +
    geom_point(
      aes(x = q50, y = 1),
      size = 6,
      colour = "#183153"
    ) +
    annotate(
      "label",
      x = pred$q50,
      y = 1.32,
      label = paste(
        "Estimated:",
        minutes_words(pred$q50)
      ),
      size = 4.2,
      fontface = "bold",
      colour = "#183153",
      label.size = 0
    ) +
    annotate(
      "text",
      x = pred$q05,
      y = 0.66,
      label = minutes_words(pred$q05),
      size = 3.9,
      colour = "#2463A6"
    ) +
    annotate(
      "text",
      x = pred$q95,
      y = 0.66,
      label = minutes_words(pred$q95),
      size = 3.9,
      colour = "#2463A6"
    ) +
    scale_x_continuous(
      expand = expansion(mult = 0.08)
    ) +
    scale_y_continuous(
      NULL,
      breaks = NULL,
      limits = c(0.5, 1.7)
    ) +
    labs(
      x = paste(
        label,
        "delay in minutes (negative = early). Blue bar: likely range (about 90% of cases)"
      )
    ) +
    theme_minimal(base_size = 13) +
    theme(panel.grid.minor = element_blank())
}

interval_plotly <- function(pred, label) {
  
  x_range <- range(c(pred$q05, pred$q95, 0, 15))
  pad <- 0.08 * diff(x_range)
  
  vline <- function(x, colour, dash) {
    list(
      type = "line",
      x0 = x,
      x1 = x,
      y0 = 0.5,
      y1 = 1.7,
      yref = "y",
      line = list(
        color = colour,
        dash = dash,
        width = 1.5
      )
    )
  }
  
  note <- function(
    x,
    y,
    text,
    colour,
    xanchor = "center",
    size = 13,
    bold = FALSE
  ) {
    
    list(
      x = x,
      y = y,
      text = if (bold) {
        paste0("<b>", text, "</b>")
      } else {
        text
      },
      showarrow = FALSE,
      xanchor = xanchor,
      font = list(
        color = colour,
        size = size
      )
    )
  }
  
  ing <- if (label == "Departure") {
    "departing"
  } else {
    "arriving"
  }
  
  hover <- c(
    sprintf(
      "<b>%s</b><br>About a 5%% chance of %s earlier than this",
      minutes_words(pred$q05),
      ing
    ),
    sprintf(
      "<b>Estimated: %s</b><br>About a 50%% chance of %s earlier, 50%% later",
      minutes_words(pred$q50),
      ing
    ),
    sprintf(
      "<b>%s</b><br>About a 5%% chance of %s later than this",
      minutes_words(pred$q95),
      ing
    )
  )
  
  grid <- seq(
    ceiling(pred$q05),
    floor(pred$q95),
    by = 1
  )
  
  grid <- grid[
    !grid %in% round(c(
      pred$q05,
      pred$q50,
      pred$q95
    ))
  ]
  
  bar <- list(
    type = "line",
    x0 = pred$q05,
    x1 = pred$q95,
    y0 = 1,
    y1 = 1,
    yref = "y",
    layer = "below",
    line = list(
      color = "#9DBBE0",
      width = 18
    )
  )
  
  plot_ly() |>
    add_markers(
      x = grid,
      y = rep(1, length(grid)),
      marker = list(
        size = 14,
        opacity = 0
      ),
      hoverlabel = list(
        bgcolor = "white",
        bordercolor = "#9DBBE0",
        font = list(color = "#183153")
      ),
      hoverinfo = "text",
      text = paste0(
        vapply(grid, minutes_words, character(1)),
        "<br>within the likely range"
      )
    ) |>
    add_markers(
      x = c(pred$q05, pred$q50, pred$q95),
      y = c(1, 1, 1),
      marker = list(
        size = c(11, 20, 11),
        color = c(
          "#2463A6",
          "#183153",
          "#2463A6"
        ),
        line = list(width = 0)
      ),
      hoverlabel = list(
        bgcolor = "#183153",
        font = list(color = "white")
      ),
      hoverinfo = "text",
      text = hover
    ) |>
    layout(
      shapes = list(
        bar,
        vline(0, "grey", "solid"),
        vline(15, "#C0392B", "dash")
      ),
      annotations = list(
        note(
          0, 1.62,
          "on schedule ",
          "grey",
          xanchor = "right"
        ),
        note(
          15, 1.62,
          " 15 min late",
          "#C0392B",
          xanchor = "left"
        ),
        c(
          note(
            pred$q50,
            1.33,
            paste(
              "Estimated:",
              minutes_words(pred$q50)
            ),
            "#183153",
            size = 15,
            bold = TRUE
          ),
          list(bgcolor = "white")
        ),
        note(
          pred$q05,
          0.66,
          minutes_words(pred$q05),
          "#2463A6"
        ),
        note(
          pred$q95,
          0.66,
          minutes_words(pred$q95),
          "#2463A6"
        )
      ),
      xaxis = list(
        title = paste(
          label,
          "delay in minutes (negative = early). Blue bar: likely range (about 90% of cases)"
        ),
        range = c(
          x_range[1] - pad,
          x_range[2] + pad
        ),
        zeroline = FALSE,
        showgrid = FALSE
      ),
      yaxis = list(
        visible = FALSE,
        range = c(0.5, 1.7),
        fixedrange = TRUE
      ),
      showlegend = FALSE,
      hovermode = "closest",
      margin = list(
        t = 10,
        b = 50,
        l = 20,
        r = 20
      )
    ) |>
    config(displayModeBar = FALSE)
}


# ====================================================================
# 3. UI
# ====================================================================

ui <- page_fluid(
  
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#2463A6"
  ),
  
  div(
    style = "padding: 30px 0 20px 0;",
    h1(
      "Flight Info Desk",
      style = "font-weight: 700; color: #183153;"
    ),
    p(
      "Check history, trend and prediction for your flight.",
      style = "color: #64748b; font-size: 16px;"
    )
  ),
  
  card(
    card_header(
      h4(
        "Flight Information",
        style = "margin: 0; font-weight: 600;"
      )
    ),
    
    card_body(
      
      layout_columns(
        selectInput(
          "carrier",
          "Airline Carrier",
          choices = c(
            "American Airlines" = "AA",
            "Delta Air Lines" = "DL",
            "United Airlines" = "UA"
          )
        ),
        
        selectInput(
          "origin",
          "Origin Airport",
          choices = list_of_airports
        ),
        
        selectInput(
          "dest",
          "Destination Airport",
          choices = list_of_airports,
          selected = "LAX"
        ),
        
        col_widths = c(4, 4, 4)
      ),
      
      hr(),
      
      layout_columns(
        dateInput(
          "flight_date",
          "Departure Date",
          value = as.Date("2025-12-15")
        ),
        
        textInput(
          "dep_time",
          "Scheduled Departure (local time at origin, HH:MM)",
          value = "08:30"
        ),
        
        textInput(
          "arr_time",
          "Scheduled Arrival (local time at destination, HH:MM)",
          value = "11:45"
        ),
        
        col_widths = c(4, 4, 4)
      ),
      
      hr(),
      
      h5(
        "ANALYTICAL MODULE",
        style = "font-weight: 700; color: #2463A6;"
      ),
      
      selectInput(
        "analysis_type",
        "Select Analysis",
        choices = c(
          "Flight Cancellation Prediction" = "cancellation",
          "Departure Delay Analysis" = "departure",
          "Arrival Delay Analysis" = "arrival",
          "Taxi Time & Delay Analysis" = "taxi"
        ),
        selected = "cancellation"
      ),
      
      p(
        "Select the type of flight analysis you want to perform.",
        style = "color: #64748b; font-size: 13px;"
      ),
      
      div(
        style = "margin-top: 15px; text-align: center;",
        actionButton(
          "submit",
          "Analyze My Flight",
          class = "btn-primary btn-lg"
        )
      )
    )
  ),
  
  conditionalPanel(
    condition = "output.show_results == true",
    br(),
    uiOutput("analysis_results")
  )
)


# ====================================================================
# 4. SERVER
# ====================================================================

server <- function(input, output, session) {
  
  user_flight_details <- eventReactive(input$submit, {
    dep_hhmm <- parse_hhmm(input$dep_time)
    arr_hhmm <- parse_hhmm(input$arr_time)
    route_row <- NULL
    if (!is.null(data)) {
      route_row <- data %>%
        filter(airline == input$carrier,
               origin == input$origin,
               destination == input$dest) %>%
        summarise(
          scheduled_duration = median(scheduled_duration, na.rm = TRUE),
          distance = median(distance, na.rm = TRUE),
          .groups = "drop"
        )
    }
    dep_min <- ((dep_hhmm %/% 100) * 60 + dep_hhmm %% 100) %% 1440
    arr_min <- ((arr_hhmm %/% 100) * 60 + arr_hhmm %% 100) %% 1440
    route_duration <- if (!is.null(route_row) && is.finite(route_row$scheduled_duration)) {
      route_row$scheduled_duration
    } else {
      (arr_min - dep_min) %% 1440
    }
    route_distance <- if (!is.null(route_row) && is.finite(route_row$distance)) {
      route_row$distance
    } else {
      1000
    }

    data.frame(
      airline = input$carrier,
      origin = input$origin,
      destination = input$dest,
      flight_date = if (length(input$flight_date) == 1) {
        input$flight_date
      } else {
        as.Date(NA)
      },
      dep_time = input$dep_time,
      arr_time = input$arr_time,
      scheduled_departure_time = dep_hhmm,
      scheduled_arrival_time = arr_hhmm,
      scheduled_duration = route_duration,
      distance = route_distance,
      origin_hub = input$origin %in% hub_lookup[[input$carrier]],
      destination_hub = input$dest %in% hub_lookup[[input$carrier]],
      analysis_type = input$analysis_type,
      stringsAsFactors = FALSE
    )
  })
  
  # ------------------------------------------------------------------
  # 01. Cancellation prediction
  # ------------------------------------------------------------------
  
  output$cancellation_prediction_ui <- renderUI({
    
    req(user_flight_details())
    
    details <- user_flight_details()
    
    validate(
      need(
        !is.null(cancellation_bundle),
        "Saved holiday-aware cancellation model not found in models/."
      ),
      need(
        is.function(cancellation_bundle$predict),
        "The saved cancellation bundle is missing its prediction function."
      ),
      
      need(
        details$origin != details$destination,
        "Please select different Origin and Destination Airports."
      ),
      
      need(
        !is.na(details$flight_date),
        "Please enter a valid departure date."
      ),
      
      need(
        !is.na(parse_hhmm(details$dep_time)),
        "Please enter departure time as HH:MM."
      ),
      
      need(
        !is.na(parse_hhmm(details$arr_time)),
        "Please enter arrival time as HH:MM."
      )
    )
    
    model_input <- details %>% transmute(
      date = as.Date(flight_date), airline, origin, destination,
      scheduled_departure_time, scheduled_arrival_time,
      scheduled_duration, distance, origin_hub, destination_hub
    )
    prediction <- cancellation_bundle$predict(model_input)
    prob <- prediction$cancellation_probability[[1]]
    thresh <- cancellation_bundle$threshold
    is_high_risk <- prediction$cancellation_flag[[1]] == 1L
    
    badge_style <- if (is_high_risk) {
      
      paste(
        "background-color: #FEE2E2;",
        "color: #B91C1C;",
        "padding: 4px 10px;",
        "border-radius: 6px;",
        "font-weight: 600;"
      )
      
    } else {
      
      paste(
        "background-color: #DCFCE7;",
        "color: #15803D;",
        "padding: 4px 10px;",
        "border-radius: 6px;",
        "font-weight: 600;"
      )
    }
    
    tagList(
      
      h4(
        sprintf(
          "Cancellation Risk: %.2f%%",
          prob * 100
        ),
        style = "margin-bottom: 8px;"
      ),
      
      p(
        span(
          if (is_high_risk) {
            "Elevated Risk (Above selected threshold)"
          } else {
            "Below selected threshold"
          },
          style = badge_style
        )
      ),
      
      p(
        sprintf(
          "Calibration F1 threshold: %.3f",
          thresh
        ),
        style = paste(
          "color: #64748b;",
          "font-size: 13px;",
          "margin-top: 8px;"
        )
      )
    )
  })
  
  output$cancellation_metrics_table <- renderTable({
    
    validate(
      need(
        !is.null(cancellation_metrics_df),
        "Validation metrics are missing from the saved cancellation bundle."
      )
    )
    cancellation_metrics_df
  })
  output$cancellation_importance_plot <- renderPlot({
    
    validate(
      need(
        !is.null(cancellation_imp_plot),
        "Feature importance is missing from the saved cancellation model."
      )
    )
    cancellation_imp_plot
  })
  
  
  # ------------------------------------------------------------------
  # 02 & 03. Departure and Arrival Predictions
  # ------------------------------------------------------------------
  
  flight_row <- reactive({
    
    details <- user_flight_details()
    
    dep_hhmm <- parse_hhmm(details$dep_time)
    arr_hhmm <- parse_hhmm(details$arr_time)
    
    validate(
      need(
        !is.na(details$flight_date),
        "Please choose a departure date."
      ),
      
      need(
        details$origin != details$destination,
        "Please choose different origin and destination airports."
      ),
      
      need(
        !is.na(dep_hhmm),
        "Please enter the scheduled departure time as HH:MM, e.g. 08:30."
      ),
      
      need(
        !is.na(arr_hhmm),
        "Please enter the scheduled arrival time as HH:MM, e.g. 11:45."
      )
    )
    
    make_flight_row(
      details$airline,
      details$origin,
      details$destination,
      as.Date(details$flight_date),
      dep_hhmm,
      arr_hhmm
    )
  })
  
  dep_pred <- reactive(
    predict_saved(dep_models, flight_row())
  )
  
  arr_pred <- reactive(
    predict_saved(arrival_models, flight_row())
  )
  
  output$departure_prediction <- renderUI(
    prediction_ui(
      dep_pred(),
      "depart",
      as.character(flight_row()$holiday_period),
      flight_label(user_flight_details())
    )
  )
  
  output$departure_plot_ui <- renderUI(
    if (interactive_plots) {
      plotlyOutput(
        "departure_plotly",
        height = "240px"
      )
    } else {
      plotOutput(
        "departure_static",
        height = "240px"
      )
    }
  )
  
  output$departure_plotly <- renderPlotly(
    interval_plotly(
      dep_pred(),
      "Departure"
    )
  )
  
  output$departure_static <- renderPlot(
    interval_plot(
      dep_pred(),
      "Departure"
    )
  )
  
  output$arrival_prediction <- renderUI(
    prediction_ui(
      arr_pred(),
      "arrive",
      as.character(flight_row()$holiday_period),
      flight_label(user_flight_details())
    )
  )
  
  output$arrival_plot_ui <- renderUI(
    if (interactive_plots) {
      plotlyOutput(
        "arrival_plotly",
        height = "240px"
      )
    } else {
      plotOutput(
        "arrival_static",
        height = "240px"
      )
    }
  )
  
  output$arrival_plotly <- renderPlotly(
    interval_plotly(
      arr_pred(),
      "Arrival"
    )
  )
  
  output$arrival_static <- renderPlot(
    interval_plot(
      arr_pred(),
      "Arrival"
    )
  )
  
  
  # ------------------------------------------------------------------
  # 04. Taxi Time & Delay Analysis
  # ------------------------------------------------------------------
  
  taxi_bundle <- reactive({
    
    validate(
      need(
        !is.null(taxi_clean),
        "Flight dataset (data.csv) not found."
      )
    )
    
    details <- user_flight_details()
    
    validate(
      need(
        details$origin != details$destination,
        "Please select different Origin and Destination Airports."
      )
    )
    
    key_exact <- paste(
      details$airline,
      details$origin,
      details$destination,
      sep = "_"
    )
    
    if (exists(key_exact, envir = taxi_cache)) {
      return(get(key_exact, envir = taxi_cache))
    }
    
    sub <- taxi_clean %>%
      filter(
        airline == details$airline,
        origin == details$origin,
        destination == details$destination
      )
    
    if (nrow(sub) >= 50) {
      
      res <- compute_taxi_bundle(
        sub,
        sprintf(
          "%s flights from %s to %s (n = %s)",
          details$airline,
          details$origin,
          details$destination,
          format(nrow(sub), big.mark = ",")
        )
      )
      
      assign(key_exact, res, envir = taxi_cache)
      
      return(res)
    }
    
    key_pair <- paste(
      "ALL",
      details$origin,
      details$destination,
      sep = "_"
    )
    
    if (exists(key_pair, envir = taxi_cache)) {
      return(get(key_pair, envir = taxi_cache))
    }
    
    sub_pair <- taxi_clean %>%
      filter(
        origin == details$origin,
        destination == details$destination
      )
    
    if (nrow(sub_pair) >= 50) {
      
      res <- compute_taxi_bundle(
        sub_pair,
        sprintf(
          "All carriers from %s to %s (n = %s)",
          details$origin,
          details$destination,
          format(nrow(sub_pair), big.mark = ",")
        )
      )
      
      assign(key_pair, res, envir = taxi_cache)
      
      return(res)
    }
    
    get("ALL", envir = taxi_cache)
  })
  
  output$taxi_scope_header <- renderUI({
    
    p(
      strong("Analysis Scope: "),
      taxi_bundle()$scope,
      style = "color: #2463A6; margin-bottom: 10px;"
    )
  })
  
  output$taxi_out_delay_plot <- renderPlot({
    
    ggplot(
      taxi_bundle()$out_sum,
      aes(
        x = taxi_out_group,
        y = departure_delay_rate
      )
    ) +
      geom_col(
        fill = "#2463A6",
        width = 0.7
      ) +
      geom_text(
        aes(
          label = paste0(
            round(departure_delay_rate, 1),
            "%"
          )
        ),
        vjust = -0.5,
        size = 3.5
      ) +
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.15))
      ) +
      labs(
        title = "Departure Delay Rate by Taxi-Out Time",
        subtitle = "Percentage of flights departing >15 minutes late",
        x = "Taxi-Out Time (minutes)",
        y = "Departure Delay Rate (%)"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank()
      )
  })
  
  output$taxi_in_delay_plot <- renderPlot({
    
    ggplot(
      taxi_bundle()$in_sum,
      aes(
        x = taxi_in_group,
        y = arrival_delay_rate
      )
    ) +
      geom_col(
        fill = "#D97706",
        width = 0.7
      ) +
      geom_text(
        aes(
          label = paste0(
            round(arrival_delay_rate, 1),
            "%"
          )
        ),
        vjust = -0.5,
        size = 3.5
      ) +
      scale_y_continuous(
        expand = expansion(mult = c(0, 0.15))
      ) +
      labs(
        title = "Arrival Delay Rate by Taxi-In Time",
        subtitle = "Percentage of flights arriving >15 minutes late",
        x = "Taxi-In Time (minutes)",
        y = "Arrival Delay Rate (%)"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank()
      )
  })
  
  output$taxi_summary_table <- renderTable({
    taxi_bundle()$stats_tbl
  })
  
  output$taxi_uncertainty_table <- renderTable({
    taxi_bundle()$lm_tbl
  })
  
  output$taxi_fit_table <- renderTable({
    taxi_bundle()$fit_tbl
  })
  
  
  # ------------------------------------------------------------------
  # Results Panel Visibility & Dynamic Layout
  # ------------------------------------------------------------------
  
  results_visible <- reactiveVal(FALSE)
  
  observeEvent(input$submit, {
    results_visible(TRUE)
  })
  
  output$show_results <- reactive({
    results_visible()
  })
  
  outputOptions(
    output,
    "show_results",
    suspendWhenHidden = FALSE
  )
  
  output$analysis_results <- renderUI({
    
    req(user_flight_details())
    
    switch(
      user_flight_details()$analysis_type,
      
      # ..............................................................
      # Cancellation
      # ..............................................................
      
      cancellation = tagList(
        
        layout_columns(
          card(
            card_header(
              "01 | Holiday-Aware Cancellation Prediction"
            ),
            
            card_body(
              uiOutput("cancellation_prediction_ui"),
              p(
                "Uses the saved holiday-aware XGBoost model and its calibration threshold.",
                style = "color: #64748b; font-size: 13px;"
              )
            )
          ),
          col_widths = 12
        ),
        
        br(),
        
        layout_columns(
          
          card(
            card_header("Top Cancellation Predictors"),
            
            card_body(
              plotOutput(
                "cancellation_importance_plot",
                height = "280px"
              )
            )
          ),
          
          card(
            card_header("Forward Validation Metrics"),
            
            card_body(
              tableOutput("cancellation_metrics_table")
            )
          ),
          
          col_widths = c(7, 5)
        ),
        
        br()
      ),
      
      # ..............................................................
      # Departure
      # ..............................................................
      
      departure = tagList(
        
        card(
          card_header("02 | Departure Performance"),
          
          card_body(
            uiOutput("departure_prediction")
          )
        ),
        
        br(),
        
        card(
          card_header("Departure Prediction Uncertainty"),
          
          card_body(
            uiOutput("departure_plot_ui")
          )
        )
      ),
      
      # ..............................................................
      # Arrival
      # ..............................................................
      
      arrival = tagList(
        
        card(
          card_header("03 | Arrival Performance"),
          
          card_body(
            uiOutput("arrival_prediction")
          )
        ),
        
        br(),
        
        card(
          card_header("Arrival Prediction Uncertainty"),
          
          card_body(
            uiOutput("arrival_plot_ui")
          )
        )
      ),
      
      # ..............................................................
      # Taxi
      # ..............................................................
      
      taxi = tagList(
        
        card(
          card_header("04 | Taxi Time & Delay Diagnostics"),
          
          card_body(
            
            uiOutput("taxi_scope_header"),
            
            layout_columns(
              plotOutput(
                "taxi_out_delay_plot",
                height = "280px"
              ),
              
              plotOutput(
                "taxi_in_delay_plot",
                height = "280px"
              ),
              
              col_widths = c(6, 6)
            ),
            
            hr(),
            
            h5(
              "Taxi Duration Summary Statistics",
              style = "font-weight: 600;"
            ),
            
            tableOutput("taxi_summary_table")
          )
        ),
        
        br(),
        
        card(
          card_header(
            "Multiple Linear Regression: Taxi Duration vs. Flight Delays"
          ),
          
          card_body(
            
            p(
              paste(
                "Estimated delay change (in minutes) per additional minute of",
                "taxi-out or taxi-in time, with 95% confidence intervals:"
              ),
              style = "color: #64748b; font-size: 13px;"
            ),
            
            h6("Regression Coefficients", style = "font-weight: 600; margin-top: 10px;"),
            tableOutput("taxi_uncertainty_table"),
            
            hr(),
            
            h6("Model Fit Statistics", style = "font-weight: 600;"),
            tableOutput("taxi_fit_table")
          )
        )
      )
    )
  })
}

shinyApp(
  ui = ui,
  server = server
)
