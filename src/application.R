library(shiny)
library(ggplot2)
library(tidyverse)
library(readr)
library(bslib)
library(plotly)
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
model_dir_candidates <- model_dir_candidates[dir.exists(model_dir_candidates)]
model_files <- lapply(
  model_dir_candidates,
  function(path) c(
    departure = file.path(path, "departure_models.rds"),
    arrival = file.path(path, "arrival_models.rds")
  )
)
complete_model_set <- vapply(
  model_files,
  function(paths) all(file.exists(paths)),
  logical(1)
)

if (!any(complete_model_set)) {
  stop(
    "Could not find departure_models.rds and arrival_models.rds. Checked: ",
    paste(unlist(model_files), collapse = ", ")
  )
}

selected_model_paths <- model_files[[which(complete_model_set)[1]]]
dep_model_path <- unname(selected_model_paths[["departure"]])
arr_model_path <- unname(selected_model_paths[["arrival"]])
model_dir <- dirname(dep_model_path)

dep_models <- readRDS(dep_model_path)
arrival_models <- readRDS(arr_model_path)

# --------------------------------------------------------------------
# Cancellation model: logistic regression saved by cancellation_model.Rmd
# (coefficients and a date-clustered covariance matrix; no data inside).
# --------------------------------------------------------------------
cancel_model_path <- file.path(model_dir, "cancellation_models.rds")
cancel_models <- if (file.exists(cancel_model_path)) readRDS(cancel_model_path) else NULL

taxi_model_path_candidates <- c(
  file.path(model_dir, "taxi_models.rds"),
  "src/models/taxi_models.rds",
  "../src/models/taxi_models.rds"
)
taxi_model_path_candidates <- taxi_model_path_candidates[file.exists(taxi_model_path_candidates)]
taxi_models <- if (length(taxi_model_path_candidates)) readRDS(taxi_model_path_candidates[1]) else NULL

# Average cancellation rate over all flights in the data, shown for context.
cancel_average <- if (!is.null(data)) mean(data$cancelled == 1, na.rm = TRUE) else NA_real_

# Precompute taxi tables once at startup.
if (!is.null(data)) {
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
    
    list(
      n = nrow(df),
      scope = scope_label,
      out_sum = out_sum,
      in_sum = in_sum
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
  
  taxi_clean <- NULL
  taxi_cache <- NULL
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

# Predict 5th, 50th, and 95th percentiles from saved taxi quantile models
predict_taxi_quantiles <- function(mod, newdata) {
  model_terms <- mod$terms
  class(model_terms) <- "terms"
  mf <- stats::model.frame(model_terms, newdata, xlev = mod$xlevels)
  X  <- stats::model.matrix(model_terms, mf)
  missing_cols <- setdiff(rownames(mod$coef), colnames(X))
  if (length(missing_cols)) {
    stop("Taxi prediction is missing model columns: ", paste(missing_cols, collapse = ", "))
  }
  X <- X[, rownames(mod$coef), drop = FALSE]
  q  <- unname(t(apply(as.matrix(X %*% mod$coef), 1, sort)))
  tibble(
    q05 = pmax(1, q[, 1]),
    q50 = pmax(1, q[, 2]),
    q95 = pmax(1, q[, 3])
  )
}

make_taxi_flight_row <- function(details) {
  dep_hhmm <- parse_hhmm(details$dep_time)
  arr_hhmm <- parse_hhmm(details$arr_time)
  validate(
    need(!is.na(dep_hhmm), "Enter a valid departure time before estimating taxi times."),
    need(!is.na(arr_hhmm), "Enter a valid arrival time before estimating taxi times.")
  )
  dep_hour <- to_hour(dep_hhmm)
  arr_hour <- to_hour(arr_hhmm)

  tibble(
    airline = as.character(details$airline),
    origin = as.character(details$origin),
    destination = as.character(details$destination),
    origin_hub = details$origin %in% hub_lookup[[details$airline]],
    destination_hub = details$destination %in% hub_lookup[[details$airline]],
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

# Estimate probability of abnormally long taxi time from the 5th/50th/95th quantiles
prob_taxi_exceeds <- function(q05, q50, q95, threshold) {
  z95 <- qnorm(0.95)
  q05 <- max(q05, 0.5)
  q50 <- max(q50, q05 + 0.1)
  q95 <- max(q95, q50 + 0.1)
  sigma <- if (threshold >= q50) (log(q95) - log(q50)) / z95 else (log(q50) - log(q05)) / z95
  1 - pnorm((log(threshold) - log(q50)) / sigma)
}

# Match predicted median to the duration bins used in taxi_clean
taxi_bin_for <- function(minutes) {
  as.character(cut(
    minutes,
    breaks = c(-Inf, 5, 10, 15, 20, 30, 45, 60, Inf),
    labels = c("0-5", "5-10", "10-15", "15-20", "20-30", "30-45", "45-60", "60+"),
    right = FALSE
  ))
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
# 2b. HELPERS FOR THE NEW LAYOUT
# ====================================================================

airport_names <- c(
  ATL = "Atlanta", DFW = "Dallas-Fort Worth", ORD = "Chicago O'Hare",
  DEN = "Denver", LAX = "Los Angeles", JFK = "New York JFK",
  MCO = "Orlando", LAS = "Las Vegas", MIA = "Miami", SFO = "San Francisco"
)
airport_choices <- setNames(names(airport_names), paste(names(airport_names), airport_names))

airline_names <- c(AA = "American Airlines", DL = "Delta Air Lines", UA = "United Airlines")

holiday_labels <- c(
  "Labor Day"           = "Labor Day",
  "Thanksgiving before" = "Thanksgiving period",
  "Thanksgiving after"  = "Thanksgiving period",
  "Christmas before"    = "Christmas period",
  "Christmas after"     = "Christmas period"
)

hhmm_text <- function(x) sprintf("%02d:%02d", x %/% 100, x %% 100)

# Probability of cancellation with a 95% confidence interval.
predict_cancel <- function(mod, newdata) {
  mf  <- model.frame(mod$terms, newdata, xlev = mod$xlevels)
  X   <- model.matrix(mod$terms, mf, contrasts.arg = mod$contrasts)
  eta <- unname(drop(X %*% mod$coef_prob))
  se  <- sqrt(rowSums((X %*% mod$vcov_prob) * X))
  tibble(
    p_cancel = plogis(eta),
    p_low    = plogis(eta - qnorm(0.975) * se),
    p_high   = plogis(eta + qnorm(0.975) * se)
  )
}

pct_text <- function(p) {
  sprintf("%.1f%%", 100 * p)
}

big_number <- function(text) {
  div(text, class = "big-number")
}

small_text <- function(...) {
  p(..., class = "small-muted")
}

# Departure or arrival tab: two headline numbers, a caution line, the
# interval plot and a collapsible explanation.
outcome_panel_ui <- function(pred, verb, plot_ui_id) {

  noun <- if (verb == "depart") "departure" else "arrival"
  ing  <- if (verb == "depart") "departing" else "arriving"

  disagree <- (pred$p_on_time < 0.5 & pred$q50 < 15) |
    (pred$p_on_time > 0.5 & pred$q50 >= 15)

  tagList(
    layout_columns(
      col_widths = c(6, 6),
      div(
        class = "headline-block",
        h5(sprintf("Chance of %s on time", ing)),
        big_number(sprintf("%.0f%%", 100 * pred$p_on_time)),
        small_text(
          HTML(sprintf("Estimated range: %.0f%%&ndash;%.0f%%", 100 * pred$p_low, 100 * pred$p_high)),
          info_icon("This is a 95% confidence interval for the estimated on-time probability.")
        ),
        small_text("On time = less than 15 min late")
      ),
      div(
        class = "headline-block headline-right",
        h5(paste("Estimated", noun)),
        div({ w <- estimate_words(pred$q50); paste0(toupper(substr(w, 1, 1)), substring(w, 2)) }, class = "big-text"),
        small_text(
          sprintf("Likely range: %s to %s", minutes_words(pred$q05), minutes_words(pred$q95)),
          info_icon("This is a 90% prediction interval: the predicted 5th to 95th percentiles of the delay.")
        )
      )
    ),

    if (disagree) {
      p(
        class = "caution-text",
        "Results less certain for this flight",
        info_icon(sprintf(
          "The on-time chance and the estimated %s point in different directions for this flight, so treat both with caution.",
          noun
        ))
      )
    },

    hr(),
    h5(sprintf("How much could %s vary?", noun)),
    uiOutput(plot_ui_id),

    accordion(
      open = FALSE,
      accordion_panel(
        "How to interpret these estimates",
        icon = icon("circle-question"),
        tags$ul(
          tags$li(sprintf(
            "Chance of %s on time: the estimated probability that the flight %ss less than 15 minutes after its scheduled time. The range next to it is a 95%% confidence interval: it shows how precisely we estimate this chance, not where your flight will land.",
            ing, verb
          )),
          tags$li(sprintf(
            "Estimated %s: the predicted median, so about half of similar flights %s earlier and half later.",
            noun, verb
          )),
          tags$li(sprintf(
            "Likely range: the predicted 5th to 95th percentiles of the delay. About 90%% of similar flights %s within it, but individual flights can fall outside, especially on days with bad weather.",
            verb
          )),
          tags$li("These are estimates from flights in September to December of 2023 to 2025, not live flight status.")
        )
      )
    )
  )
}

# Predict all 24 departure-hour options while preserving the user's flight date
# and scheduled block duration. The arrival clock wraps past midnight as needed.
sweep_24h_predictions <- function(details) {
  dep_hhmm <- parse_hhmm(details$dep_time)
  arr_hhmm <- parse_hhmm(details$arr_time)
  validate(
    need(!is.na(dep_hhmm), "Enter a valid departure time to compare hours."),
    need(!is.na(arr_hhmm), "Enter a valid arrival time to compare hours."),
    need(!is.na(as.Date(details$flight_date)), "Choose a flight date to compare hours.")
  )

  dep_hour <- to_hour(dep_hhmm)
  arr_hour <- to_hour(arr_hhmm)
  block_duration <- (arr_hour - dep_hour) %% 24
  if (block_duration == 0) block_duration <- 2.5

  hours <- 0:23
  grid_df <- bind_rows(lapply(hours, function(hour) {
    make_flight_row(
      details$airline,
      details$origin,
      details$destination,
      as.Date(details$flight_date),
      hour * 100,
      ((hour + block_duration) %% 24) * 100
    )
  }))

  dep <- predict_saved(dep_models, grid_df)
  arr <- predict_saved(arrival_models, grid_df)
  cancel <- if (!is.null(cancel_models)) {
    predict_cancel(cancel_models, grid_df)$p_cancel
  } else {
    rep(NA_real_, length(hours))
  }

  tibble(
    hour = hours,
    time_label = sprintf("%02d:00", hours),
    dep_p_on_time = dep$p_on_time,
    dep_q50 = dep$q50,
    arr_p_on_time = arr$p_on_time,
    arr_q50 = arr$q50,
    arr_q05 = arr$q05,
    arr_q95 = arr$q95,
    p_cancel = cancel
  )
}

time_of_day_plotly <- function(pred, selected_hour) {
  daytime <- pred %>% filter(hour >= 5, hour <= 22)
  best_pool <- if (nrow(daytime)) daytime else pred
  best_row <- best_pool[which.max(best_pool$arr_p_on_time), , drop = FALSE]
  selected_row <- pred[pred$hour == selected_hour, , drop = FALSE]

  hover <- sprintf(
    paste0(
      "<b>Departure Time: %s</b>",
      "<br>On-Time Arrival Chance: %.1f%%",
      "<br>Estimated Arrival Delay: %s",
      "<br>On-Time Departure Chance: %.1f%%",
      "<br>Cancellation Risk: %s"
    ),
    pred$time_label,
    100 * pred$arr_p_on_time,
    vapply(pred$arr_q50, minutes_words, character(1)),
    100 * pred$dep_p_on_time,
    ifelse(is.finite(pred$p_cancel), pct_text(pred$p_cancel), "Unavailable")
  )

  plot_ly(pred, x = ~hour) |>
    add_trace(
      y = ~I(100 * arr_p_on_time),
      type = "scatter", mode = "lines+markers", name = "On-time arrival",
      line = list(color = "#2463A6", width = 3, shape = "spline"),
      fill = "tozeroy", fillcolor = "rgba(36, 99, 166, 0.12)",
      text = hover, hoverinfo = "text"
    ) |>
    add_markers(
      x = selected_row$hour, y = 100 * selected_row$arr_p_on_time,
      name = "Your flight", marker = list(size = 13, color = "#183153", symbol = "diamond"),
      text = hover[selected_row$hour + 1], hoverinfo = "text"
    ) |>
    add_markers(
      x = best_row$hour, y = 100 * best_row$arr_p_on_time,
      name = "Best window", marker = list(size = 14, color = "#15803D", symbol = "star"),
      text = hover[best_row$hour + 1], hoverinfo = "text"
    ) |>
    layout(
      xaxis = list(
        title = "Departure time",
        tickmode = "array", tickvals = 0:23, ticktext = pred$time_label,
        range = c(-0.5, 23.5), gridcolor = "#f1f5f9"
      ),
      yaxis = list(title = "On-Time Arrival Probability (%)", rangemode = "tozero", gridcolor = "#f1f5f9"),
      shapes = list(list(
        type = "line", x0 = selected_hour, x1 = selected_hour,
        y0 = 0, y1 = 1, yref = "paper",
        line = list(color = "#183153", dash = "dash", width = 1.5)
      )),
      annotations = list(
        list(x = selected_hour, y = 1, yref = "paper", text = "Your flight", showarrow = FALSE,
             yanchor = "bottom", font = list(color = "#183153")),
        list(x = best_row$hour, y = 100 * best_row$arr_p_on_time, text = "Best window",
             showarrow = TRUE, arrowhead = 2, ax = 0, ay = -35, font = list(color = "#15803D"))
      ),
      hovermode = "closest", showlegend = FALSE,
      margin = list(t = 35, b = 55, l = 55, r = 20)
    ) |>
    config(displayModeBar = FALSE)
}

# Interactive plot: this flight's cancellation probability and its 95%
# confidence interval, compared with the average over all flights. Same
# style as the departure and arrival plots.
cancel_plotly <- function(pred, average) {

  p  <- 100 * pred$p_cancel
  lo <- 100 * pred$p_low
  hi <- 100 * pred$p_high
  avg <- 100 * average
  fmt <- function(x) sprintf("%.1f%%", x)

  x_max <- max(hi, if (is.finite(avg)) avg else 0) * 1.25
  grid <- seq(lo, hi, length.out = 40)
  # leave out points next to the dots, so their own hover labels show there
  grid <- grid[abs(grid - p) > 0.03 * (hi - lo) + 0.004 * x_max & abs(grid - lo) > 0.004 * x_max & abs(grid - hi) > 0.004 * x_max]

  shapes <- list(list(
    type = "line", x0 = lo, x1 = hi, y0 = 1, y1 = 1, yref = "y", layer = "below",
    line = list(color = "#F5B7B1", width = 18)
  ))
  notes <- list(
    list(x = p, y = 1.33, text = paste0("<b>Estimated: ", fmt(p), "</b>"), showarrow = FALSE,
         font = list(color = "#7F1D1D", size = 15), bgcolor = "white"),
    list(x = lo, y = 0.66, text = fmt(lo), showarrow = FALSE, font = list(color = "#B91C1C", size = 13)),
    list(x = hi, y = 0.66, text = fmt(hi), showarrow = FALSE, font = list(color = "#B91C1C", size = 13))
  )
  if (is.finite(avg)) {
    shapes <- c(shapes, list(list(
      type = "line", x0 = avg, x1 = avg, y0 = 0.5, y1 = 1.7, yref = "y",
      line = list(color = "grey", dash = "dash", width = 1.5)
    )))
    notes <- c(notes, list(list(
      x = avg, y = 1.62, text = paste(" average of all flights:", fmt(avg)), showarrow = FALSE,
      xanchor = "left", font = list(color = "grey", size = 13)
    )))
  }

  plot_ly() |>
    add_markers(
      x = grid, y = rep(1, length(grid)),
      marker = list(size = 14, opacity = 0),
      hoverlabel = list(bgcolor = "white", bordercolor = "#F5B7B1", font = list(color = "#7F1D1D")),
      hoverinfo = "text",
      text = "Within the 95% confidence interval<br>for this flight's cancellation chance"
    ) |>
    add_markers(
      x = c(lo, p, hi), y = c(1, 1, 1),
      marker = list(size = c(11, 20, 11), color = c("#B91C1C", "#7F1D1D", "#B91C1C"), line = list(width = 0)),
      hoverlabel = list(bgcolor = "#7F1D1D", font = list(color = "white")),
      hoverinfo = "text",
      text = c(
        sprintf("<b>%s</b><br>Lower end of the 95%% confidence interval", fmt(lo)),
        sprintf("<b>Estimated: %s</b><br>About %d in %d flights like this are cancelled", fmt(p), 1L, as.integer(round(100 / p))),
        sprintf("<b>%s</b><br>Upper end of the 95%% confidence interval", fmt(hi))
      )
    ) |>
    layout(
      shapes = shapes,
      annotations = notes,
      xaxis = list(
        title = "Chance of cancellation (%). Red bar: 95% confidence interval; dashed line: average of all flights",
        range = c(0, x_max), ticksuffix = "%", zeroline = FALSE, showgrid = FALSE
      ),
      yaxis = list(visible = FALSE, range = c(0.5, 1.7), fixedrange = TRUE),
      showlegend = FALSE, hovermode = "closest",
      margin = list(t = 10, b = 50, l = 20, r = 20)
    ) |>
    config(displayModeBar = FALSE)
}


# 1. Interactive 5th-95th percentile range chart for Taxi-Out & Taxi-In
taxi_interval_plotly <- function(pred_out, pred_in, origin, destination,
                                 apt_med_out, apt_med_in) {
  x_max <- max(pred_out$q95, pred_in$q95, apt_med_out, apt_med_in, 32) * 1.12
  
  bars <- list(
    list(type = "line", x0 = pred_out$q05, x1 = pred_out$q95, y0 = 2, y1 = 2, yref = "y",
         layer = "below", line = list(color = "#9DBBE0", width = 18)),
    list(type = "line", x0 = pred_in$q05, x1 = pred_in$q95, y0 = 1, y1 = 1, yref = "y",
         layer = "below", line = list(color = "#9DBBE0", width = 18)),
    list(type = "line", x0 = 30, x1 = 30, y0 = 1.62, y1 = 2.42, yref = "y",
         line = list(color = "#C0392B", dash = "dash", width = 1.4)),
    list(type = "line", x0 = 20, x1 = 20, y0 = 0.62, y1 = 1.42, yref = "y",
         line = list(color = "#C0392B", dash = "dash", width = 1.4))
  )
  
  notes <- list(
    list(x = pred_out$q50, y = 2.33, text = sprintf("<b>Estimated: %.1f min</b>", pred_out$q50),
         showarrow = FALSE, font = list(color = "#183153", size = 14), bgcolor = "white"),
    list(x = pred_out$q05, y = 1.68, text = sprintf("%.0f min", round(pred_out$q05)),
         showarrow = FALSE, font = list(color = "#2463A6", size = 12)),
    list(x = pred_out$q95, y = 1.68, text = sprintf("%.0f min", round(pred_out$q95)),
         showarrow = FALSE, font = list(color = "#2463A6", size = 12)),
    list(x = 30, y = 2.45, text = " 30 min (long taxi-out)",
         showarrow = FALSE, xanchor = "left", font = list(color = "#C0392B", size = 11)),
    list(x = pred_in$q50, y = 1.33, text = sprintf("<b>Estimated: %.1f min</b>", pred_in$q50),
         showarrow = FALSE, font = list(color = "#183153", size = 14), bgcolor = "white"),
    list(x = pred_in$q05, y = 0.68, text = sprintf("%.0f min", round(pred_in$q05)),
         showarrow = FALSE, font = list(color = "#2463A6", size = 12)),
    list(x = pred_in$q95, y = 0.68, text = sprintf("%.0f min", round(pred_in$q95)),
         showarrow = FALSE, font = list(color = "#2463A6", size = 12)),
    list(x = 20, y = 1.45, text = " 20 min (long taxi-in)",
         showarrow = FALSE, xanchor = "left", font = list(color = "#C0392B", size = 11))
  )
  
  plot_ly() |>
    add_markers(
      x = c(pred_out$q05, pred_out$q50, pred_out$q95, pred_in$q05, pred_in$q50, pred_in$q95),
      y = c(2, 2, 2, 1, 1, 1),
      marker = list(size = c(11, 19, 11, 11, 19, 11),
                    color = c("#2463A6", "#183153", "#2463A6", "#2463A6", "#183153", "#2463A6")),
      hoverlabel = list(bgcolor = "#183153", font = list(color = "white")),
      hoverinfo = "text",
      text = c(
        sprintf("<b>%.1f min</b><br>5th percentile at %s", pred_out$q05, origin),
        sprintf("<b>Estimated median: %.1f min</b><br>Typical taxi-out at %s", pred_out$q50, origin),
        sprintf("<b>%.1f min</b><br>95th percentile at %s", pred_out$q95, origin),
        sprintf("<b>%.1f min</b><br>5th percentile at %s", pred_in$q05, destination),
        sprintf("<b>Estimated median: %.1f min</b><br>Typical taxi-in at %s", pred_in$q50, destination),
        sprintf("<b>%.1f min</b><br>95th percentile at %s", pred_in$q95, destination)
      )
    ) |>
    add_markers(
      x = c(apt_med_out, apt_med_in), y = c(2, 1),
      marker = list(symbol = "diamond", size = 11, color = "#D97706",
                    line = list(color = "white", width = 1.5)),
      hoverlabel = list(bgcolor = "#92400E", font = list(color = "white")),
      hoverinfo = "text",
      text = c(
        sprintf("<b>%s airport median: %.0f min</b>", origin, apt_med_out),
        sprintf("<b>%s airport median: %.0f min</b>", destination, apt_med_in)
      )
    ) |>
    layout(
      shapes = bars, annotations = notes,
      xaxis = list(title = "Taxi duration (min). Blue bar: 90% likely range; amber diamond: airport median",
                   range = c(0, x_max), zeroline = FALSE, gridcolor = "#f1f5f9"),
      yaxis = list(tickmode = "array", tickvals = c(1, 2),
                   ticktext = c(sprintf("<b>Taxi-In</b><br>(%s)", destination),
                                sprintf("<b>Taxi-Out</b><br>(%s)", origin)),
                   range = c(0.45, 2.65), fixedrange = TRUE, showgrid = FALSE),
      showlegend = FALSE, hovermode = "closest",
      margin = list(t = 10, b = 50, l = 85, r = 20)
    ) |>
    config(displayModeBar = FALSE)
}

# 2. Interactive historical delay-rate bar chart highlighting your flight's bracket
taxi_delay_bar_plotly <- function(df_sum, group_col, rate_col, active_bin,
                                  title_text, x_label, y_label, base_color) {
  groups <- as.character(df_sum[[group_col]])
  rates  <- df_sum[[rate_col]]
  colors <- ifelse(groups == active_bin, "#B91C1C", base_color)
  
  plot_ly(
    x = factor(groups, levels = groups), y = rates, type = "bar",
    marker = list(color = colors),
    text = sprintf("%.1f%%", rates), textposition = "outside",
    hoverinfo = "text",
    hovertext = sprintf("<b>Taxi: %s min</b><br>Delay rate: <b>%.1f%%</b>%s",
                        groups, rates,
                        ifelse(groups == active_bin, "<br><i>(Your flight's predicted bracket)</i>", ""))
  ) |>
    layout(
      title = list(text = paste0("<b>", title_text, "</b>"), font = list(size = 13, color = "#183153")),
      xaxis = list(title = x_label, showgrid = FALSE),
      yaxis = list(title = y_label, range = c(0, max(rates, na.rm = TRUE) * 1.18), gridcolor = "#f1f5f9"),
      showlegend = FALSE, margin = list(t = 40, b = 45, l = 45, r = 15)
    ) |>
    config(displayModeBar = FALSE)
}





app_css <- "
.big-number { font-size: 3rem; font-weight: 700; color: #2463A6; line-height: 1.1; margin: 4px 0 6px; }
.big-text { font-size: 2.1rem; font-weight: 700; color: #183153; line-height: 1.15; margin: 4px 0 6px; }
.small-muted { color: #64748b; font-size: 14px; margin-bottom: 4px; }
.caution-text { color: #B45309; margin-top: 10px; margin-bottom: 0; }
.headline-right { border-left: 1px solid #e2e8f0; padding-left: 24px; }
.flight-title { font-size: 1.5rem; font-weight: 700; color: #183153; margin: 0; }
.flight-sub { color: #64748b; font-size: 1rem; margin: 2px 0 0; }
.holiday-badge { display: inline-block; background: #FEF3C7; color: #92400E; border-radius: 6px;
                 padding: 2px 10px; font-size: 13px; font-weight: 600; margin-left: 10px; vertical-align: middle; }
.input-error { color: #B91C1C; font-size: 13px; margin-top: -8px; margin-bottom: 8px; }
.app-title { font-weight: 700; color: #183153; margin: 0; }
.app-subtitle { color: #64748b; margin: 0; font-size: 15px; }
.bslib-sidebar-layout > .sidebar { background: #ffffff; }
.nav-underline .nav-link { color: #475569; }
.nav-underline .nav-link.active { color: #2463A6; font-weight: 600; }
.navbar, .bslib-page-title { padding-left: 16px; background-color: #ffffff !important; border-bottom: 1px solid #e2e8f0; }
.bslib-page-title .app-subtitle { color: #64748b !important; }
.bslib-page-title .app-title { color: #183153 !important; }
.risk-pill-low { display: inline-block; background: #DCFCE7; color: #166534; border-radius: 6px; padding: 3px 10px; font-size: 13px; font-weight: 700; }
.risk-pill-mod { display: inline-block; background: #FEF3C7; color: #92400E; border-radius: 6px; padding: 3px 10px; font-size: 13px; font-weight: 700; }
.risk-pill-high { display: inline-block; background: #FEE2E2; color: #991B1B; border-radius: 6px; padding: 3px 10px; font-size: 13px; font-weight: 700; }
.taxi-banner { background: #F8FAFC; border: 1px solid #E2E8F0; border-radius: 10px; padding: 14px 18px; margin-bottom: 16px; }
"


# --------------------------------------------------------------------
# Taxi-Out & Taxi-In Quantile Regression Models, Helpers & CSS
# --------------------------------------------------------------------

taxi_interval_plotly <- function(pred_out, pred_in, origin, destination,
                                 apt_med_out, apt_med_in) {
  x_max <- max(pred_out$q95, pred_in$q95, apt_med_out, apt_med_in, 32) * 1.12
  
  bars <- list(
    list(type = "line", x0 = pred_out$q05, x1 = pred_out$q95, y0 = 2, y1 = 2, yref = "y",
         layer = "below", line = list(color = "#9DBBE0", width = 18)),
    list(type = "line", x0 = pred_in$q05, x1 = pred_in$q95, y0 = 1, y1 = 1, yref = "y",
         layer = "below", line = list(color = "#9DBBE0", width = 18)),
    list(type = "line", x0 = 30, x1 = 30, y0 = 1.62, y1 = 2.42, yref = "y",
         line = list(color = "#C0392B", dash = "dash", width = 1.4)),
    list(type = "line", x0 = 20, x1 = 20, y0 = 0.62, y1 = 1.42, yref = "y",
         line = list(color = "#C0392B", dash = "dash", width = 1.4))
  )
  
  notes <- list(
    list(x = pred_out$q50, y = 2.33, text = sprintf("<b>Estimated: %.1f min</b>", pred_out$q50),
         showarrow = FALSE, font = list(color = "#183153", size = 14), bgcolor = "white"),
    list(x = pred_out$q05, y = 1.68, text = sprintf("%.0f min", round(pred_out$q05)),
         showarrow = FALSE, font = list(color = "#2463A6", size = 12)),
    list(x = pred_out$q95, y = 1.68, text = sprintf("%.0f min", round(pred_out$q95)),
         showarrow = FALSE, font = list(color = "#2463A6", size = 12)),
    list(x = 30, y = 2.45, text = " 30 min (long taxi-out)",
         showarrow = FALSE, xanchor = "left", font = list(color = "#C0392B", size = 11)),
    list(x = pred_in$q50, y = 1.33, text = sprintf("<b>Estimated: %.1f min</b>", pred_in$q50),
         showarrow = FALSE, font = list(color = "#183153", size = 14), bgcolor = "white"),
    list(x = pred_in$q05, y = 0.68, text = sprintf("%.0f min", round(pred_in$q05)),
         showarrow = FALSE, font = list(color = "#2463A6", size = 12)),
    list(x = pred_in$q95, y = 0.68, text = sprintf("%.0f min", round(pred_in$q95)),
         showarrow = FALSE, font = list(color = "#2463A6", size = 12)),
    list(x = 20, y = 1.45, text = " 20 min (long taxi-in)",
         showarrow = FALSE, xanchor = "left", font = list(color = "#C0392B", size = 11))
  )
  
  plot_ly() |>
    add_markers(
      x = c(pred_out$q05, pred_out$q50, pred_out$q95, pred_in$q05, pred_in$q50, pred_in$q95),
      y = c(2, 2, 2, 1, 1, 1),
      marker = list(size = c(11, 19, 11, 11, 19, 11),
                    color = c("#2463A6", "#183153", "#2463A6", "#2463A6", "#183153", "#2463A6")),
      hoverlabel = list(bgcolor = "#183153", font = list(color = "white")),
      hoverinfo = "text",
      text = c(
        sprintf("<b>%.1f min</b><br>5th percentile at %s", pred_out$q05, origin),
        sprintf("<b>Estimated median: %.1f min</b><br>Typical taxi-out at %s", pred_out$q50, origin),
        sprintf("<b>%.1f min</b><br>95th percentile at %s", pred_out$q95, origin),
        sprintf("<b>%.1f min</b><br>5th percentile at %s", pred_in$q05, destination),
        sprintf("<b>Estimated median: %.1f min</b><br>Typical taxi-in at %s", pred_in$q50, destination),
        sprintf("<b>%.1f min</b><br>95th percentile at %s", pred_in$q95, destination)
      )
    ) |>
    add_markers(
      x = c(apt_med_out, apt_med_in), y = c(2, 1),
      marker = list(symbol = "diamond", size = 11, color = "#D97706",
                    line = list(color = "white", width = 1.5)),
      hoverlabel = list(bgcolor = "#92400E", font = list(color = "white")),
      hoverinfo = "text",
      text = c(
        sprintf("<b>%s airport median: %.0f min</b>", origin, apt_med_out),
        sprintf("<b>%s airport median: %.0f min</b>", destination, apt_med_in)
      )
    ) |>
    layout(
      shapes = bars, annotations = notes,
      xaxis = list(title = "Taxi duration (min). Blue bar: 90% likely range; amber diamond: airport median",
                   range = c(0, x_max), zeroline = FALSE, gridcolor = "#f1f5f9"),
      yaxis = list(tickmode = "array", tickvals = c(1, 2),
                   ticktext = c(sprintf("<b>Taxi-In</b><br>(%s)", destination),
                                sprintf("<b>Taxi-Out</b><br>(%s)", origin)),
                   range = c(0.45, 2.65), fixedrange = TRUE, showgrid = FALSE),
      showlegend = FALSE, hovermode = "closest",
      margin = list(t = 10, b = 50, l = 85, r = 20)
    ) |>
    config(displayModeBar = FALSE)
}

app_css <- paste(app_css, "
.risk-pill-low { display: inline-block; background: #DCFCE7; color: #166534; border-radius: 6px; padding: 3px 10px; font-size: 13px; font-weight: 700; }
.risk-pill-mod { display: inline-block; background: #FEF3C7; color: #92400E; border-radius: 6px; padding: 3px 10px; font-size: 13px; font-weight: 700; }
.risk-pill-high { display: inline-block; background: #FEE2E2; color: #991B1B; border-radius: 6px; padding: 3px 10px; font-size: 13px; font-weight: 700; }
.taxi-banner { background: #F8FAFC; border: 1px solid #E2E8F0; border-radius: 10px; padding: 14px 18px; margin-bottom: 16px; }
")




# ====================================================================
# 3. UI
# ====================================================================




ui <- page_sidebar(

  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#2463A6"),

  title = div(
    style = "display: flex; align-items: center; gap: 14px; padding: 6px 0;",
    icon("plane", style = "font-size: 1.8rem; color: #183153;"),
    div(
      h3("Flight Info Desk", class = "app-title"),
      p("Plan your flight with a clearer view of uncertainty", class = "app-subtitle")
    )
  ),

  sidebar = sidebar(
    width = 320,
    tags$head(tags$style(HTML(app_css))),
    h4("Your flight", style = "font-weight: 700; color: #183153;"),
    selectInput("carrier", "Airline", choices = setNames(names(airline_names), airline_names)),
    selectInput("origin", "From", choices = airport_choices, selected = "ATL"),
    selectInput("dest", "To", choices = airport_choices, selected = "LAX"),
    uiOutput("route_error"),
    dateInput("flight_date", "Departure date", value = as.Date("2025-12-15"), format = "M d, yyyy"),
    layout_columns(
      col_widths = c(6, 6),
      textInput("dep_time", "Departure time", value = "08:30", placeholder = "HH:MM"),
      textInput("arr_time", "Arrival time", value = "11:45", placeholder = "HH:MM")
    ),
    uiOutput("time_error"),
    p("Times are local to each airport (HH:MM, 24-hour).", class = "small-muted"),
    actionButton("submit", "Analyze my flight", class = "btn-primary btn-lg w-100"),
    hr(),
    p("Historical estimates, not live flight status.", class = "small-muted")
  ),

  conditionalPanel(
    condition = "output.show_results == true",
    card(card_body(uiOutput("flight_summary"))),
    navset_underline(
      id = "result_tab",
      nav_panel(
        "Cancellation",
        card(card_body(uiOutput("cancellation_prediction_ui")))
      ),
      nav_panel(
        "Departure",
        card(card_body(uiOutput("departure_prediction")))
      ),
      nav_panel(
        "Arrival",
        card(card_body(uiOutput("arrival_prediction")))
      ),
      nav_panel(
        "Taxi time",
        card(card_body(uiOutput("taxi_prediction_ui"))),
        card(
          card_body(
            uiOutput("taxi_scope_header"),
            layout_columns(
              plotOutput("taxi_out_delay_plot", height = "280px"),
              plotOutput("taxi_in_delay_plot", height = "280px"),
              col_widths = c(6, 6)
            )
          )
        )
      ),
      nav_panel(
        "Best time to fly",
        card(card_body(uiOutput("best_time_ui")))
      )
    )
  ),

  conditionalPanel(
    condition = "output.show_results != true",
    card(
      card_body(
        h4("Enter your flight and select Analyze my flight", style = "color: #183153;"),
        p(
          "You will see the chance that your flight leaves and arrives on time, how early or late it is likely to be, its chance of cancellation, and typical taxi times.",
          class = "small-muted"
        )
      )
    )
  )
)


# ====================================================================
# 4. SERVER
# ====================================================================

server <- function(input, output, session) {

  # Inline input checks, shown as soon as the user types.
  output$time_error <- renderUI({
    bad <- c(
      if (is.na(parse_hhmm(input$dep_time))) "departure",
      if (is.na(parse_hhmm(input$arr_time))) "arrival"
    )
    if (length(bad)) {
      div(class = "input-error", sprintf("Enter the %s time as HH:MM, for example 08:30.", paste(bad, collapse = " and ")))
    }
  })

  output$route_error <- renderUI({
    if (identical(input$origin, input$dest)) {
      div(class = "input-error", "Choose different departure and arrival airports.")
    }
  })

  user_flight_details <- eventReactive(input$submit, {
    data.frame(
      airline = input$carrier,
      origin = input$origin,
      destination = input$dest,
      flight_date = if (length(input$flight_date) == 1) input$flight_date else as.Date(NA),
      dep_time = input$dep_time,
      arr_time = input$arr_time,
      stringsAsFactors = FALSE
    )
  })

  flight_row <- reactive({

    details <- user_flight_details()

    dep_hhmm <- parse_hhmm(details$dep_time)
    arr_hhmm <- parse_hhmm(details$arr_time)

    validate(
      need(!is.na(details$flight_date), "Please choose a departure date."),
      need(details$origin != details$destination, "Please choose different departure and arrival airports."),
      need(!is.na(dep_hhmm), "Please enter the departure time as HH:MM, for example 08:30."),
      need(!is.na(arr_hhmm), "Please enter the arrival time as HH:MM, for example 11:45.")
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

  # ------------------------------------------------------------------
  # Flight summary card
  # ------------------------------------------------------------------

  output$flight_summary <- renderUI({
    details <- user_flight_details()
    row <- flight_row()
    holiday <- as.character(row$holiday_period)
    d <- as.Date(details$flight_date)

    tagList(
      p(
        class = "flight-title",
        HTML(sprintf("%s &middot; %s &rarr; %s", details$airline, details$origin, details$destination)),
        if (holiday != "No") {
          bslib::tooltip(
            span(class = "holiday-badge", holiday_labels[[holiday]]),
            "Holiday delays vary a lot from year to year, so delays may be longer than predicted."
          )
        }
      ),
      p(
        class = "flight-sub",
        HTML(sprintf(
          "%s &middot; %s&ndash;%s local time",
          format(d, "%a, %b %d, %Y"),
          hhmm_text(parse_hhmm(details$dep_time)),
          hhmm_text(parse_hhmm(details$arr_time))
        ))
      )
    )
  })

  # ------------------------------------------------------------------
  # Departure and arrival
  # ------------------------------------------------------------------

  dep_pred <- reactive(predict_saved(dep_models, flight_row()))
  arr_pred <- reactive(predict_saved(arrival_models, flight_row()))

  output$departure_prediction <- renderUI(outcome_panel_ui(dep_pred(), "depart", "departure_plot_ui"))
  output$arrival_prediction   <- renderUI(outcome_panel_ui(arr_pred(), "arrive", "arrival_plot_ui"))

  output$departure_plot_ui <- renderUI(
    if (interactive_plots) plotlyOutput("departure_plotly", height = "240px")
    else plotOutput("departure_static", height = "240px")
  )
  output$departure_plotly <- renderPlotly(interval_plotly(dep_pred(), "Departure"))
  output$departure_static <- renderPlot(interval_plot(dep_pred(), "Departure"))

  output$arrival_plot_ui <- renderUI(
    if (interactive_plots) plotlyOutput("arrival_plotly", height = "240px")
    else plotOutput("arrival_static", height = "240px")
  )
  output$arrival_plotly <- renderPlotly(interval_plotly(arr_pred(), "Arrival"))
  output$arrival_static <- renderPlot(interval_plot(arr_pred(), "Arrival"))

  # ------------------------------------------------------------------
  # Cancellation
  # ------------------------------------------------------------------

  cancel_pred <- reactive({
    validate(need(!is.null(cancel_models), "Cancellation model not found in models/cancellation_models.rds."))
    predict_cancel(cancel_models, flight_row())
  })

  output$cancellation_prediction_ui <- renderUI({
    pred <- cancel_pred()
    ratio <- pred$p_cancel / cancel_average
    compare <- if (!is.finite(ratio)) {
      NULL
    } else if (ratio >= 1.15) {
      sprintf("About %.1f times the average for all flights (%.1f%%).", ratio, 100 * cancel_average)
    } else if (ratio <= 0.87) {
      sprintf("Lower than the average for all flights (%.1f%%).", 100 * cancel_average)
    } else {
      sprintf("Close to the average for all flights (%.1f%%).", 100 * cancel_average)
    }

    tagList(
      layout_columns(
        col_widths = c(6, 6),
        div(
          class = "headline-block",
          h5("Chance of cancellation"),
          div(pct_text(pred$p_cancel), class = "big-number", style = "color: #B91C1C;"),
          small_text(
            HTML(sprintf("Estimated range: %s&ndash;%s", pct_text(pred$p_low), pct_text(pred$p_high))),
            info_icon("This is a 95% confidence interval for the estimated cancellation probability.")
          ),
          if (!is.null(compare)) small_text(compare)
        ),
        div(
          class = "headline-block headline-right",
          h5("What drives cancellations"),
          p(
            "Cancellations are rare, and most are caused by weather or major disruptions, such as hurricanes or air-traffic restrictions, that cannot be known when you book.",
            class = "small-muted"
          ),
          p(
            "The estimate reflects the airline, the airports and the scheduled times. Evening flights and flights to or from Dallas-Fort Worth and Orlando had higher cancellation rates.",
            class = "small-muted"
          )
        )
      ),
      hr(),
      h5("This flight compared with the average"),
      plotlyOutput("cancel_plot", height = "240px")
    )
  })

  output$cancel_plot <- renderPlotly(cancel_plotly(cancel_pred(), cancel_average))

  sweep_pred <- reactive({
    sweep_24h_predictions(user_flight_details())
  })

  output$best_time_ui <- renderUI({
    pred <- sweep_pred()
    details <- user_flight_details()
    selected_hour <- to_hour(parse_hhmm(details$dep_time))
    selected_index <- which.min(abs(pred$hour - selected_hour))
    daytime <- pred %>% filter(hour >= 5, hour <= 22)
    best_pool <- if (nrow(daytime)) daytime else pred
    best_index <- which.max(best_pool$arr_p_on_time)
    best <- best_pool[best_index, , drop = FALSE]
    selected <- pred[selected_index, , drop = FALSE]
    gain_pp <- 100 * (best$arr_p_on_time - selected$arr_p_on_time)

    daytime_pool <- pred %>% filter(hour >= 5, hour <= 16)
    best_day <- if (nrow(daytime_pool)) daytime_pool[which.max(daytime_pool$arr_p_on_time), , drop = FALSE] else best
    worst <- pred[which.min(pred$arr_p_on_time), , drop = FALSE]
    swing <- max(pred$arr_p_on_time) - min(pred$arr_p_on_time)

    tagList(
      layout_columns(
        col_widths = c(6, 6),
        div(
          class = "headline-block",
          h5("Your Selected Departure"),
          div(details$dep_time, class = "big-text"),
          big_number(sprintf("%.0f%% on time", 100 * selected$arr_p_on_time)),
          small_text(sprintf("Estimated arrival: %s", minutes_words(selected$arr_q50)))
        ),
        div(
          class = "headline-block headline-right",
          h5("Optimal Departure Window"),
          div(best$time_label, class = "big-text"),
          big_number(sprintf("%.0f%% on time", 100 * best$arr_p_on_time)),
          small_text(sprintf("%.1f percentage-point gain over your selected time", gain_pp))
        )
      ),
      hr(),
      h5("On-time arrival chance by departure hour"),
      plotlyOutput("time_of_day_plot", height = "320px"),
      hr(),
      layout_columns(
        col_widths = c(4, 4, 4),
        small_text(strong("Best daytime option"), br(), best_day$time_label,
                   " — ", sprintf("%.0f%% on time", 100 * best_day$arr_p_on_time)),
        small_text(strong("Lowest on-time window"), br(), worst$time_label,
                   " — ", sprintf("%.0f%% on time", 100 * worst$arr_p_on_time)),
        small_text(strong("Daily swing"), br(), sprintf("%.1f percentage points", 100 * swing),
                   " between the best and worst hours.")
      )
    )
  })

  output$time_of_day_plot <- renderPlotly({
    pred <- sweep_pred()
    selected_hour <- as.integer(to_hour(parse_hhmm(user_flight_details()$dep_time)))
    time_of_day_plotly(pred, selected_hour)
  })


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
  
  taxi_pred <- reactive({
    validate(need(!is.null(taxi_models), "Missing models/taxi_models.rds. Knit taxi_time_new_2.Rmd first."))
    details <- user_flight_details()
    row <- make_taxi_flight_row(details)
    
    pred_out <- predict_taxi_quantiles(taxi_models$taxi_out, row)
    pred_in  <- predict_taxi_quantiles(taxi_models$taxi_in, row)
    
    p_long_out <- prob_taxi_exceeds(pred_out$q05, pred_out$q50, pred_out$q95, threshold = 30)
    p_long_in  <- prob_taxi_exceeds(pred_in$q05,  pred_in$q50,  pred_in$q95,  threshold = 20)
    p_any_long <- 1 - (1 - p_long_out) * (1 - p_long_in)
    
    list(
      origin = details$origin,
      destination = details$destination,
      out = pred_out,
      in_pred = pred_in,
      p_long_out = p_long_out,
      p_long_in = p_long_in,
      p_any_long = p_any_long,
      typ_out_all = as.numeric(taxi_models$typical["taxi_out"]),
      typ_in_all  = as.numeric(taxi_models$typical["taxi_in"]),
      typ_out_apt = as.numeric(taxi_models$typical_airport$taxi_out[details$origin]),
      typ_in_apt  = as.numeric(taxi_models$typical_airport$taxi_in[details$destination]),
      total_q50   = pred_out$q50 + pred_in$q50,
      total_typ_all = as.numeric(taxi_models$typical["taxi_out"] + taxi_models$typical["taxi_in"])
    )
  })
  
  output$taxi_prediction_ui <- renderUI({
    tp <- taxi_pred()
    
    risk_tier <- if (tp$p_any_long >= 0.25 || (tp$total_q50 - tp$total_typ_all) >= 6) {
      list(label = "Elevated taxi delay factor", cls = "risk-pill-high")
    } else if (tp$p_any_long >= 0.12 || (tp$total_q50 - tp$total_typ_all) >= 2.5) {
      list(label = "Moderate taxi delay factor", cls = "risk-pill-mod")
    } else {
      list(label = "Low taxi delay factor", cls = "risk-pill-low")
    }
    
    cmp_words <- function(diff_val, apt) {
      if (abs(diff_val) < 0.5) sprintf("Right on %s's typical median", apt)
      else if (diff_val > 0) sprintf("+%.1f min longer than %s median", diff_val, apt)
      else sprintf("%.1f min faster than %s median", abs(diff_val), apt)
    }
    
    tagList(
      div(
        class = "taxi-banner",
        div(
          style = "display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between; gap: 10px;",
          div(
            span(risk_tier$label, class = risk_tier$cls),
            span(style = "margin-left: 10px; font-weight: 600; color: #183153;",
                 sprintf("Estimated total ground taxi: %.0f min (network typical: %.0f min)",
                         tp$total_q50, tp$total_typ_all))
          ),
          div(
            class = "small-muted", style = "margin: 0;",
            HTML(sprintf("Chance of abnormally long taxi on either end: <strong>%s</strong>", pct_text(tp$p_any_long))),
            info_icon("Probability that taxi-out exceeds 30 min at origin or taxi-in exceeds 20 min at destination.")
          )
        )
      ),
      layout_columns(
        col_widths = c(6, 6),
        div(
          class = "headline-block",
          h5(sprintf("Chance of long taxi-out at %s (>30 min)", tp$origin)),
          div(pct_text(tp$p_long_out), class = "big-number",
              style = if (tp$p_long_out >= 0.15) "color: #B91C1C;" else "color: #2463A6;"),
          p(style = "font-size: 1.15rem; font-weight: 700; color: #183153; margin: 4px 0 2px;",
            sprintf("Estimated taxi-out: %.1f min (range: %.0f–%.0f min)", tp$out$q50, tp$out$q05, tp$out$q95)),
          small_text(sprintf("%s (%.0f min) · Network median: %.0f min",
                             cmp_words(tp$out$q50 - tp$typ_out_apt, tp$origin), tp$typ_out_apt, tp$typ_out_all))
        ),
        div(
          class = "headline-block headline-right",
          h5(sprintf("Chance of long taxi-in at %s (>20 min)", tp$destination)),
          div(pct_text(tp$p_long_in), class = "big-number",
              style = if (tp$p_long_in >= 0.15) "color: #B91C1C;" else "color: #2463A6;"),
          p(style = "font-size: 1.15rem; font-weight: 700; color: #183153; margin: 4px 0 2px;",
            sprintf("Estimated taxi-in: %.1f min (range: %.0f–%.0f min)", tp$in_pred$q50, tp$in_pred$q05, tp$in_pred$q95)),
          small_text(sprintf("%s (%.0f min) · Network median: %.0f min",
                             cmp_words(tp$in_pred$q50 - tp$typ_in_apt, tp$destination), tp$typ_in_apt, tp$typ_in_all))
        )
      ),
      hr(),
      h5("Predicted taxi duration & likely range (5th–95th percentile)"),
      plotlyOutput("taxi_interval_plot", height = "250px"),
      accordion(
        open = FALSE,
        accordion_panel(
          "How to interpret these taxi estimates",
          icon = icon("circle-question"),
          tags$ul(
            tags$li("Estimated taxi-out & taxi-in: predicted medians from quantile regression; half of similar flights taxi faster and half slower."),
            tags$li("Likely range (blue bar): 5th to 95th percentile interval (~90% of similar flights fall inside)."),
            tags$li("Taxi-in adds directly to gate arrival delay, whereas long taxi-out (>30 min) signals departure runway congestion.")
          )
        )
      )
    )
  })
  
  output$taxi_interval_plot <- renderPlotly({
    tp <- taxi_pred()
    taxi_interval_plotly(tp$out, tp$in_pred, tp$origin, tp$destination, tp$typ_out_apt, tp$typ_in_apt)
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
}

shinyApp(
  ui = ui,
  server = server
)
