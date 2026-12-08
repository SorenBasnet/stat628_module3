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
    departure = file.path("departure_models.rds"),
    arrival = file.path("arrival_models.rds")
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
cancel_model_path <- file.path("cancellation_models.rds")
cancel_models <- if (file.exists(cancel_model_path)) readRDS(cancel_model_path) else NULL

taxi_model_path_candidates <- c(
  file.path("taxi_models.rds"),
  "./taxi_models.rds",
  "./taxi_models.rds"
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
        "color: #3F7CAC;",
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
      colour = "#A9714B"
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
      colour = "#A9714B",
      hjust = -0.05,
      size = 3.8
    ) +
    geom_segment(
      aes(x = q05, xend = q95, y = 1, yend = 1),
      linewidth = 9,
      colour = "#91E5F6",
      lineend = "round"
    ) +
    geom_point(
      aes(x = q05, y = 1),
      size = 3,
      colour = "#3F7CAC"
    ) +
    geom_point(
      aes(x = q95, y = 1),
      size = 3,
      colour = "#3F7CAC"
    ) +
    geom_point(
      aes(x = q50, y = 1),
      size = 6,
      colour = "#214E34"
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
      colour = "#214E34",
      label.size = 0
    ) +
    annotate(
      "text",
      x = pred$q05,
      y = 0.66,
      label = minutes_words(pred$q05),
      size = 3.9,
      colour = "#3F7CAC"
    ) +
    annotate(
      "text",
      x = pred$q95,
      y = 0.66,
      label = minutes_words(pred$q95),
      size = 3.9,
      colour = "#3F7CAC"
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
      color = "#91E5F6",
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
        bordercolor = "#91E5F6",
        font = list(color = "#214E34")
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
          "#3F7CAC",
          "#214E34",
          "#3F7CAC"
        ),
        line = list(width = 0)
      ),
      hoverlabel = list(
        bgcolor = "#214E34",
        font = list(color = "white")
      ),
      hoverinfo = "text",
      text = hover
    ) |>
    layout(
      shapes = list(
        bar,
        vline(0, "grey", "solid"),
        vline(15, "#A9714B", "dash")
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
          "#A9714B",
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
            "#214E34",
            size = 15,
            bold = TRUE
          ),
          list(bgcolor = "white")
        ),
        note(
          pred$q05,
          0.66,
          minutes_words(pred$q05),
          "#3F7CAC"
        ),
        note(
          pred$q95,
          0.66,
          minutes_words(pred$q95),
          "#3F7CAC"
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
#airport_choices <- setNames(names(airport_names), paste(names(airport_names), airport_names))
airport_choices <- setNames(
  names(airport_names),
  sprintf("%s (%s)", names(airport_names), airport_names)
)

airline_names <- c(AA = "American Airlines (AA)", DL = "Delta Air Lines (DL)", UA = "United Airlines (UA)")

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
  
  selected_int <- as.integer(floor(dep_hour))
  hours <- sort(unique(c(6:23, selected_int)))
  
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
    is_regular_hour = hours %in% 6:23,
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
  regular <- pred %>% filter(is_regular_hour)
  best_idx <- which.max(regular$arr_p_on_time)
  best_row <- regular[best_idx, , drop = FALSE]
  
  sel_idx <- which.min(abs(pred$hour - selected_hour))
  selected_row <- pred[sel_idx, , drop = FALSE]
  
  hover <- unname(sprintf(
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
  ))
  
  best_hover <- hover[pred$hour == best_row$hour][1]
  sel_hover  <- hover[sel_idx]
  
  plot_ly(regular, x = ~hour) |>
    add_trace(
      y = ~I(100 * arr_p_on_time),
      type = "scatter", mode = "lines+markers", name = "On-time arrival",
      line = list(color = "#3F7CAC", width = 3.5, shape = "spline"),
      fill = "tozeroy", fillcolor = "rgba(145, 229, 246, 0.28)",
      text = unname(hover[pred$is_regular_hour]), hoverinfo = "text"
    ) |>
    add_markers(
      x = unname(selected_row$hour), y = unname(100 * selected_row$arr_p_on_time),
      name = "Your flight", marker = list(size = 13, color = "#A9714B", symbol = "diamond"),
      text = sel_hover, hoverinfo = "text"
    ) |>
    add_markers(
      x = unname(best_row$hour), y = unname(100 * best_row$arr_p_on_time),
      name = "Best window", marker = list(size = 14, color = "#214E34", symbol = "star",
                                          line = list(color = "#F7EE7F", width = 2)),
      text = best_hover, hoverinfo = "text"
    ) |>
    layout(
      xaxis = list(
        title = "Departure time (regular operating hours, 06:00–23:00)",
        tickmode = "array",
        tickvals = unname(pred$hour),
        ticktext = unname(pred$time_label),
        range = c(min(pred$hour) - 0.5, max(pred$hour) + 0.5),
        gridcolor = "#f1f5f9"
      ),
      yaxis = list(title = "On-Time Arrival Probability (%)", rangemode = "tozero", gridcolor = "#f1f5f9"),
      shapes = list(list(
        type = "line", x0 = unname(selected_row$hour), x1 = unname(selected_row$hour),
        y0 = 0, y1 = 1, yref = "paper",
        line = list(color = "#A9714B", dash = "dash", width = 1.5)
      )),
      annotations = list(
        list(x = unname(selected_row$hour), y = 1, yref = "paper", text = "Your flight", showarrow = FALSE,
             yanchor = "bottom", font = list(color = "#A9714B")),
        list(x = unname(best_row$hour), y = unname(100 * best_row$arr_p_on_time), text = "Best window",
             showarrow = TRUE, arrowhead = 2, ax = 0, ay = -35,
             bgcolor = "#F7EE7F", font = list(color = "#214E34"))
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
    line = list(color = "rgba(169, 113, 75, 0.35)", width = 18)
  ))
  notes <- list(
    list(x = p, y = 1.33, text = paste0("<b>Estimated: ", fmt(p), "</b>"), showarrow = FALSE,
         font = list(color = "#7C4422", size = 15), bgcolor = "white"),
    list(x = lo, y = 0.66, text = fmt(lo), showarrow = FALSE, font = list(color = "#A9714B", size = 13)),
    list(x = hi, y = 0.66, text = fmt(hi), showarrow = FALSE, font = list(color = "#A9714B", size = 13))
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
      hoverlabel = list(bgcolor = "white", bordercolor = "#A9714B", font = list(color = "#7C4422")),
      hoverinfo = "text",
      text = "Within the 95% confidence interval<br>for this flight's cancellation chance"
    ) |>
    add_markers(
      x = c(lo, p, hi), y = c(1, 1, 1),
      marker = list(size = c(11, 20, 11), color = c("#A9714B", "#7C4422", "#A9714B"), line = list(width = 0)),
      hoverlabel = list(bgcolor = "#7C4422", font = list(color = "white")),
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
        title = "Chance of cancellation (%). Soil bar: 95% confidence interval; dashed line: average of all flights",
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
         layer = "below", line = list(color = "#91E5F6", width = 18)),
    list(type = "line", x0 = pred_in$q05, x1 = pred_in$q95, y0 = 1, y1 = 1, yref = "y",
         layer = "below", line = list(color = "#91E5F6", width = 18)),
    list(type = "line", x0 = 30, x1 = 30, y0 = 1.62, y1 = 2.42, yref = "y",
         line = list(color = "#A9714B", dash = "dash", width = 1.4)),
    list(type = "line", x0 = 20, x1 = 20, y0 = 0.62, y1 = 1.42, yref = "y",
         line = list(color = "#A9714B", dash = "dash", width = 1.4))
  )
  
  notes <- list(
    list(x = pred_out$q50, y = 2.33, text = sprintf("<b>Estimated: %.1f min</b>", pred_out$q50),
         showarrow = FALSE, font = list(color = "#214E34", size = 14), bgcolor = "white"),
    list(x = pred_out$q05, y = 1.68, text = sprintf("%.0f min", round(pred_out$q05)),
         showarrow = FALSE, font = list(color = "#3F7CAC", size = 12)),
    list(x = pred_out$q95, y = 1.68, text = sprintf("%.0f min", round(pred_out$q95)),
         showarrow = FALSE, font = list(color = "#3F7CAC", size = 12)),
    list(x = 30, y = 2.45, text = " 30 min (long taxi-out)",
         showarrow = FALSE, xanchor = "left", font = list(color = "#A9714B", size = 11)),
    list(x = pred_in$q50, y = 1.33, text = sprintf("<b>Estimated: %.1f min</b>", pred_in$q50),
         showarrow = FALSE, font = list(color = "#214E34", size = 14), bgcolor = "white"),
    list(x = pred_in$q05, y = 0.68, text = sprintf("%.0f min", round(pred_in$q05)),
         showarrow = FALSE, font = list(color = "#3F7CAC", size = 12)),
    list(x = pred_in$q95, y = 0.68, text = sprintf("%.0f min", round(pred_in$q95)),
         showarrow = FALSE, font = list(color = "#3F7CAC", size = 12)),
    list(x = 20, y = 1.45, text = " 20 min (long taxi-in)",
         showarrow = FALSE, xanchor = "left", font = list(color = "#A9714B", size = 11))
  )
  
  plot_ly() |>
    add_markers(
      x = c(pred_out$q05, pred_out$q50, pred_out$q95, pred_in$q05, pred_in$q50, pred_in$q95),
      y = c(2, 2, 2, 1, 1, 1),
      marker = list(size = c(11, 19, 11, 11, 19, 11),
                    color = c("#3F7CAC", "#214E34", "#3F7CAC", "#3F7CAC", "#214E34", "#3F7CAC")),
      hoverlabel = list(bgcolor = "#214E34", font = list(color = "white")),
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
      marker = list(symbol = "diamond", size = 11, color = "#A9714B",
                    line = list(color = "white", width = 1.5)),
      hoverlabel = list(bgcolor = "#7C4422", font = list(color = "white")),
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
  colors <- ifelse(groups == active_bin, "#F7EE7F", base_color)
  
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
      title = list(text = paste0("<b>", title_text, "</b>"), font = list(size = 13, color = "#214E34")),
      xaxis = list(title = x_label, showgrid = FALSE),
      yaxis = list(title = y_label, range = c(0, max(rates, na.rm = TRUE) * 1.18), gridcolor = "#f1f5f9"),
      showlegend = FALSE, margin = list(t = 40, b = 45, l = 45, r = 15)
    ) |>
    config(displayModeBar = FALSE)
}





app_css <- "
body { background: #F4F9FC; color: #162A22; }
.big-number { font-size: 3rem; font-weight: 800; color: #3F7CAC; line-height: 1.1; margin: 4px 0 6px; font-variant-numeric: tabular-nums; }
.big-text { font-size: 2.1rem; font-weight: 700; color: #214E34; line-height: 1.15; margin: 4px 0 6px; font-variant-numeric: tabular-nums; }
.small-muted { color: #526B7A; font-size: 14px; margin-bottom: 4px; }
.caution-text { color: #A9714B; font-weight: 600; margin-top: 10px; margin-bottom: 0; }
.headline-right { border-left: 1px solid #A9714B; padding-left: 24px; }
.flight-title { font-size: 1.55rem; font-weight: 800; color: #214E34; margin: 0; }
.flight-sub { color: #526B7A; font-size: 1rem; margin: 2px 0 0; }
.holiday-badge { display: inline-block; background: #F7EE7F; color: #214E34; border: 1px solid #E5D95C; border-radius: 8px; padding: 3px 10px; font-size: 13px; font-weight: 700; margin-left: 10px; vertical-align: middle; }
.input-error { color: #A9714B; font-size: 13px; margin-top: -8px; margin-bottom: 8px; }
.app-title { font-weight: 800; color: #214E34; letter-spacing: -0.02em; margin: 0; }
.app-subtitle { color: #3F7CAC; font-weight: 500; margin: 0; font-size: 15px; }
.bslib-sidebar-layout > .sidebar { background: #FFFFFF; }
.nav-underline .nav-link { color: #526B7A; border-radius: 8px 8px 0 0; }
.nav-underline .nav-link:hover { background: rgba(145, 229, 246, 0.18); }
.nav-underline .nav-link.active { color: #3F7CAC; font-weight: 700; border-bottom: 3px solid #3F7CAC; }
.navbar { padding-left: 16px; background-color: #FFFFFF !important; border-bottom: 1px solid #A9714B; }
.bslib-page-title { padding-left: 16px; background: #FFFFFF !important; border-bottom: 3px solid #3F7CAC !important; }
.bslib-page-title .app-subtitle { color: #3F7CAC !important; }
.bslib-page-title .app-title { color: #214E34 !important; }
.card { background: #FFFFFF; border: 1px solid #D9EAF4; border-radius: 14px; box-shadow: 0 4px 16px rgba(63, 124, 172, 0.07); }
#submit { background: linear-gradient(135deg, #3F7CAC 0%, #2C5E8A 100%); border: none; border-radius: 10px; font-weight: 700; letter-spacing: 0.01em; box-shadow: 0 4px 12px rgba(63, 124, 172, 0.28); }
#submit:hover { filter: brightness(1.08); }
.risk-pill-low { display: inline-block; background: #E4F2EA; color: #214E34; border: 1px solid #B7DEC8; border-radius: 8px; padding: 3px 10px; font-size: 13px; font-weight: 700; }
.risk-pill-mod { display: inline-block; background: #F7EE7F; color: #5C4419; border: 1px solid #E5D95C; border-radius: 8px; padding: 3px 10px; font-size: 13px; font-weight: 700; }
.risk-pill-high { display: inline-block; background: #F5EBE4; color: #7C4422; border: 1px solid #A9714B; border-radius: 8px; padding: 3px 10px; font-size: 13px; font-weight: 700; }
.taxi-banner { background: linear-gradient(90deg, rgba(145, 229, 246, 0.20) 0%, rgba(247, 238, 127, 0.18) 100%); border: 1px solid #BFE3F4; border-radius: 12px; padding: 14px 18px; margin-bottom: 16px; }
h3, h4 { color: #214E34; }
.sticky-flight-bar {
  position: sticky;
  top: 0;
  z-index: 1020;
  background: rgba(255, 255, 255, 0.96) !important;
  backdrop-filter: blur(6px);
  border-bottom: 2px solid #D9EAF4 !important;
  margin-bottom: 12px;
}
.bslib-sidebar-layout,
.bslib-sidebar-layout > .main,
.tab-content,
.tab-pane { overflow: visible !important; }

header.bslib-page-title.navbar {
  display: flex !important;
  justify-content: center !important;
  background: linear-gradient(135deg, #E2F3FB 0%, #F4F9FC 55%, #E6F4EC 100%) !important;
  border-bottom: 3px solid #3F7CAC !important;
}
header.bslib-page-title.navbar > .container-fluid { justify-content: center !important; }
.eyebrow-pill { display: inline-block; background: #E2F3FB; color: #3F7CAC; font-size: 11px; font-weight: 800; letter-spacing: 0.08em; padding: 4px 12px; border-radius: 999px; }
.carrier-eyebrow { font-size: 12px; font-weight: 700; text-transform: uppercase; letter-spacing: 0.06em; color: #3F7CAC; }
.city-sub { font-weight: 500; font-size: 1.05rem; color: #526B7A; }
.preview-tile { background: #F8FBFD; border: 1px solid #D9EAF4; border-radius: 12px; padding: 16px; text-align: left; }
.preview-tile h6 { font-weight: 700; color: #214E34; margin: 10px 0 4px; }
.tile-icon { font-size: 1.3rem; color: #3F7CAC; background: #E2F3FB; padding: 9px; border-radius: 10px; }



"


# ====================================================================
# 3. UI
# ====================================================================




ui <- page_sidebar(

  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#3F7CAC",
    secondary = "#A9714B",
    success = "#214E34",
    warning = "#F7EE7F",
    bg = "#F4F9FC",
    fg = "#162A22",
    base_font = font_google("Plus Jakarta Sans"),
    heading_font = font_google("Outfit")
  ),

  title = div(
    style = "display: flex; align-items: center; justify-content: center; width: 100%; gap: 14px; padding: 6px 0;",
    div(icon("plane", style = "font-size: 1.8rem; color: #3F7CAC;"),
        style = "padding: 10px; border-radius: 12px; background: rgba(145, 229, 246, 0.30);"),
    div(
      h3("Flight Info Desk", class = "app-title"),
      p("Plan your flight with a clearer view of uncertainty", class = "app-subtitle")
    )
  ),
  
  
  

  sidebar = sidebar(
    width = 320,
    tags$head(tags$style(HTML(app_css))),
    h4("Your flight", style = "font-weight: 700; color: #214E34;"),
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
    p("Times are 24-hour format (HH:MM).", class = "small-muted"),
    actionButton("submit", "Analyze", class = "btn-primary btn-lg w-100"),
    hr(),
    p("Historical estimates based on past observations—not live flight status or definitive predictions.", class = "small-muted")
  ),

  conditionalPanel(
    condition = "output.show_results == true",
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
        uiOutput("taxi_history_card")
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
        h4("Enter your flight information and analyze your travel plan.", style = "color: #214E34;"),
        p(
          "View on-time departure and arrival probabilities, expected delay or early arrival windows, cancellation likelihood, and average taxi times.",
          class = "small-muted"
        )
      )
    )
  ), 
  
  conditionalPanel(
    condition = "output.show_results != true",
    card(
      class = "welcome-card",
      card_body(
        div(
          style = "text-align: center; max-width: 620px; margin: 12px auto 24px;",
          span("PRE-FLIGHT RISK ANALYSIS GUIDE", class = "eyebrow-pill"),
          h3("Know what to expect before you book or board", style = "font-weight: 800; margin-top: 10px;"),
          p(
            "Enter your carrier, route, date, and scheduled times on the left to see historical trends on cancellation, delays, ideal times and many more.",
            class = "small-muted"
          )
        ),
        layout_columns(
          col_widths = c(3, 3, 3, 3),
          div(class = "preview-tile", icon("clock", class = "tile-icon"), h6("On-Time Odds"), p("Departure & arrival probabilities with 90% delay ranges.", class = "small-muted")),
          div(class = "preview-tile", icon("ban", class = "tile-icon"), h6("Cancellation Risk"), p("Flight-specific risk benchmarked against the historical average.", class = "small-muted")),
          div(class = "preview-tile", icon("road", class = "tile-icon"), h6("Ground Taxi"), p("Expected taxi-out and taxi-in times at both airports.", class = "small-muted")),
          div(class = "preview-tile", icon("sun", class = "tile-icon"), h6("Best Hour to Fly"), p("Full 24-hour comparison to spot lower-delay departure windows.", class = "small-muted"))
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
          div(pct_text(pred$p_cancel), class = "big-number", style = "color: #A9714B;"),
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
      plotlyOutput("cancel_plot", height = "240px"),
      accordion(
        open = FALSE,
        accordion_panel(
          "How to interpret these estimates",
          icon = icon("circle-question"),
          tags$ul(
            tags$li(tags$strong("Chance of cancellation: "),
                    "the model's estimated cancellation probability for this flight, based on its airline, route, and scheduled times."),
            tags$li(tags$strong("Estimated range: "),
                    "the 95% confidence interval shows uncertainty in the estimated probability; it is not a range of possible outcomes for the individual flight."),
            tags$li(tags$strong("Comparison with the average: "),
                    "places this estimate beside the historical cancellation rate across flights in the data."),
            tags$li(tags$strong("Historical basis: "),
                    "based on historical flights from September to December, 2023–2025. Weather and other live disruptions are not known when booking.")
          )
        )
      )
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
  selected <- pred[selected_index, , drop = FALSE]
  
  regular <- pred %>% filter(is_regular_hour)
  best <- regular[which.max(regular$arr_p_on_time), , drop = FALSE]
  gain_pp <- 100 * (best$arr_p_on_time - selected$arr_p_on_time)
  
  daytime_pool <- regular %>% filter(hour >= 6, hour <= 16)
  best_day <- if (nrow(daytime_pool)) daytime_pool[which.max(daytime_pool$arr_p_on_time), , drop = FALSE] else best
  worst <- regular[which.min(regular$arr_p_on_time), , drop = FALSE]
  swing <- max(regular$arr_p_on_time) - min(regular$arr_p_on_time)
  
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
        small_text(
          if (gain_pp <= 0.05) "Your selected departure is already in the best window"
          else sprintf("%.1f percentage-point gain over your selected time", gain_pp)
        )
      )
    ),
    hr(),
    h5("On-time arrival chance by departure hour (06:00–23:00)"),
    plotlyOutput("time_of_day_plot", height = "320px"),
    hr(),
    layout_columns(
      col_widths = c(4, 4, 4),
      small_text(strong("Best daytime option"), br(), best_day$time_label,
                 " — ", sprintf("%.0f%% on time", 100 * best_day$arr_p_on_time)),
      small_text(strong("Lowest on-time window"), br(), worst$time_label,
                 " — ", sprintf("%.0f%% on time", 100 * worst$arr_p_on_time)),
      small_text(strong("Daily swing"), br(), sprintf("%.1f percentage points", 100 * swing),
                 " between the best and worst regular hours.")
    ),
    accordion(
      open = FALSE,
      accordion_panel(
        "How to interpret these estimates",
        icon = icon("circle-question"),
        tags$ul(
          tags$li(tags$strong("Hourly comparison (06:00–23:00): "),
                  "shows how on-time arrival odds change across regular departure hours on the selected date while keeping the same scheduled flight duration. Early-morning overnight hours (00:00–05:00) are excluded because very few flights operate then."),
          tags$li(tags$strong("Optimal departure window: "),
                  "highlights the hour between 06:00 and 23:00 with the highest historical on-time arrival probability."),
          tags$li(tags$strong("Daily swing: "),
                  "the percentage-point difference between the best and worst departure hours in the 06:00–23:00 window."),
          tags$li(tags$strong("Historical basis: "),
                  "based on historical flight patterns from September to December, 2023–2025, not live airline schedules or seat availability.")
        )
      )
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

  output$taxi_history_card <- renderUI({
    if (is.null(taxi_clean)) return(NULL)

    card(
      card_body(
        uiOutput("taxi_scope_header"),
        layout_columns(
          plotlyOutput("taxi_out_delay_plot", height = "280px"),
          plotlyOutput("taxi_in_delay_plot", height = "280px"),
          col_widths = c(6, 6)
        )
      )
    )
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
  
  diff_out <- tp$out$q50 - tp$typ_out_all
  diff_in  <- tp$in_pred$q50 - tp$typ_in_all
  total_diff <- tp$total_q50 - tp$total_typ_all
  
  risk_tier <- if (total_diff >= 6 || diff_out >= 5 || diff_in >= 4) {
    list(label = "Elevated taxi time", cls = "risk-pill-high")
  } else if (total_diff >= 2.5 || diff_out >= 2 || diff_in >= 1.5) {
    list(label = "Moderate taxi time", cls = "risk-pill-mod")
  } else {
    list(label = "Typical taxi time", cls = "risk-pill-low")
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
          span(
            style = "margin-left: 10px; font-weight: 600; color: #214E34;",
            sprintf(
              "Estimated total ground taxi: %.0f min (network typical: %.0f min)",
              tp$total_q50, tp$total_typ_all
            )
          )
        ),
        div(
          class = "small-muted", style = "margin: 0;",
          HTML(sprintf("Approx. chance of long taxi on either end: <strong>%s</strong>", pct_text(tp$p_any_long))),
          info_icon("Approximated from the predicted 5th, 50th, and 95th percentiles assuming a log-normal spread (taxi-out > 30 min or taxi-in > 20 min).")
        )
      )
    ),
    layout_columns(
      col_widths = c(6, 6),
      div(
        class = "headline-block",
        h5(sprintf("Estimated taxi-out at %s", tp$origin)),
        div(sprintf("%.0f min", round(tp$out$q50)), class = "big-text"),
        small_text(
          sprintf("Likely range: %.0f–%.0f min", tp$out$q05, tp$out$q95),
          info_icon("This is a 90% prediction interval: the predicted 5th to 95th percentiles from quantile regression.")
        ),
        small_text(
          sprintf(
            "%s (%.0f min) · Network median: %.0f min",
            cmp_words(tp$out$q50 - tp$typ_out_apt, tp$origin),
            tp$typ_out_apt, tp$typ_out_all
          )
        ),
        small_text(
          HTML(sprintf("Approx. chance of &gt; 30 min: <strong>%s</strong>", pct_text(tp$p_long_out))),
          info_icon("Approximated from the predicted percentiles using a log-normal tail.")
        )
      ),
      div(
        class = "headline-block headline-right",
        h5(sprintf("Estimated taxi-in at %s", tp$destination)),
        div(sprintf("%.0f min", round(tp$in_pred$q50)), class = "big-text"),
        small_text(
          sprintf("Likely range: %.0f–%.0f min", tp$in_pred$q05, tp$in_pred$q95),
          info_icon("This is a 90% prediction interval: the predicted 5th to 95th percentiles from quantile regression.")
        ),
        small_text(
          sprintf(
            "%s (%.0f min) · Network median: %.0f min",
            cmp_words(tp$in_pred$q50 - tp$typ_in_apt, tp$destination),
            tp$typ_in_apt, tp$typ_in_all
          )
        ),
        small_text(
          HTML(sprintf("Approx. chance of &gt; 20 min: <strong>%s</strong>", pct_text(tp$p_long_in))),
          info_icon("Approximated from the predicted percentiles using a log-normal tail.")
        )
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
          tags$li(tags$strong("Estimated taxi-out & taxi-in: "),
                  "predicted median durations from quantile regression; half of similar flights taxi faster and half slower."),
          tags$li(tags$strong("Likely range (blue bar): "),
                  "predicted 5th to 95th percentile interval; about 90% of similar flights fall inside."),
          tags$li(tags$strong("Approx. chance of long taxi: "),
                  "an approximate tail probability interpolated from the 5th, 50th, and 95th percentiles. Taxi-out over 30 minutes can signal departure runway congestion; taxi-in over 20 minutes adds directly to gate arrival delay."),
          tags$li(tags$strong("Historical basis: "),
                  "estimates use historical flights from September to December, 2023–2025, not live airport ground conditions.")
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
      style = "color: #3F7CAC; margin-bottom: 10px;"
    )
  })
  
  output$taxi_out_delay_plot <- renderPlotly({
    tp <- taxi_pred()
    taxi_delay_bar_plotly(
      taxi_bundle()$out_sum, "taxi_out_group", "departure_delay_rate",
      taxi_bin_for(tp$out$q50),
      "Departure Delay Rate by Taxi-Out Time",
      "Taxi-Out Duration (min)", "Delayed >15 min (%)", "#3F7CAC"
    )
  })
  
  output$taxi_in_delay_plot <- renderPlotly({
    tp <- taxi_pred()
    taxi_delay_bar_plotly(
      taxi_bundle()$in_sum, "taxi_in_group", "arrival_delay_rate",
      taxi_bin_for(tp$in_pred$q50),
      "Arrival Delay Rate by Taxi-In Time",
      "Taxi-In Duration (min)", "Delayed >15 min (%)", "#A9714B"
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
