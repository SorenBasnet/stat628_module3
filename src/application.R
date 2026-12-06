
library(shiny)
library(ggplot2)
library(tidyverse)
library(readr)
library(bslib)
library(plotly)


# Data logic and manipulation

####################################################################
####################################################################

# Cancellation data (teammate 1). Relative paths: works when the app runs
# from src/ or from the repository root. If the file is missing, the
# cancellation panel shows a message instead of stopping the app.
data_file <- c("stat628_airplanes/data.csv", "../stat628_airplanes/data.csv")
data_file <- data_file[file.exists(data_file)][1]

if (!is.na(data_file)) {
  data <- read_csv(data_file, show_col_types = FALSE)
  data$month_f <- factor(format(as.Date(data$date), "%m"))
  data$date <- as.Date(data$date)
} else {
  data <- NULL
}

list_of_airports <- c("ATL", "DFW", "ORD", "DEN", "LAX", "JFK", "MCO", "LAS", "MIA", "SFO")


####################################################################
# Departure and arrival models (teammate 2)
####################################################################

# TRUE: interactive plots (hover for details); FALSE: static labeled plots
interactive_plots <- TRUE

# Saved models from departure_model.Rmd and arrival_model.Rmd.
# Looks for models/ next to this file first, then one level up.
model_dir <- c("models", "../models")
model_dir <- model_dir[dir.exists(model_dir)][1]
stopifnot(!is.na(model_dir))

dep_models <- readRDS(file.path(model_dir, "departure_models.rds"))
arrival_models <- readRDS(file.path(model_dir, "arrival_models.rds"))

# Hubs: the same lists as in data_cleaning.Rmd
hub_lookup <- list(
  AA = c("DFW", "ORD", "LAX", "JFK", "MIA"),
  DL = c("ATL", "LAX", "JFK"),
  UA = c("DEN", "ORD", "LAX", "SFO")
)

# "8:30", "08:30" or "0830" -> 830 (hhmm); NA if not a valid time
parse_hhmm <- function(x) {
  x <- trimws(x)
  m <- regmatches(x, regexec("^([01]?[0-9]|2[0-3]):?([0-5][0-9])$", x))[[1]]
  if (length(m) == 0) return(NA_real_)
  as.numeric(m[2]) * 100 + as.numeric(m[3])
}

# "hhmm" local clock time (e.g. 1745) -> decimal hour (17.75)
to_hour <- function(hhmm) {
  (hhmm %/% 100 + (hhmm %% 100) / 60) %% 24
}

# n-th weekday of a month (Mon = 1), as in data_cleaning.Rmd
nth_weekday <- function(y, m, weekday, n) {
  first <- lubridate::make_date(y, m, 1)
  first + (weekday - lubridate::wday(first, week_start = 1)) %% 7 + 7 * (n - 1)
}

# Holiday coding used by the models (H2): the same windows as data_cleaning.Rmd
# (Labor Day only; Thanksgiving +/- 3 days; Christmas +/- 7 days),
# "before" includes the holiday itself
holiday_period_for <- function(date) {
  y <- lubridate::year(date)
  for (yy in c(y - 1, y)) {
    labor <- nth_weekday(yy, 9, 1, 1)
    thanks <- nth_weekday(yy, 11, 4, 4)
    xmas <- lubridate::make_date(yy, 12, 25)
    if (date == labor) return("Labor Day")
    if (abs(as.numeric(date - thanks)) <= 3) {
      return(if (date <= thanks) "Thanksgiving before" else "Thanksgiving after")
    }
    if (abs(as.numeric(date - xmas)) <= 7) {
      return(if (date <= xmas) "Christmas before" else "Christmas after")
    }
  }
  "No"
}

# One flight -> the predictors used by the departure and arrival models
make_flight_row <- function(airline, origin, destination, date, dep_hhmm, arr_hhmm) {
  dep_hour <- to_hour(dep_hhmm)
  arr_hour <- to_hour(arr_hhmm)
  tibble(
    airline         = airline,
    origin          = origin,
    destination     = destination,
    origin_hub      = origin %in% hub_lookup[[airline]],
    destination_hub = destination %in% hub_lookup[[airline]],
    weekday         = factor(lubridate::wday(date, week_start = 1), levels = 1:7,
                             labels = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")),
    # future flights use the latest year in the data
    year            = factor("2025", levels = c("2023", "2024", "2025")),
    holiday_period  = factor(holiday_period_for(date), levels = c(
      "No", "Labor Day", "Thanksgiving before", "Thanksgiving after",
      "Christmas before", "Christmas after")),
    dep_sin24 = sin(2 * pi * dep_hour / 24), dep_cos24 = cos(2 * pi * dep_hour / 24),
    dep_sin12 = sin(4 * pi * dep_hour / 24), dep_cos12 = cos(4 * pi * dep_hour / 24),
    arr_sin24 = sin(2 * pi * arr_hour / 24), arr_cos24 = cos(2 * pi * arr_hour / 24),
    arr_sin12 = sin(4 * pi * arr_hour / 24), arr_cos12 = cos(4 * pi * arr_hour / 24)
  )
}

# Predictions from a saved model object (same code as in the Rmd files);
# quantiles are sorted to remove crossings
predict_saved <- function(mod, newdata) {
  mf  <- model.frame(mod$terms, newdata, xlev = mod$xlevels)
  X   <- model.matrix(mod$terms, mf, contrasts.arg = mod$contrasts)
  eta <- unname(drop(X %*% mod$coef_prob))
  se  <- sqrt(rowSums((X %*% mod$vcov_prob) * X))
  q   <- unname(t(apply(X %*% mod$coef_delay, 1, sort)))
  tibble(p_on_time = plogis(eta),
         p_low     = plogis(eta - qnorm(0.975) * se),
         p_high    = plogis(eta + qnorm(0.975) * se),
         q05 = q[, 1], q50 = q[, 2], q95 = q[, 3])
}

# minutes -> words, e.g. -3 -> "3 min early"
minutes_words <- function(m) {
  m <- round(m)
  if (m < 0) paste(-m, "min early") else if (m == 0) "on schedule" else paste(m, "min late")
}

# "about 5 min early", or "on schedule"
estimate_words <- function(m) {
  if (round(m) == 0) "on schedule" else paste("about", minutes_words(m))
}

# One line that says which flight the results are for (HTML entities: middle dot, arrow)
flight_label <- function(details) {
  hhmm_text <- function(x) sprintf("%02d:%02d", x %/% 100, x %% 100)
  sprintf("%s &middot; %s &rarr; %s &middot; %s &middot; %s &rarr; %s",
          details$airline, details$origin, details$destination,
          format(as.Date(details$flight_date), "%b %d, %Y"),
          hhmm_text(parse_hhmm(details$dep_time)), hhmm_text(parse_hhmm(details$arr_time)))
}

# Small (i) icon; hovering shows the exact statistical meaning
info_icon <- function(text) {
  bslib::tooltip(
    span(HTML("&#9432;"), style = "cursor: help; color: #2463A6; font-size: 0.8em; margin-left: 4px;"),
    text, placement = "right"
  )
}

# Text of the prediction card; `verb` is "depart" or "arrive"
prediction_ui <- function(pred, verb, holiday, flight) {
  noun <- if (verb == "depart") "departure" else "arrival"
  small <- "color: #64748b; font-size: 14px;"
  # the two models disagree: P(on time) and the median are on different sides of 15 min
  disagree <- (pred$p_on_time < 0.5 & pred$q50 < 15) | (pred$p_on_time > 0.5 & pred$q50 >= 15)
  
  tagList(
    p(strong(HTML(flight)), style = "color: #2463A6;"),
    h4(sprintf("Chance to %s on time: %.0f%%", verb, 100 * pred$p_on_time),
       style = "margin-bottom: 2px;"),
    p(HTML(sprintf("Estimated range for this chance: %.0f%%&ndash;%.0f%%",
                   100 * pred$p_low, 100 * pred$p_high)),
      info_icon("This is a 95% confidence interval for the estimated on-time probability."),
      HTML(" &middot; On time = less than 15 min late"),
      style = small),
    h4(paste0("Estimated ", noun, ": ", estimate_words(pred$q50)),
       info_icon(sprintf("This is the predicted median: about half of flights like this %s earlier, half later.", verb)),
       style = "margin-bottom: 2px;"),
    h5(sprintf("Likely range: %s to %s", minutes_words(pred$q05), minutes_words(pred$q95)),
       info_icon("This is a 90% prediction interval: the predicted 5th to 95th percentiles of the delay."),
       style = "margin-bottom: 2px;"),
    p("Estimated to cover about 90% of cases; your flight could still fall outside this range.",
      style = small),
    if (holiday != "No") {
      p(paste0("Note: this date is in a holiday period (", holiday, "). ",
               "Holiday delays vary a lot from year to year, so delays may be longer than predicted."),
        style = "color: #B45309;")
    },
    if (disagree) {
      p(sprintf("The on-time chance and estimated %s above disagree for this flight. Please treat these results with caution.", noun),
        style = "color: #B45309;")
    }
  )
}

# Static interval plot: 90% prediction interval, median, and the 15-minute line,
# with the numbers written on the plot
interval_plot <- function(pred, label) {
  ggplot(pred) +
    geom_vline(xintercept = 0, colour = "grey55") +
    geom_vline(xintercept = 15, linetype = 2, colour = "#C0392B") +
    annotate("text", x = 0, y = 1.62, label = "on schedule", colour = "grey35", hjust = 1.05, size = 3.8) +
    annotate("text", x = 15, y = 1.62, label = "15 min late", colour = "#C0392B", hjust = -0.05, size = 3.8) +
    geom_segment(aes(x = q05, xend = q95, y = 1, yend = 1),
                 linewidth = 9, colour = "#9DBBE0", lineend = "round") +
    geom_point(aes(x = q05, y = 1), size = 3, colour = "#2463A6") +
    geom_point(aes(x = q95, y = 1), size = 3, colour = "#2463A6") +
    geom_point(aes(x = q50, y = 1), size = 6, colour = "#183153") +
    annotate("label", x = pred$q50, y = 1.32, label = paste("Estimated:", minutes_words(pred$q50)),
             size = 4.2, fontface = "bold", colour = "#183153", label.size = 0) +
    annotate("text", x = pred$q05, y = 0.66, label = minutes_words(pred$q05), size = 3.9, colour = "#2463A6") +
    annotate("text", x = pred$q95, y = 0.66, label = minutes_words(pred$q95), size = 3.9, colour = "#2463A6") +
    scale_x_continuous(expand = expansion(mult = 0.08)) +
    scale_y_continuous(NULL, breaks = NULL, limits = c(0.5, 1.7)) +
    labs(x = paste(label, "delay in minutes (negative = early). Blue bar: likely range (about 90% of cases)")) +
    theme_minimal(base_size = 13) +
    theme(panel.grid.minor = element_blank())
}

# Interactive version of the same plot (plotly): numbers on the plot,
# and an explanation when the mouse is over a point
interval_plotly <- function(pred, label) {
  x_range <- range(c(pred$q05, pred$q95, 0, 15))
  pad <- 0.08 * diff(x_range)
  vline <- function(x, colour, dash) {
    list(type = "line", x0 = x, x1 = x, y0 = 0.5, y1 = 1.7, yref = "y",
         line = list(color = colour, dash = dash, width = 1.5))
  }
  note <- function(x, y, text, colour, xanchor = "center", size = 13, bold = FALSE) {
    list(x = x, y = y, text = if (bold) paste0("<b>", text, "</b>") else text,
         showarrow = FALSE, xanchor = xanchor, font = list(color = colour, size = size))
  }
  ing <- if (label == "Departure") "departing" else "arriving"
  hover <- c(
    sprintf("<b>%s</b><br>About a 5%% chance of %s earlier than this", minutes_words(pred$q05), ing),
    sprintf("<b>Estimated: %s</b><br>About a 50%% chance of %s earlier, 50%% later", minutes_words(pred$q50), ing),
    sprintf("<b>%s</b><br>About a 5%% chance of %s later than this", minutes_words(pred$q95), ing)
  )

  # invisible points along the bar, so hovering anywhere on it shows the minutes there
  # (the minute of each labeled point is left out; it has its own explanation)
  grid <- seq(ceiling(pred$q05), floor(pred$q95), by = 1)
  grid <- grid[!grid %in% round(c(pred$q05, pred$q50, pred$q95))]

  # the blue bar is drawn as a shape, so it does not block the hover of the points
  bar <- list(type = "line", x0 = pred$q05, x1 = pred$q95, y0 = 1, y1 = 1, yref = "y",
              layer = "below", line = list(color = "#9DBBE0", width = 18))

  plot_ly() |>
    add_markers(x = grid, y = rep(1, length(grid)),
                marker = list(size = 14, opacity = 0),
                hoverlabel = list(bgcolor = "white", bordercolor = "#9DBBE0",
                                  font = list(color = "#183153")),
                hoverinfo = "text",
                text = paste0(vapply(grid, minutes_words, character(1)),
                              "<br>within the likely range")) |>
    add_markers(x = c(pred$q05, pred$q50, pred$q95), y = c(1, 1, 1),
                marker = list(size = c(11, 20, 11), color = c("#2463A6", "#183153", "#2463A6"),
                              line = list(width = 0)),
                hoverlabel = list(bgcolor = "#183153", font = list(color = "white")),
                hoverinfo = "text", text = hover) |>
    layout(
      shapes = list(bar, vline(0, "grey", "solid"), vline(15, "#C0392B", "dash")),
      annotations = list(
        note(0, 1.62, "on schedule ", "grey", xanchor = "right"),
        note(15, 1.62, " 15 min late", "#C0392B", xanchor = "left"),
        c(note(pred$q50, 1.33, paste("Estimated:", minutes_words(pred$q50)), "#183153", size = 15, bold = TRUE),
          list(bgcolor = "white")),
        note(pred$q05, 0.66, minutes_words(pred$q05), "#2463A6"),
        note(pred$q95, 0.66, minutes_words(pred$q95), "#2463A6")
      ),
      xaxis = list(title = paste(label, "delay in minutes (negative = early). Blue bar: likely range (about 90% of cases)"),
                   range = c(x_range[1] - pad, x_range[2] + pad), zeroline = FALSE, showgrid = FALSE),
      yaxis = list(visible = FALSE, range = c(0.5, 1.7), fixedrange = TRUE),
      showlegend = FALSE,
      hovermode = "closest",
      margin = list(t = 10, b = 50, l = 20, r = 20)
    ) |>
    config(displayModeBar = FALSE)
}

####################################################################
####################################################################

# UI

ui <- page_fluid(

  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#2463A6"
  ),

  div(
    style = "padding: 30px 0 20px 0;",
    h1("Flight Info Desk",
       style = "font-weight: 700; color: #183153;"),

    p("Check history, trend and prediction for your flight.",
      style = "color: #64748b; font-size: 16px;")
  ),

  # form
  card(
    card_header(
      h4("Flight Information",
         style = "margin: 0; font-weight: 600;")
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
          class = "btn-primary btn-lg",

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


####################################################################
####################################################################







server <- function(input, output, session) {


  m_flight_cancel <- reactive({

    validate(need(!is.null(data), "Cancellation data (stat628_airplanes/data.csv) not found."))
    glm(
      cancelled ~ airline +
        origin +
        destination,
      data = data,
      family = binomial(link = "logit")
    )
  })

  user_flight_details <- eventReactive(input$submit, {

    data.frame(
      airline = input$carrier,
      origin = input$origin,
      destination = input$dest,
      # an emptied date box gives NA instead of an error
      flight_date = if (length(input$flight_date) == 1) input$flight_date else as.Date(NA),
      dep_time = input$dep_time,
      arr_time = input$arr_time,
      analysis_type = input$analysis_type,
      stringsAsFactors = FALSE
    )

  })


  output$prediction_result <- renderText({

    req(user_flight_details())
    details <- user_flight_details()

    if (details$origin == details$destination) {
      return("⚠️⚠️ Warning : Please input different Origin and Destination Airports ⚠️⚠️")
    }
    prob <- predict(m_flight_cancel(), newdata = details, type="response")
    sprintf("Predicted Cancellation Probability : %.1f%%", prob * 100)
    })


  output$model_summary <- renderPrint({

    summary(m_flight_cancel())

  })


  # Calculate odds ratios and confidence intervals
  output$odds_table <- renderTable({

    model <- m_flight_cancel()

    OR <- exp(coef(model))

    CI <- exp(confint.default(model))

    data.frame(
      Variable = names(OR),
      Odds_Ratio = round(OR, 3),
      Lower_95_CI = round(CI[, 1], 3),
      Upper_95_CI = round(CI[, 2], 3)
    )

  })


  ##################################################################
  # Departure and arrival predictions (teammate 2)
  ##################################################################

  flight_row <- reactive({

    details <- user_flight_details()
    dep_hhmm <- parse_hhmm(details$dep_time)
    arr_hhmm <- parse_hhmm(details$arr_time)

    validate(
      need(!is.na(details$flight_date), "Please choose a departure date."),
      need(details$origin != details$destination,
           "Please choose different origin and destination airports."),
      need(!is.na(dep_hhmm), "Please enter the scheduled departure time as HH:MM, e.g. 08:30."),
      need(!is.na(arr_hhmm), "Please enter the scheduled arrival time as HH:MM, e.g. 11:45.")
    )

    make_flight_row(details$airline, details$origin, details$destination,
                    as.Date(details$flight_date), dep_hhmm, arr_hhmm)
  })

  dep_pred <- reactive(predict_saved(dep_models, flight_row()))
  arr_pred <- reactive(predict_saved(arrival_models, flight_row()))

  output$departure_prediction <- renderUI(
    prediction_ui(dep_pred(), "depart", as.character(flight_row()$holiday_period),
                  flight_label(user_flight_details()))
  )
  output$departure_plot_ui <- renderUI(
    if (interactive_plots) plotlyOutput("departure_plotly", height = "240px")
    else plotOutput("departure_static", height = "240px")
  )
  output$departure_plotly <- renderPlotly(interval_plotly(dep_pred(), "Departure"))
  output$departure_static <- renderPlot(interval_plot(dep_pred(), "Departure"))
  output$arrival_prediction <- renderUI(
    prediction_ui(arr_pred(), "arrive", as.character(flight_row()$holiday_period),
                  flight_label(user_flight_details()))
  )
  output$arrival_plot_ui <- renderUI(
    if (interactive_plots) plotlyOutput("arrival_plotly", height = "240px")
    else plotOutput("arrival_static", height = "240px")
  )
  output$arrival_plotly <- renderPlotly(interval_plotly(arr_pred(), "Arrival"))
  output$arrival_static <- renderPlot(interval_plot(arr_pred(), "Arrival"))


  # Initially hide results
  results_visible <- reactiveVal(FALSE)

  # Show results when button is clicked
  observeEvent(input$submit, {
    results_visible(TRUE)
  })

  output$show_results <- reactive({
    results_visible()
  })

  outputOptions(output, "show_results", suspendWhenHidden = FALSE)


  output$analysis_results <- renderUI({

    req(user_flight_details())

    analysis <- user_flight_details()$analysis_type

    switch(

      analysis,

      ################################################################
      # 01. FLIGHT CANCELLATION PREDICTION
      ################################################################

      cancellation = tagList(

        card(
          card_header("01 | Flight Cancellation Prediction"),
          card_body(

            # TEAMMATE 1:
            # Add cancellation probability prediction here.

            h4(textOutput("prediction_result"))

          )
        ),

        br(),

        card(
          card_header("Logistic Regression Model"),
          card_body(

            # TEAMMATE 1:
            # Add model summary here.

            verbatimTextOutput("model_summary")

          )
        ),

        br(),

        card(
          card_header("Odds Ratios and 95% Confidence Intervals"),
          card_body(

            # TEAMMATE 1:
            # Add odds ratios and confidence intervals here.

            tableOutput("odds_table")

          )
        )

      ),

      ################################################################
      # 02. DEPARTURE DELAY ANALYSIS
      ################################################################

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

      ################################################################
      # 03. ARRIVAL DELAY ANALYSIS
      ################################################################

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

      ################################################################
      # 04. TAXI TIME AND DELAY ANALYSIS
      ################################################################

      taxi = tagList(

        card(
          card_header("04 | Taxi Time & Delay Diagnostics"),
          card_body(

            # TEAMMATE 4:
            # Investigate taxi-out contribution to departure delays.
            # Investigate taxi-in contribution to arrival delays.

            # Example outputs:
            # plotOutput("taxi_plot")
            # tableOutput("taxi_table")

          )
        ),

        br(),

        card(
          card_header("Taxi Effect Uncertainty"),
          card_body(

            # TEAMMATE 4:
            # Add uncertainty estimates for taxi effects.

            # Example:
            # tableOutput("taxi_uncertainty_table")

          )
        )

      )

    )

  })


}


shinyApp(ui = ui, server = server)
