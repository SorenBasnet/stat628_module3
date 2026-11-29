
library(shiny)
library(ggplot2)
library(tidyverse)
library(readr)
library(xgboost)
library(Matrix)
library(bslib)


# Data logic and manipulation

####################################################################
####################################################################

data <- read_csv("/Users/sorenbasnet/Documents/Github/stat628_module3/data/data.csv")
data$month_f <- factor(format(as.Date(data$date), "%m"))

data$date <- as.Date(data$date)

list_of_airports <- c("ATL", "DFW", "ORD", "DEN", "LAX", "JFK", "MCO", "LAS", "MIA", "SFO")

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
          choices = list_of_airports
        ),
        
        col_widths = c(4, 4, 4)
      ),
      
      hr(),
      
      layout_columns(
        
        dateInput(
          "flight_date",
          "Flight Date",
          value = Sys.Date(),
          min = Sys.Date()
        ),
        
        numericInput(
          "departure_hour",
          "Scheduled Departure Hour",
          value = 12,
          min = 0,
          max = 23
        ),
        
        col_widths = c(6, 6)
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
      flight_date = input$flight_date,
      departure_hour = input$departure_hour,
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
            
            # TEAMMATE 2:
            # Predict whether flight departs on time.
            # Predict departure delay in minutes.
            # Delay can be negative (early departure).
            
            # Example outputs:
            # textOutput("departure_prediction")
            # textOutput("departure_delay")
            
          )
        ),
        
        br(),
        
        card(
          card_header("Departure Prediction Uncertainty"),
          card_body(
            
            # TEAMMATE 2:
            # Add confidence/prediction intervals here.
            
            # Example:
            # plotOutput("departure_interval_plot")
            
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
            
            # TEAMMATE 3:
            # Predict whether flight arrives on time.
            # Predict arrival delay in minutes.
            # Delay can be negative (early arrival).
            
            # Example outputs:
            # textOutput("arrival_prediction")
            # textOutput("arrival_delay")
            
          )
        ),
        
        br(),
        
        card(
          card_header("Arrival Prediction Uncertainty"),
          card_body(
            
            # TEAMMATE 3:
            # Add confidence/prediction intervals here.
            
            # Example:
            # plotOutput("arrival_interval_plot")
            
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

















