
library(shiny)
library(ggplot2)
library(tidyverse)
library(readr)
library(xgboost)
library(Matrix)

#data1 <- read_csv("/Users/sorenbasnet/Documents/Github/stat628_module3/data/airlines_2023_9.csv")
#data2 <- read_csv("/Users/sorenbasnet/Documents/Github/stat628_module3/data/airlines_2023_10.csv")
#data3 <- read_csv("/Users/sorenbasnet/Documents/Github/stat628_module3/data/airlines_2023_11.csv")
#data4 <- read_csv("/Users/sorenbasnet/Documents/Github/stat628_module3/data/airlines_2023_12.csv")

#data <- bind_rows(data1, data2, data3, data4)
#rm(data1, data2, data3, data4)

data <- read_csv("/Users/sorenbasnet/Documents/Github/stat628_module3/data/data.csv")
data$month_f <- factor(format(as.Date(data$date), "%m"))

data$date <- as.Date(data$date)

data$holiday_window <- as.integer(
  sapply(data$date, function(d) min(abs(as.numeric(d - holidays$holiday_date))) <= 5)
)


list_of_airports <- c("ATL", "DFW", "ORD", "DEN", "LAX", "JFK", "MCO", "LAS", "MIA", "SFO")

ui <- fluidPage(

  titlePanel("Flight Info Desk"),

  # User form
  wellPanel(
            fluidRow(
                     column(4,
                            selectInput("carrier", "Airline Carrier : ",
                                        choices = c("American Airlines" = "AA",
                                                    "Delta Air Lines" = "DL",
                                                    "United Air Lines" = "UA")),
                            selectInput("origin", "Origin Airport : ", choices = list_of_airports)),
                            column(4,
                                   selectInput("dest", "Destination Airport", choices = list_of_airports),
                                   dateInput("flight_date", "Flight Date :", value = Sys.Date())),
                     column(4, numericInput("departure_hour", "Scheduled Departure Hour (0-23) : ", value = 12, min = 0,  max = 23))
                     ),
                     actionButton("submit", "Analyze my flight", class="btn-primary")
                     ),

  hr(),

  h4(textOutput("prediction_result")),


  h3("Logistic Regression Model"),

  verbatimTextOutput("model_summary"),

  hr(),

  h3("Odds Ratios and 95% Confidence Intervals"),

  tableOutput("odds_table")

)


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
      #flight_date = input$flight_date,
      #departure_hour = input$departure_hour,
      stringsAsFactors = FALSE
    )
  })


  # run predict() + format the probabillity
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

}


shinyApp(ui = ui, server = server)

















