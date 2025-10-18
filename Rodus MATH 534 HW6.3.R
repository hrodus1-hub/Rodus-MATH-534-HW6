# Necessary libraries
library(shiny)
library(dplyr)
library(lubridate)
library(plotly)
library(macleish)

# Helper function to get min and max dates
get_date_range <- function(df) {
  range(df$when, na.rm = TRUE)
}

# UI Code
ui <- fluidPage(
  titlePanel("MacLeish Weather Data Viewer"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("station", "Select Weather Station:",
                  choices = c("Whately" = "whately_2015", "Orchard" = "orchard_2015")),
      
      uiOutput("date_ui")
    ),
    
    mainPanel(
      plotlyOutput("weatherPlot", height = "600px")
    )
  )
)

# Server Code
server <- function(input, output, session) {
  
  # Reactive expression to get selected dataset
  selected_data <- reactive({
    if (input$station == "whately_2015") {
      whately_2015
    } else {
      orchard_2015
    }
  })
  
  # Update date range input based on selected station
  output$date_ui <- renderUI({
    dates <- get_date_range(selected_data())
    dateRangeInput("date_range", "Select Date Range:",
                   start = dates[1],
                   end = dates[2],
                   min = dates[1],
                   max = dates[2])
  })
  
  # Filtered data based on selected date range
  filtered_data <- reactive({
    req(input$date_range)
    df <- selected_data()
    df %>%
      filter(when >= input$date_range[1], when <= input$date_range[2])
  })
  
  # Render plot
  output$weatherPlot <- renderPlotly({
    df <- filtered_data()
    
    plot_ly(df, x = ~when) %>%
      add_lines(y = ~temperature, name = "Temperature (°C)", line = list(color = "tomato")) %>%
      add_lines(y = ~rel_humidity, name = "Humidity (%)", yaxis = "y2", line = list(color = "skyblue")) %>%
      layout(
        title = paste("Weather Data -", input$station),
        xaxis = list(title = "Date/Time"),
        yaxis = list(title = "Temperature (°C)", side = "left"),
        yaxis2 = list(title = "Humidity (%)", overlaying = "y", side = "right"),
        legend = list(x = 0.1, y = 1)
      )
  })
}

# Run application
shinyApp(ui = ui, server = server)