library(shiny)

# UI Code
ui <- fluidPage(
  titlePanel("Use of Multiple Widgets"),
  
  sidebarLayout(
    sidebarPanel(
      # Widget 1: Slider Input
      sliderInput("num", 
                  "Select a Number:", 
                  min = 1, 
                  max = 100, 
                  value = 50),
      
      # Widget 2: Select Input
      selectInput("color", 
                  "Choose a Color:", 
                  choices = c("Red", "Blue", "Yellow", "Green", "Brown")),
      
      # Widget 3: Checkbox Input
      checkboxInput("showText", 
                    "Click Here?", 
                    value = FALSE),
      
      # Widget 4: Radio Buttons
      radioButtons("dist", 
                   "Distribution Type:", 
                   choices = c("Normal", "Uniform", "Exponential")),
      
      # Widget 5: Text Input
      textInput("name", 
                "Enter your name:", 
                placeholder = "Type here")
    ),
    
    mainPanel(
      textOutput("greeting"),
      plotOutput("distPlot")
    )
  )
)

# Server Code
server <- function(input, output) {
  
  output$greeting <- renderText({
    if (input$showText && input$name != "") {
      paste("Thank You,", input$name, "!!")
    } else if (input$showText) {
      "Thank You!"
    }
  })
  
  output$distPlot <- renderPlot({
    dist_type <- input$dist
    n <- input$num
    
    data <- switch(dist_type,
                   "Normal" = rnorm(n),
                   "Uniform" = runif(n),
                   "Exponential" = rexp(n))
    
    hist(data, main = paste(dist_type, "Distribution"), col = input$color, border = "white")
  })
}


# Run application
shinyApp(ui = ui, server = server)

# Launch the application
