# Necessary libraries
library(shiny)
library(palmerpenguins)
library(ggplot2)
library(dplyr)

# UI Code
ui <- fluidPage(
  titlePanel("Palmer Penguins Explorer"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("filter_type", "Filter by:",
                  choices = c("Species", "Sex")),
      
      uiOutput("filter_value"),
      
      selectInput("x_var", "X-axis variable:",
                  choices = names(select_if(penguins, is.numeric)),
                  selected = "bill_length_mm"),
      
      selectInput("y_var", "Y-axis variable:",
                  choices = names(select_if(penguins, is.numeric)),
                  selected = "flipper_length_mm")
    ),
    
    mainPanel(
      plotOutput("scatterPlot")
    )
  )
)

# Server Code
server <- function(input, output, session) {
  
  # Dynamic UI for filter values
  output$filter_value <- renderUI({
    choices <- if (input$filter_type == "Species") {
      unique(na.omit(penguins$species))
    } else {
      unique(na.omit(penguins$sex))
    }
    
    selectInput("filter_value_input", paste("Select", input$filter_type, ":"),
                choices = choices)
  })
  
  # Reactive filtered data
  filtered_data <- reactive({
    req(input$filter_value_input)
    
    if (input$filter_type == "Species") {
      filter(penguins, species == input$filter_value_input)
    } else {
      filter(penguins, sex == input$filter_value_input)
    }
  })
  
  # Render scatterplot
  output$scatterPlot <- renderPlot({
    df <- filtered_data()
    
    ggplot(df, aes_string(x = input$x_var, y = input$y_var)) +
      geom_point(aes(color = species), size = 3, alpha = 0.7) +
      theme_minimal() +
      labs(title = "Penguin Measurements",
           x = input$x_var,
           y = input$y_var)
  })
}

# Run application
shinyApp(ui = ui, server = server)