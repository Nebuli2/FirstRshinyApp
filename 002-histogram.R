####################################
# Data Professor                   #
# http://youtube.com/dataprofessor #
# http://github.com/dataprofessor  #
####################################

# Modified from https://shiny.rstudio.com/tutorial/written-tutorial/lesson1/

library(shiny)
library(ggplot2)
library(usethis)
data(airquality)

# Define UI for app that draws a histogram ----
ui <- fluidPage(
  
  # App title ----
  titlePanel("Ozone level!"),
  
  # Sidebar layout with input and output definitions ----
  sidebarLayout(
    
    # Sidebar panel for inputs ----
    sidebarPanel(
      
      # Input: Slider for the number of bins ----
      sliderInput(inputId = "bins",
                  label = "Number of bins:",
                  min = 0,
                  max = 50,
                  value = 30, 
                  step = 5),
      
      shiny::selectInput( 
        inputId = "colorSelect", 
        label = tags$h1("Select a color:"), 
        list("Bleu" = "steelblue", "Noir" = "black", "Vert" = "green"), 
        multiple = FALSE 
      )
      
    ),
    
    # Main panel for displaying outputs ----
    mainPanel(
      
      # Output: Histogram ----
      plotOutput(outputId = "distPlot"),
      plotOutput(outputId = "dotPlot")
      
    )
  )
)

# Define server logic required to draw a histogram ----
server <- function(input, output) {
  
  
  output$distPlot <- renderPlot({
    
    x    <- airquality$Ozone
    x    <- na.omit(x)
    bins <- seq(min(x), max(x), length.out = input$bins + 1)
    
    hist(x, breaks = bins, col = "#75A", border = "black",
         xlab = "Ozone level",
         main = "Histogram of Ozone level")
    
  }) # distPlot
  
  output$distPlot <- renderPlot({
    
    ggplot(data = na.omit(airquality), aes(x = Ozone, y = Wind)) +
      geom_point(color = input$colorSelect)
    
  }) # dotPlot
  
  
}

# Create Shiny app ----
shinyApp(ui = ui, server = server)