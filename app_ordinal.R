#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(foreign)
library(ggplot2)
library(MASS)
#library(Hmisc)
library(reshape2)

bball <- read.csv("data/bball_ordinal.csv")
bball$POSTSEASON <- factor(bball$POSTSEASON,
                           levels = c('Not_in_MM',
                                      'R68' , 'R64',
                                      'R32','S16',
                                      'E8', 'F4',
                                      '2ND', 'Champions'))
bball$SEED <- as.factor(bball$SEED)
# Define UI for application that draws a histogram
ui <- fluidPage(
  
  # Application title
  titlePanel("March Madness Predictions"),
  
  # Sidebar with a slider input for number of bins 
  wellPanel(
    numericInput("SEED", "SEED:",
                 min = 1, max = 16, value = 5, step = 1),
    
    numericInput("ADJOE", "ADJOE:",
                 min = 0, max = 200, value = 110, step = 0.1),
    
    numericInput("ADJDE", "ADJDE:",
                 min = 0, max = 200, value = 95, step = 0.1),
    
    numericInput("BARTHAG", "BARTHAG:",
                 min = 0, max = 1, value = 0.9, step = 0.0001),
    
    tableOutput(outputId = "summarytable")
    
    # Show a plot of the generated distribution
    # mainPanel(
    #    plotOutput("distPlot")
    # )
  )
  # DT::dataTableOutput("Results", width = "50%", height = "auto")
)

# Define server logic required to draw a histogram
server <- function(input, output) {
  
  output$summarytable <- renderTable(
    {ordinal_model_minus_WAB <- polr(POSTSEASON ~ ADJOE + ADJDE + BARTHAG + SEED,
                                     data = bball, Hess=TRUE)
    
    new <- data.frame(ADJOE = input$ADJOE, 
                      ADJDE = input$ADJDE, 
                      SEED = input$SEED,
                      BARTHAG = input$BARTHAG
                      )
    new$SEED <- as.factor(new$SEED)
    pred_table <-  as.data.frame(predict(ordinal_model_minus_WAB, new,
                                         type = "probs"))
     colnames(pred_table) <- c("Probability of Elimination")
     Round <- levels(bball$POSTSEASON)
     pred_table <- cbind(Round, pred_table)
    pred_table
    },
    # striped = TRUE,
    # spacing = "l",
    # align = "lccr",
    digits = 4,
    # width = "90%",
    #caption = "Predicted Elimination round"
  )
}

# Run the application 
shinyApp(ui = ui, server = server)
