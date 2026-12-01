#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

bball2 <- readRDS("data/bball2.rds")

# model1 <- lm(POSTSEASON ~ ADJOE + ADJDE + WAB + BARTHAG + SEED, data = bball2)

library(shiny)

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
      
      numericInput("WAB", "WAB:",
                   min = -100, max = 100, value = 4, step = 0.01),
      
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
    {model1 <- lm(POSTSEASON ~ ADJOE + ADJDE + SEED + BARTHAG + WAB, 
                  data = bball2)
    new <- data.frame(ADJOE = input$ADJOE, 
                      ADJDE = input$ADJDE, 
                      SEED = as.character(input$SEED),
                      BARTHAG = input$BARTHAG,
                      WAB = input$WAB)
    pred_table <- predict(model1, newdata = new, interval = "prediction")
    colnames(pred_table) <- c("Predicted Elimination Round", 
                              "Earliest Possible Elimination Round", 
                              "Latest Possible Elimination Round")
    pred_table
    },
    # striped = TRUE,
    # spacing = "l",
    # align = "lccr",
    # digits = 4,
    # width = "90%",
    caption = "Predicted Elimination round"
  )
}

# Run the application 
shinyApp(ui = ui, server = server)
