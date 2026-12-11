library(shiny)

# Template web app for poker session results.
# Runs entirely in the browser via Shinylive (webR): an uploaded CSV is read
# locally and is never sent to a server.

ui <- fluidPage(
  titlePanel("Poker Results Analysis"),
  sidebarLayout(
    sidebarPanel(
      fileInput("csv", "Upload your sessions CSV", accept = ".csv"),
      uiOutput("column_picker")
    ),
    mainPanel(
      uiOutput("upload_note"),
      tabsetPanel(
        tabPanel("Data",      tableOutput("data_head")),
        tabPanel("Histogram", plotOutput("hist")),
        tabPanel("Summary",   verbatimTextOutput("summary"))
      )
    )
  )
)

server <- function(input, output, session) {

  data <- reactive({
    req(input$csv)
    read.csv(input$csv$datapath)
  })

  numeric_cols <- reactive({
    names(Filter(is.numeric, data()))
  })

  output$upload_note <- renderUI({
    if (is.null(input$csv)) {
      p("Upload your sessions CSV to get started. The file stays in your browser.")
    }
  })

  output$column_picker <- renderUI({
    req(numeric_cols())
    selectInput("column", "Numeric column", choices = numeric_cols())
  })

  output$data_head <- renderTable({
    head(data(), 20)
  })

  output$hist <- renderPlot({
    req(input$column)
    hist(data()[[input$column]], main = input$column, xlab = input$column)
  })

  output$summary <- renderPrint({
    req(input$column)
    summary(data()[[input$column]])
  })
}

shinyApp(ui, server)
