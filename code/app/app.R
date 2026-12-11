library(shiny)
library(ggplot2)

# Poker Results Analysis web app.
# Runs entirely in the browser via Shinylive (webR).

# The simulation function lives in var_sim.R (same folder as this file).
# It should define var_sim(input_text) and return a ggplot object.
if (file.exists("var_sim.R")) source("var_sim.R")

ui <- fluidPage(
  tags$h1("Poker Results Analysis"),

  tags$p(
    "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod ",
    "tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, ",
    "quis nostrud exercitation ullamco laboris nisi ut aliquip ex ea commodo ",
    "consequat. Duis aute irure dolor in reprehenderit in voluptate velit esse ",
    "cillum dolore eu fugiat nulla pariatur. Excepteur sint occaecat cupidatat non ",
    "proident, sunt in culpa qui officia deserunt mollit anim id est laborum."
  ),

  # Text box with an attached button, styled like Shiny's file upload box
  tags$div(
    class = "form-group shiny-input-container",
    style = "max-width: 400px;",
    tags$label(`for` = "sim_input", "Simulation input"),
    tags$div(
      class = "input-group",
      tags$input(id = "sim_input", type = "text", class = "form-control",
                 placeholder = "Enter a value"),
      tags$span(
        class = "input-group-btn",
        actionButton("simulate", "Simulate", class = "btn-default")
      )
    )
  ),

  plotOutput("sim_plot")
)

server <- function(input, output, session) {

  sim_result <- eventReactive(input$simulate, {
    validate(need(exists("var_sim", mode = "function"),
                  "var_sim() is not available yet: create code/app/var_sim.R."))
    var_sim(input$sim_input)
  })

  output$sim_plot <- renderPlot({
    sim_result()
  })
}

shinyApp(ui, server)
