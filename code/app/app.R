library(shiny)
library(ggplot2)

# Poker Results Analysis web app.
# Runs entirely in the browser via Shinylive (webR).

# The simulation function lives in var_sim.R (same folder as this file).
# It should define var_sim(winrate, ons_winrate, varience, n) and return a ggplot object.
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

  # Simulation inputs in a centred box, with the Simulate button underneath
  tags$div(
    style = "max-width: 400px; margin: 30px auto;",
    wellPanel(
      numericInput("winrate",     "winrate",     value = NA, width = "100%"),
      numericInput("ons_winrate", "ons_winrate", value = NA, width = "100%"),
      numericInput("varience",    "varience",    value = NA, width = "100%"),
      numericInput("n",           "n",           value = NA, min = 1, step = 1, width = "100%"),
      actionButton("simulate", "Simulate", class = "btn-primary", width = "100%")
    )
  ),

  plotOutput("sim_plot")
)

server <- function(input, output, session) {

  sim_result <- eventReactive(input$simulate, {
    validate(need(exists("var_sim", mode = "function"),
                  "var_sim() is not available yet: create code/app/var_sim.R."))
    validate(need(!anyNA(c(input$winrate, input$ons_winrate, input$varience, input$n)),
                  "Fill in all four inputs, then press Simulate."))
    var_sim(winrate     = input$winrate,
            ons_winrate = input$ons_winrate,
            varience    = input$varience,
            n           = input$n)
  })

  output$sim_plot <- renderPlot({
    sim_result()
  })
}

shinyApp(ui, server)
