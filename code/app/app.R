library(shiny)
library(ggplot2)

# Poker Results Analysis web app.
# Runs entirely in the browser via Shinylive (webR).

# The simulation function lives in var_sim.R (same folder as this file).
# It defines simulateVar(winrate, obs_winrate, standard_deviation, n), which returns a ggplot.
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
      numericInput("winrate",            "True winrate (bb/100)",       value = NA, width = "100%"),
      numericInput("obs_winrate",        "Observed winrate (bb/100)",   value = NA, width = "100%"),
      numericInput("standard_deviation", "Standard deviation (bb/100)", value = NA, min = 0, width = "100%"),
      numericInput("n",                  "Number of hands (n)",         value = NA, min = 1, step = 1, width = "100%"),
      actionButton("simulate", "Simulate", class = "btn-primary", width = "100%")
    )
  ),

  # Plot area: always on the page, centred, and kept square (height = width)
  tags$div(
    style = "max-width: 600px; margin: 0 auto 30px auto; border: 1px solid #ddd;",
    plotOutput("sim_plot", height = "auto")
  )
)

server <- function(input, output, session) {

  sim_result <- eventReactive(input$simulate, ignoreNULL = FALSE, {
    # Before Simulate is first pressed, show an empty plot
    if (is.null(input$simulate) || input$simulate == 0) return(ggplot() + theme_void())

    validate(need(exists("simulateVar", mode = "function"),
                  "simulateVar() was not found: check code/app/var_sim.R."))
    validate(need(!anyNA(c(input$winrate, input$standard_deviation, input$n)),
                  "Fill in the true winrate, standard deviation and number of hands."))
    validate(need(input$n >= 1, "Number of hands must be at least 1."))
    validate(need(input$standard_deviation >= 0, "Standard deviation can't be negative."))
    simulateVar(winrate            = input$winrate,
                obs_winrate        = input$obs_winrate,   # optional: blank = no dashed line
                standard_deviation = input$standard_deviation,
                n                  = input$n)
  })

  # Height follows the plot's current width, so it stays square at any screen size
  output$sim_plot <- renderPlot({
    sim_result()
  }, height = function() session$clientData$output_sim_plot_width)
}

shinyApp(ui, server)
