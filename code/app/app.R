library(shiny)
library(ggplot2)

# Poker Results Analysis web app.
# Runs entirely in the browser via Shinylive (webR).

# The simulation function lives in var_sim.R (same folder as this file).
# simulateVar() runs the simulation; plotVarSim() draws it with the chosen view options.
if (file.exists("var_sim.R")) source("var_sim.R")

# Loading spinner shown over the plot while a simulation runs, and the
# Simulate button disabled until it finishes
loading_css <- "
  #plot_box { position: relative; }
  #sim_spinner {
    display: none; position: absolute; inset: 0; z-index: 10;
    background: rgba(255, 255, 255, 0.7);
    align-items: center; justify-content: center;
  }
  #sim_spinner.active { display: flex; }
  #sim_spinner .circle {
    width: 60px; height: 60px; border-radius: 50%;
    border: 6px solid #ddd; border-top-color: #337ab7;
    animation: sim-spin 0.9s linear infinite;
  }
  @keyframes sim-spin { to { transform: rotate(360deg); } }

  /* Plot and options box side by side, centred */
  #plot_row {
    display: flex; flex-wrap: wrap; justify-content: center;
    align-items: flex-start; gap: 20px; margin: 0 auto 30px auto;
  }
  #plot_box { flex: 1 1 400px; max-width: 600px; border: 1px solid #ddd; }
  #options_box {
    flex: 0 0 200px; aspect-ratio: 1 / 1; box-sizing: border-box;
    padding: 15px; border: 1px solid #ddd; border-radius: 4px; background: #f5f5f5;
  }
  #options_box h4 { margin-top: 0; }

  /* Checkboxes styled as on/off toggle switches */
  .toggle-switch .checkbox { margin: 12px 0; }
  .toggle-switch label { padding-left: 0; display: flex; align-items: center; gap: 10px; }
  .toggle-switch input[type=checkbox] {
    appearance: none; -webkit-appearance: none; position: relative; margin: 0;
    flex: 0 0 auto; width: 38px; height: 22px; border-radius: 11px;
    background: #ccc; cursor: pointer; transition: background 0.2s;
  }
  .toggle-switch input[type=checkbox]::before {
    content: ''; position: absolute; top: 3px; left: 3px;
    width: 16px; height: 16px; border-radius: 50%; background: white;
    transition: transform 0.2s;
  }
  .toggle-switch input[type=checkbox]:checked { background: #337ab7; }
  .toggle-switch input[type=checkbox]:checked::before { transform: translateX(16px); }
"

loading_js <- "
  $(function() {
    var running = false;
    function start() {
      running = true;
      $('#simulate').prop('disabled', true);
      $('#sim_spinner').addClass('active');
    }
    function stop() {
      running = false;
      $('#simulate').prop('disabled', false);
      $('#sim_spinner').removeClass('active');
    }
    // Lock as soon as Simulate is clicked; unlock when the server is idle again
    $(document).on('click', '#simulate', start);
    $(document).on('shiny:idle', function() { if (running) stop(); });
  });
"

ui <- fluidPage(
  tags$head(tags$style(HTML(loading_css)), tags$script(HTML(loading_js))),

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
      numericInput("winrate",            "True winrate (BB/100)",       value = NA, width = "100%"),
      numericInput("obs_winrate",        "Observed winrate (BB/100)",   value = NA, width = "100%"),
      numericInput("standard_deviation", "Standard deviation (BB/100)", value = NA, min = 0, width = "100%"),
      numericInput("n",                  "Number of hands (n)",         value = NA, min = 1, step = 1, width = "100%"),
      actionButton("simulate", "Simulate", class = "btn-primary", width = "100%")
    )
  ),

  # Plot (square, height = width) with a square options box to its right.
  # On narrow screens the options box wraps underneath the plot.
  tags$div(
    id = "plot_row",
    tags$div(
      id = "plot_box",
      plotOutput("sim_plot", height = "auto"),
      tags$div(id = "sim_spinner", tags$div(class = "circle"))
    ),
    # View options redraw the current simulation without re-running it
    tags$div(
      id = "options_box",
      tags$h4("Options"),
      tags$div(class = "toggle-switch",
               checkboxInput("show_lines", "Simulated runs", value = TRUE)),
      tags$div(class = "toggle-switch",
               checkboxInput("show_ci", "Distribution overlay", value = TRUE)),
      tags$div(class = "toggle-switch",
               checkboxInput("show_obs", "Observed winrate", value = TRUE))
    )
  )
)

server <- function(input, output, session) {

  sim_result <- eventReactive(input$simulate, ignoreNULL = FALSE, {
    # Before Simulate is first pressed there's nothing to plot
    if (is.null(input$simulate) || input$simulate == 0) return(NULL)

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
    sim <- sim_result()
    if (is.null(sim)) return(ggplot() + theme_void())
    plotVarSim(sim,
               show_lines = isTRUE(input$show_lines),
               show_ci    = isTRUE(input$show_ci),
               show_obs   = isTRUE(input$show_obs))   # no line if no observed winrate was given
  },height = function() session$clientData$output_sim_plot_width)
}

shinyApp(ui, server)
