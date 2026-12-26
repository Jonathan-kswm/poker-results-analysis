library(shiny)
library(ggplot2)

# Poker Results Analysis web app.
# Runs entirely in the browser via Shinylive (webR).

# The simulation function lives in var_sim.R (same folder as this file).
# simulateVar() runs the simulation; plotVarSim() draws it with the chosen view options.
if (file.exists("var_sim.R")) source("var_sim.R")

# markupBB(), markupCashFromStats() and plotMarkup() for the mark up calculator
# live in markup.R
source("markup.R")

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

  /* Inputs in a column on the left, results on the right.
     On narrow screens the results wrap underneath the inputs. */
  .tool_row { display: flex; flex-wrap: wrap; align-items: flex-start; gap: 30px; margin: 20px 0 30px 0; }
  .input_col { flex: 0 0 300px; }
  .result_col { flex: 1 1 0; min-width: 0; }
  .result_col > * { max-width: 600px; margin-left: auto; margin-right: auto; }
  @media (max-width: 767px) {
    .input_col, .result_col { flex: 1 1 100%; }
  }
  #plot_box { border: 1px solid #ddd; }
  /* Graph options in a row just below the graph */
  #options_box {
    display: flex; flex-wrap: wrap; align-items: center; gap: 0 25px;
    margin-top: 15px; padding: 5px 15px;
    border: 1px solid #ddd; border-radius: 4px; background: #f5f5f5;
  }
  #options_box h4 { flex: 0 0 100%; margin: 10px 0 0 0; }
  #options_box .form-group { width: auto; margin-bottom: 0; }
  .output_box {
    min-height: 60px; padding: 10px; margin-bottom: 20px;
    background: white; border: 1px solid #ddd; border-radius: 4px;
  }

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
  /* BB / £ switch: the unit is written on the circle itself */
  .unit-switch { display: flex; justify-content: flex-end; }
  .unit-switch .checkbox { margin: 0; }
  .unit-switch.toggle-switch input[type=checkbox] {
    width: 60px; height: 32px; border-radius: 16px; background: #337ab7;
  }
  .unit-switch.toggle-switch input[type=checkbox]::before {
    content: 'BB'; width: 26px; height: 26px;
    color: #333; font-size: 12px; font-weight: bold;
    line-height: 26px; text-align: center;
  }
  .unit-switch.toggle-switch input[type=checkbox]:checked::before {
    content: '£'; font-size: 16px; transform: translateX(28px);
  }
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

# One tab per tool in a bar at the top of the page
ui <- navbarPage(
  title = "Poker Results Analysis",
  collapsible = TRUE,   # tabs fold into a menu button on narrow screens
  header = tags$head(tags$style(HTML(loading_css)), tags$script(HTML(loading_js))),

  tabPanel(
    "Variance Simulator",

    tags$p(
      "Lorem ipsum dolor sit amet, consectetur adipiscing elit, sed do eiusmod ",
      "tempor incididunt ut labore et dolore magna aliqua. Ut enim ad minim veniam, ",
      "quis nostrud exercitation ullamco laboris nisi ut aliquip ex ea commodo ",
      "consequat. Duis aute irure dolor in reprehenderit in voluptate velit esse ",
      "cillum dolore eu fugiat nulla pariatur. Excepteur sint occaecat cupidatat non ",
      "proident, sunt in culpa qui officia deserunt mollit anim id est laborum."
    ),

    tags$div(
      class = "tool_row",
      tags$div(
        class = "input_col",
        wellPanel(
          numericInput("winrate",            "True winrate (BB/100)",       value = NA, width = "100%"),
          numericInput("obs_winrate",        "Observed winrate (BB/100)",   value = NA, width = "100%"),
          numericInput("standard_deviation", "Standard deviation (BB/100)", value = NA, min = 0, width = "100%"),
          numericInput("n",                  "Number of hands (n)",         value = NA, min = 1, step = 1, width = "100%"),
          actionButton("simulate", "Simulate", class = "btn-primary", width = "100%")
        )
      ),
      tags$div(
        class = "result_col",
        # Square plot (height = width)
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
  ),

  tabPanel(
    "Markup Calculator",

    tags$h2("Cash Game Mark Up Calculator", style = "text-align: center;"),

    tags$div(
      class = "tool_row",
      tags$div(
        class = "input_col",
        wellPanel(
          # Off = BB, on = £
          tags$div(class = "toggle-switch unit-switch",
                   checkboxInput("markup_in_pounds", label = NULL, value = FALSE)),
          conditionalPanel(
            "!input.markup_in_pounds",
            numericInput("markup_winrate",      "Winrate (BB/100)",    value = NA, width = "100%"),
            numericInput("markup_deal_hands",   "Deal hands",          value = NA, min = 1, step = 1, width = "100%"),
            numericInput("markup_stake",        "Total stake (BB)",    value = NA, min = 0, width = "100%"),
            numericInput("markup_sd",           "SD (BB/100, optional)", value = NA, min = 0, width = "100%"),
            numericInput("markup_sample_hands", "Sample hands (optional)", value = NA, min = 1, step = 1, width = "100%")
          ),
          conditionalPanel(
            "input.markup_in_pounds",
            numericInput("cash_winrate",        "Winrate (£/hour)",         value = NA, width = "100%"),
            numericInput("cash_sd",             "SD (£, for one hour)",     value = NA, min = 0, width = "100%"),
            numericInput("cash_sample_hours",   "Hours played (sample)",    value = NA, min = 0, width = "100%"),
            numericInput("cash_deal_hours",     "Deal hours",               value = NA, min = 0, width = "100%"),
            numericInput("cash_stake",          "Total stake (£)",          value = NA, min = 0, width = "100%"),
            numericInput("cash_investor_share", "Investor's share (%)",     value = 50, min = 0, max = 100, width = "100%"),
            numericInput("cash_edge_split",     "Edge kept by player (%)",  value = 50, min = 0, max = 100, width = "100%"),
            helpText("Use results from one game type (blind level) only.")
          )
        )
      ),
      # Result, then the price of each share of the stake, in the selected unit
      tags$div(
        class = "result_col",
        tags$div(
          tags$label("Output"),
          conditionalPanel("!input.markup_in_pounds",
                           tags$div(class = "output_box", uiOutput("markup_result"))),
          conditionalPanel("input.markup_in_pounds",
                           tags$div(class = "output_box", uiOutput("cash_result")))
        ),
        conditionalPanel(
          "input.markup_in_pounds",
          style = "text-align: center;",
          radioButtons("cash_markup_type", "Markup shown in the chart", inline = TRUE,
                       choices = c("Breakeven" = "breakeven", "Shared" = "shared", "Careful" = "careful"),
                       selected = "shared")
        ),
        plotOutput("markup_plot", height = "450px")
      )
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

  # BB mode: recalculates as soon as the three required inputs are filled in
  markup_bb <- reactive({
    req(!is.na(input$markup_winrate),
        !is.na(input$markup_deal_hands),
        !is.na(input$markup_stake))
    validate(need(input$markup_deal_hands > 0, "Deal hands must be more than 0."))
    validate(need(input$markup_stake > 0, "Total stake must be more than 0."))
    validate(need(is.na(input$markup_sd) || input$markup_sd >= 0,
                  "Standard deviation can't be negative."))
    validate(need(is.na(input$markup_sample_hands) || input$markup_sample_hands > 0,
                  "Sample hands must be more than 0."))

    markupBB(winrate       = input$markup_winrate,
             hands_in_deal = input$markup_deal_hands,
             total_stake   = input$markup_stake,
             sd            = input$markup_sd,
             sample_hands  = input$markup_sample_hands)
  })

  output$markup_result <- renderUI({
    result <- markup_bb()
    tagList(
      tags$div(sprintf("Markup: %.3f", result$markup)),
      if (!is.na(result$SE))
        tags$div(sprintf("Winrate standard error: %.2f BB/100", result$SE))
    )
  })

  # £ mode: needs every input, and keeps the function's warnings to show on the page
  markup_cash <- reactive({
    req(!is.na(input$cash_winrate),
        !is.na(input$cash_sd),
        !is.na(input$cash_sample_hours),
        !is.na(input$cash_deal_hours),
        !is.na(input$cash_stake))
    validate(need(input$cash_sd >= 0, "Standard deviation can't be negative."))
    validate(need(input$cash_sample_hours > 0, "Hours played must be more than 0."))
    validate(need(input$cash_deal_hours > 0, "Deal hours must be more than 0."))
    validate(need(input$cash_stake > 0, "Total stake must be more than 0."))
    is_percent <- function(x) !is.na(x) && x >= 0 && x <= 100
    validate(need(is_percent(input$cash_investor_share),
                  "Investor's share must be from 0 to 100%."))
    validate(need(is_percent(input$cash_edge_split),
                  "Edge kept by player must be from 0 to 100%."))

    warnings <- character(0)
    result <- withCallingHandlers(
      markupCashFromStats(mu             = input$cash_winrate,
                          sigma          = input$cash_sd,
                          total_hours    = input$cash_sample_hours,
                          deal_hours     = input$cash_deal_hours,
                          total_stake    = input$cash_stake,
                          investor_share = input$cash_investor_share / 100,
                          edge_split     = input$cash_edge_split / 100),
      warning = function(w) {
        # Swap the function's variable names for the wording used on the page
        msg <- sub("^mu ", "Winrate ", conditionMessage(w))
        msg <- sub("^careful_markup ", "Careful markup ", msg)
        warnings <<- c(warnings, msg)
        invokeRestart("muffleWarning")
      })
    result$markups <- c(breakeven = result$breakeven_markup,
                        shared    = result$shared_markup,
                        careful   = result$careful_markup)
    result$warnings <- warnings
    result
  })

  output$cash_result <- renderUI({
    result <- markup_cash()
    pounds <- function(x) {
      paste0(if (x < 0) "-", "£", format(round(abs(x), 2), nsmall = 2, big.mark = ",", scientific = FALSE))
    }
    result_row <- function(label, type) {
      tags$tr(tags$td(label),
              tags$td(sprintf("%.3f", result$markups[[type]])),
              tags$td(pounds(result$investor_price[[type]])))
    }
    tagList(
      tags$table(
        class = "table table-condensed",
        tags$thead(tags$tr(tags$th(""), tags$th("Markup"), tags$th("Investor pays"))),
        tags$tbody(result_row("Breakeven", "breakeven"),
                   result_row("Shared", "shared"),
                   result_row("Careful", "careful"))
      ),
      tags$div(paste0("Winrate standard error: ", pounds(result$se), "/hour")),
      lapply(result$warnings, function(w) tags$div(class = "text-danger", w))
    )
  })

  output$markup_plot <- renderPlot({
    in_pounds <- isTRUE(input$markup_in_pounds)
    # Input errors already show in the output box, so just leave the plot blank
    result <- tryCatch(if (in_pounds) markup_cash() else markup_bb(),
                       shiny.silent.error = function(e) req(FALSE))
    markup <- if (in_pounds) result$markups[[input$cash_markup_type]] else result$markup
    validate(need(markup > 0, "No price to show: this markup is 0 or less."))
    if (in_pounds) plotMarkup(markup, input$cash_stake, unit = "£")
    else plotMarkup(markup, input$markup_stake, unit = "BB")
  })
}

shinyApp(ui, server)
