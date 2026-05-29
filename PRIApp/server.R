library(shiny)
library(shinyjs)
library(tidyverse)
library(glue)
library(rpact)
library(shinyBS)
source("functions.R")

# Define server
server <- function(input, output, session) {
  # Reactive elements
  shinyjs::disable(id="zscore_calc_output")
  timing_vector <-
    reactive({
      if (input$n_peeks == "2") {
        c(input$T1_1, 1)
      } else if (input$n_peeks == "3") {
        c(input$T2_1, input$T2_2, 1)
      } else {
        c(input$T3_1, input$T3_2, input$T3_3, 1)
      }
    })

  futility_vector <-
    reactive({
      if (input$n_peeks == "2") {
        c(input$F1_1)
      } else if (input$n_peeks == "3") {
        c(input$F2_1, input$F2_2)
      } else {
        c(input$F3_1, input$F3_2, input$F3_3)
      }
    })

  df_es <- reactive({
    lbound_es <- input$bounds_es[1]
    ubound_es <- input$bounds_es[2]
    dist_es <- input$dist_es
    build_df_es(lbound_es, ubound_es, dist_es)
  })

  design_PRIAD <- reactive({
    getDesignGroupSequential(
      typeOfDesign = input$spending_function,
      alpha = .025,
      sided = 1,
      kMax = as.integer(input$n_peeks),
      informationRates = timing_vector(),
      futilityBounds = futility_vector()
    )
  })
 
  df_fixed <-
    reactive(compute_power_and_n_fixed(maxN = input$max_n, df_es = df_es(), scaling_factor=as.numeric(input$hypothesis)))

  df_PRIAD <-
    reactive(compute_power_and_n_PRIAD(design_PRIAD(), maxN = input$max_n, df_es = df_es(), scaling_factor=as.numeric(input$hypothesis)))

  df_stopping_prob <- reactive({
    compute_stopping_prob(design_PRIAD(), input$max_n, df_es(), scaling_factor=as.numeric(input$hypothesis))
  })

  summary_plots <- reactive(build_plots(
    df_PRIAD = df_PRIAD(),
    df_fixed = df_fixed(),
    df_stopping_prob = df_stopping_prob()
  ))

  design_summary <- reactive({
    compute_design_summary(df_PRIAD(), df_fixed(), df_es(), df_stopping_prob(), scaling_factor=as.numeric(input$hypothesis))
  })

  # Output Elements
  output$prereg_text <- renderUI({
    max_n <- input$max_n
    n_peeks <- input$n_peeks
    spending_functions <-
      list("P" = "Pocock (1977)", "OF" = "O'Brien-Fleming (1979)")
    spending_function <-
      spending_functions[[input$spending_function]]
    design_info <- design_PRIAD()
    HTML(
      glue(
        "<b>Copy and paste this paragraph in your pre-registration. Make sure that the rest of your pre-registration is sufficiently detailed!</b></br>Following our Pre-Registered Interim Analysis Design (PRIAD; André and Reinholtz 2024), we will collect up to {max_n} observations and perform {as.numeric(n_peeks)-1} interim analysis.<br/>
         We will test for significance at N = [{glue_collapse(round(design_info$informationRates*max_n),  sep = ', ')}].<br/>
         Following the {spending_function} correction, we will reject the null and stop data collection if p is respectively smaller than [{glue_collapse(round(design_info$stageLevels*2, digits=5), sep = ', ')}] at each of these stages."
      )
    )
  })

  zscore_calc <- function(tstat, dfs) {
    round(qnorm(pt(tstat, dfs)), 3)
    }

  output$sesoi_output <- renderUI({
    sesoi <- input$sesoi
    power <- input$desired_power/100
    design <-design_PRIAD()
    n <- round(compute_power_for_sesoi(design, sesoi, power))
    HTML(glue("For the PRIAD you have designed, you need to set Max N = {n} to have {power*100}% power to detect a SESOI of d = {sesoi}."))
  })
  
  output$plot_power_n_comparisons <- renderPlot({
    summary_plots()$power_n_comparisons
  })

  output$plot_expected_outcomes <- renderPlot({
    summary_plots()$expected_outcomes
  })

  output$power_n_summary_table <- renderTable(
    {
      design_summary()$power_n_summary_table
    },
    rownames = TRUE, align = "rcc", digits=3
  )

  output$stopping_prob_summary_table <- renderTable(
    {
      design_summary()$stopping_prob_summary_table
    },
    rownames = TRUE,
    sanitize.text.function = identity,
    align = "rccc"
  )

  output$summary_outro <- renderUI({
    HTML(design_summary()$summary_outro)
  })

  observeEvent(input$n_peeks, {
    updateTabsetPanel(inputId = "timing", selected = input$n_peeks)
    updateTabsetPanel(inputId = "futility", selected = input$n_peeks)
  })
  
  observeEvent(input$t_stat, {
    updateNumericInput(inputId = "zscore_calc_output", value=zscore_calc(input$t_stat,
                                                                         input$dfs)
    )
  })
  
  observeEvent(input$dfs, {
    updateNumericInput(inputId = "zscore_calc_output", value=zscore_calc(input$t_stat,
                                                                         input$dfs)
                       )
  })
}
