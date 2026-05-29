library(shiny)
library(shinyBS)
library(shinycssloaders)
source("functions.R")

timing_tabs <- tabsetPanel(
  id = "timing",
  type = "hidden",
  tabPanel(
    "2",
    fluidRow(column(
      numericInput("T1_1", "Peek 1", value = .5, min = .05, max = .95, step = .05),
      width = 3
    ))
  ),
  tabPanel(
    "3",
    fluidRow(
      column(numericInput("T2_1", "Peek 1", value = .33, min = .05, max = .95, step = .05), width = 3),
      column(numericInput("T2_2", "Peek 2", value = .66, min = .05, max = .95, step = .05),
             width =
               3
      )
    )
  ),
  tabPanel(
    "4",
    fluidRow(
      column(numericInput("T3_1", "Peek 1", value = .25, min = .05, max = .95, step = .05), width = 3),
      column(numericInput("T3_2", "Peek 2", value = .50, min = .05, max = .95, step = .05),
             width =
               3
      ),
      column(numericInput("T3_3", "Peek 3", value = .75, min = .05, max = .95, step = .05),
             width =
               3
      )
    )
  )
)

futility_tabs <- tabsetPanel(
  id = "futility",
  type = "hidden",
  tabPanel(
    "2",
    fluidRow(column(
      numericInput("F1_1", "Peek 1", value = -99),
      width = 3
    ))
  ),
  tabPanel(
    "3",
    fluidRow(
      column(numericInput("F2_1", "Peek 1", value = -99), width = 3),
      column(numericInput("F2_2", "Peek 2", value = -99),
             width =
               3
      )
    )
  ),
  tabPanel(
    "4",
    fluidRow(
      column(numericInput("F3_1", "Peek 1", value = -99), width = 3),
      column(numericInput("F3_2", "Peek 2", value = -99),
             width =
               3
      ),
      column(numericInput("F3_3", "Peek 3", value = -99),
             width =
               3
      )
    )
  )
)

priad_design_tab <- tabPanel(
  "Choice of PRIAD",
  tags$head(tags$style( HTML(' .nav {margin-bottom:15px;}'))),
  h4("Decision 1: Max N"),
  numericInput(
    inputId = "max_n",
    label = NULL,
    value = 600,
    min = 0
  ),
  bsTooltip("max_n", "The maximum number of observations (across all cells of your design) that the design will collect.", trigger = 'hover'),
  h4("Decision 2: Number of Stages"),
  radioButtons(
    inputId = "n_peeks",
    label = NULL,
    choices = c(2, 3, 4),
    selected = 2,
    inline = TRUE
  ),
  h4("Decision 3: Timing of Peeks"),
  timing_tabs,
  bsTooltip("T1_1", "The timing of the peek(s), in fraction of total data. Must be between 0 and .99, and increasing over peeks", trigger = 'hover'),
  bsTooltip("T2_1", "The timing of the peek(s), in fraction of total data. Must be between 0 and .99, and increasing over peeks", trigger = 'hover'),
  bsTooltip("T3_1", "The timing of the peek(s), in fraction of total data. Must be between 0 and .99, and increasing over peeks", trigger = 'hover'),
  
  h4("Decision 4: Correction"),
  selectInput(
    inputId = "spending_function",
    label = NULL,
    choices = list("Pocock" = "P", "O'Brien-Fleming" = "OF"),
    selected = "P"
  ),
  h4("Decision 5: Futility Thresholds"),
  futility_tabs,
  bsTooltip("F1_1", "The futility threshold(s), expressed as z-scores. A value of 0 for instance means terminating data collection anytime the effect is in the opposite direction.", trigger = 'hover'),
  bsTooltip("F2_1", "The futility threshold(s), expressed as z-scores. A value of 0 for instance means terminating data collection anytime the effect is in the opposite direction.", trigger = 'hover'),
  bsTooltip("F3_1", "The futility threshold(s), expressed as z-scores. A value of 0 for instance means terminating data collection anytime the effect is in the opposite direction.", trigger = 'hover'),
)

effect_size_tab <- tabPanel(
  "Hypothesized Effect",
  tags$head(tags$style( HTML(' .nav {margin-bottom:15px;}'))),
  selectInput(
    inputId = "hypothesis",label = "Type of Experiment",
    choices = list("Main Effect (Two Cells)" = 1, "2 x 2 : Full Attenuation" = 4, "2 x 2: Partial (70%) Attenuation" = 8)
  ),
  bsTooltip("hypothesis", "The type of effect you are testing. This info is required to scale the power calculations: A full (partial) attenuation requires twice (four times) as many participants per cell to maintain equivalent power.",
            placement = "right"),
  sliderInput("bounds_es", "Bounds on Effect Size (Cohen's d)", 0, 1, c(0, .5), round = -1),
  bsTooltip("bounds_es", "The bounds of the hypothesized effect size. If your hypothesis concerns a moderation, indicate the effect size of the main effect that you are moderating."),
  selectInput(
    "dist_es",
    "Shape of Effect Size Dist.",
    list(
      "Normal (Bounds are 95% CI)" =
        "normal",
      "Uniform (Bounds are Min/Max)" = "uniform"
    ),
    selected = "uniform"
  )
)


input_column <- column(
  width = 5,
  tabsetPanel(
    priad_design_tab,
    effect_size_tab
  )
)


summary_tab <- tabPanel(
  "Summary",
  tags$head(tags$style( HTML(' .nav {margin-bottom:15px;}'))),
  "Conditional on the parameters you have selected, here is how this PRIAD compares to fixed N designs:",
  fluidRow(column(tableOutput("power_n_summary_table"), width=12)),
  plotOutput("plot_power_n_comparisons", height = 300),
  htmlOutput("summary_outro")
)

plot_tab <- tabPanel(
  "Expected Outcomes",
  tags$head(tags$style( HTML(' .nav {margin-bottom:15px;}'))),
  "The plot and table below summarize, conditional on the parameters you have selected, the expected outcomes of this PRIAD at the different stages:",
  fluidRow(column(tableOutput("stopping_prob_summary_table"), width=12)),
  plotOutput("plot_expected_outcomes", height = 300)
)

prereg_tab <-
  tabPanel("Pre-Registration",
           tags$head(tags$style( HTML(' .nav {margin-bottom:15px;}'))),
           htmlOutput("prereg_text"))


utility_tab <- tabPanel(
  "Calculators",
  tags$head(tags$style( HTML(' .nav {margin-bottom:15px;}'))),
  h4("Z-Score from T-Values"),
  fluidRow(
    column(4, numericInput(inputId ="dfs", label = "Degrees of Freedom", value=98)),
    column(4, numericInput(inputId = "t_stat",label = "t-statistics", value = 0)),
    column(4, numericInput(inputId = "zscore_calc_output",label = "z-statistics", value = 0))
  ),
  HTML("<br/>"),
  h4("Max N from Smallest Effect Size of Interest (SESOI)"),
  fluidRow(
    column(6, sliderInput("sesoi", "SESOI (as Cohen's d)", 0.05, 1, c(0.2), round = -1, step=.05)),
    column(6, sliderInput("desired_power", "Desired Power to Detect SESOI", 20, 90, c(50), step=5, post  = "%"))
  ),
  htmlOutput("sesoi_output") %>% withSpinner(type=5)
)


output_column <- column(
  width = 7,
  tabsetPanel(
    summary_tab,
    plot_tab,
    prereg_tab,
    utility_tab
  )
)


ui <- fluidPage(
  useShinyjs(),
  titlePanel("PRIApp: Design, Simulate and Pre-Register Interim Analysis Designs"),
  fluidRow(
    input_column,
    output_column
  ),
  hr(),
  div(
    class = "footer",
    includeHTML("footer.html")
  )
)
