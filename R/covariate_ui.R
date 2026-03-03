# =============================================================================
# covariate_ui.R
# UI definition for the Covariate Analysis tab
# =============================================================================

covariate_tab_ui <- function() {
  tabItem(
    tabName = "covariate",

    # Row 1: Controls
    fluidRow(
      box(
        title = "Covariate Analysis Configuration",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
        fluidRow(
          column(4,
            selectInput("cov_dv", "Dependent Variable:",
              choices = get_dv_choices(),
              selected = "critical_thinking_score"
            )
          ),
          column(4,
            selectInput("cov_iv", "Independent Variable / Factor:",
              choices = c(
                "None" = "none",
                "Assignment" = "Assignment",
                "Time Period (Early/Late)" = "time_period",
                "CoI Phase" = "coi_phase"
              ),
              selected = "Assignment"
            )
          ),
          column(4,
            checkboxGroupInput("cov_covariates", "Covariates to Control:",
              choices = get_covariate_choices(),
              selected = "Word.count"
            )
          )
        ),
        actionButton("run_covariate", "Run Analysis",
                      class = "btn-primary", icon = icon("play"))
      )
    ),

    # Row 2: ANCOVA Results
    fluidRow(
      box(
        title = "ANCOVA / Regression Table",
        width = 6,
        verbatimTextOutput("cov_anova_output")
      ),
      box(
        title = "Adjusted Means by Group",
        width = 6,
        plotlyOutput("cov_adjusted_means_plot", height = 350)
      )
    ),

    # Row 3: Regression Details
    fluidRow(
      box(
        title = "Full Regression Summary",
        width = 6,
        verbatimTextOutput("cov_regression_output")
      ),
      box(
        title = "Diagnostic Plots",
        width = 6,
        plotOutput("cov_diagnostics_plot", height = 350)
      )
    ),

    # Row 4: Interpretation
    fluidRow(
      box(
        title = "Results Interpretation",
        width = 12,
        status = "info",
        htmlOutput("cov_interpretation")
      )
    )
  )
}
