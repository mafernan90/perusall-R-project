# =============================================================================
# power_ui.R
# UI definition for the Power Analysis tab
# =============================================================================

power_tab_ui <- function() {
  tabItem(
    tabName = "power",

    # Row 1: Controls
    fluidRow(
      box(
        title = "Power Analysis Configuration",
        width = 12,
        status = "primary",
        solidHeader = TRUE,
        fluidRow(
          column(3,
            selectInput("pwr_test_type", "Test Type:",
              choices = c(
                "Two-sample t-test",
                "One-sample t-test",
                "Paired t-test",
                "One-way ANOVA",
                "Correlation",
                "Linear Regression"
              ),
              selected = "Two-sample t-test"
            )
          ),
          column(3,
            sliderInput("pwr_alpha", "Significance Level (alpha):",
              min = 0.01, max = 0.10, value = 0.05, step = 0.01
            ),
            sliderInput("pwr_power", "Desired Power:",
              min = 0.70, max = 0.99, value = 0.80, step = 0.01
            )
          ),
          column(3,
            radioButtons("pwr_effect_preset", "Effect Size:",
              choices = c("Small", "Medium", "Large", "Custom"),
              selected = "Medium"
            ),
            conditionalPanel(
              condition = "input.pwr_effect_preset == 'Custom'",
              numericInput("pwr_custom_effect", "Custom Effect Size:",
                value = 0.5, min = 0.01, max = 5, step = 0.01)
            )
          ),
          column(3,
            conditionalPanel(
              condition = "input.pwr_test_type == 'One-way ANOVA'",
              numericInput("pwr_k_groups", "Number of Groups:",
                value = 3, min = 2, max = 10, step = 1)
            ),
            conditionalPanel(
              condition = "input.pwr_test_type == 'Linear Regression'",
              numericInput("pwr_u_predictors", "Number of Predictors:",
                value = 2, min = 1, max = 20, step = 1)
            ),
            # Cohen's conventions reference
            tags$div(
              style = "margin-top: 10px; font-size: 11px;",
              tags$strong("Cohen's Conventions:"),
              tags$table(
                class = "table table-condensed",
                style = "font-size: 11px; margin-bottom: 0;",
                tags$thead(tags$tr(
                  tags$th("Test"), tags$th("S"), tags$th("M"), tags$th("L")
                )),
                tags$tbody(
                  tags$tr(tags$td("t-test (d)"), tags$td("0.2"), tags$td("0.5"), tags$td("0.8")),
                  tags$tr(tags$td("ANOVA (f)"), tags$td("0.1"), tags$td("0.25"), tags$td("0.4")),
                  tags$tr(tags$td("Corr. (r)"), tags$td("0.1"), tags$td("0.3"), tags$td("0.5")),
                  tags$tr(tags$td("Reg. (f2)"), tags$td("0.02"), tags$td("0.15"), tags$td("0.35"))
                )
              )
            )
          )
        )
      )
    ),

    # Row 2: Results
    fluidRow(
      box(
        title = "Required Sample Size",
        width = 6,
        status = "success",
        solidHeader = TRUE,
        htmlOutput("pwr_sample_size_display"),
        hr(),
        htmlOutput("pwr_dataset_context")
      ),
      box(
        title = "Power Curve",
        width = 6,
        plotlyOutput("pwr_power_curve", height = 350)
      )
    ),

    # Row 3: Sensitivity Table
    fluidRow(
      box(
        title = "Sensitivity Table: Required Total N by Effect Size and Power Level",
        width = 12,
        DTOutput("pwr_sensitivity_table")
      )
    )
  )
}
