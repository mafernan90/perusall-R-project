# =============================================================================
# linguistic_ui.R
# UI definition for the Linguistic Analysis tab
# =============================================================================

linguistic_tab_ui <- function() {
  tabItem(
    tabName = "linguistic",

    # Row 1: Value Boxes
    fluidRow(
      valueBoxOutput("avg_ct_score", width = 3),
      valueBoxOutput("avg_causal_density_box", width = 3),
      valueBoxOutput("avg_contrastive_density_box", width = 3),
      valueBoxOutput("avg_hedge_density_box", width = 3)
    ),

    # Row 2: CoI Cognitive Presence
    fluidRow(
      box(
        title = "CoI Cognitive Presence Phase Distribution",
        width = 6,
        plotlyOutput("coi_phase_dist", height = 350)
      ),
      box(
        title = "CoI Phase by Assignment",
        width = 6,
        plotlyOutput("coi_phase_by_assignment", height = 350)
      )
    ),

    # Row 3: Connective Analysis
    fluidRow(
      box(
        title = "Causal Connective Density Over Time",
        width = 6,
        plotlyOutput("causal_density_timeline", height = 350)
      ),
      box(
        title = "Contrastive Connective Density Over Time",
        width = 6,
        plotlyOutput("contrastive_density_timeline", height = 350)
      )
    ),

    # Row 4: Epistemic Hedging
    fluidRow(
      box(
        title = "Epistemic Hedge Category Breakdown",
        width = 6,
        plotlyOutput("hedge_category_breakdown", height = 350)
      ),
      box(
        title = "Hedge-to-Booster Ratio Distribution",
        width = 6,
        plotlyOutput("hedge_booster_dist", height = 350)
      )
    ),

    # Row 5: Critical Thinking Composite
    fluidRow(
      box(
        title = "Critical Thinking Score Distribution",
        width = 6,
        plotlyOutput("ct_score_dist", height = 350)
      ),
      box(
        title = "Critical Thinking Score by Student (Top 15)",
        width = 6,
        plotlyOutput("ct_score_by_student", height = 350)
      )
    ),

    # Row 6: Detail Table
    fluidRow(
      box(
        title = "Linguistic Metrics Detail (All Annotations)",
        width = 12,
        DTOutput("linguistic_detail_table")
      )
    )
  )
}
