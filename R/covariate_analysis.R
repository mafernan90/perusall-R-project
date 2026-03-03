# =============================================================================
# covariate_analysis.R
# Covariate analysis functions: ANCOVA, multiple regression with covariates,
# diagnostic plots, and plain-language interpretation
# =============================================================================

# Available dependent variables for covariate analysis
get_dv_choices <- function() {
  c(
    "Critical Thinking Score" = "critical_thinking_score",
    "Grade Level" = "grade_level",
    "Reading Ease" = "reading_ease",
    "Causal Density" = "causal_density",
    "Contrastive Density" = "contrastive_density",
    "Hedge Density" = "hedge_density"
  )
}

# Available covariates (those not selected as DV or IV)
get_covariate_choices <- function() {
  c(
    "Word Count" = "Word.count",
    "Time Index (days)" = "time_index",
    "Grade Level" = "grade_level",
    "Reading Ease" = "reading_ease",
    "Critical Thinking Score" = "critical_thinking_score",
    "Causal Density" = "causal_density",
    "Contrastive Density" = "contrastive_density",
    "Hedge Density" = "hedge_density",
    "Annotation Order" = "annotation_order"
  )
}


# Run ANCOVA / multiple regression
# Returns a list with model, anova_table, and summary
run_covariate_analysis <- function(data, dv, iv, covariates = character(0)) {
  # Validate inputs
  if (nrow(data) < 20) {
    return(list(
      error = "Insufficient data for covariate analysis (need at least 20 observations).",
      model = NULL
    ))
  }

  # Build time_index if needed
  if ("time_index" %in% c(covariates, iv) && !"time_index" %in% names(data)) {
    data <- data %>%
      mutate(time_index = as.numeric(difftime(Created, min(Created), units = "days")))
  }

  # Build formula
  rhs_terms <- c()
  if (iv != "none") rhs_terms <- c(rhs_terms, iv)
  rhs_terms <- c(rhs_terms, covariates)

  if (length(rhs_terms) == 0) {
    return(list(
      error = "Please select at least one independent variable or covariate.",
      model = NULL
    ))
  }

  formula_str <- paste(dv, "~", paste(rhs_terms, collapse = " + "))
  formula_obj <- as.formula(formula_str)

  # Filter complete cases for selected variables
  vars_needed <- c(dv, rhs_terms)
  vars_in_data <- vars_needed[vars_needed %in% names(data)]
  data_clean <- data %>%
    select(all_of(vars_in_data)) %>%
    drop_na()

  if (nrow(data_clean) < 20) {
    return(list(
      error = paste0("Only ", nrow(data_clean),
                     " complete cases available (need at least 20)."),
      model = NULL
    ))
  }

  # Fit model
  model <- tryCatch(
    lm(formula_obj, data = data_clean),
    error = function(e) NULL
  )

  if (is.null(model)) {
    return(list(error = "Model fitting failed. Check variable selection.", model = NULL))
  }

  # ANOVA table (Type I sequential)
  anova_table <- anova(model)

  # Compute partial eta-squared for each term
  ss_terms <- anova_table[["Sum Sq"]]
  ss_residual <- ss_terms[length(ss_terms)]
  partial_eta_sq <- ss_terms / (ss_terms + ss_residual)
  anova_table$partial_eta_sq <- round(partial_eta_sq, 4)

  list(
    model = model,
    anova_table = anova_table,
    model_summary = summary(model),
    formula_str = formula_str,
    n_obs = nrow(data_clean),
    data_clean = data_clean,
    error = NULL
  )
}


# Compute adjusted (predicted) means for each level of a factor IV
compute_adjusted_means <- function(model, data, iv) {
  if (is.null(model) || !iv %in% names(data)) return(NULL)

  # If IV is numeric, create bins
  if (is.numeric(data[[iv]])) {
    data <- data %>%
      mutate(.iv_group = cut(!!sym(iv), breaks = 4, dig.lab = 2))
    iv_col <- ".iv_group"
  } else {
    iv_col <- iv
  }

  data %>%
    mutate(.fitted = predict(model, newdata = data)) %>%
    group_by(!!sym(iv_col)) %>%
    summarise(
      adjusted_mean = mean(.fitted, na.rm = TRUE),
      se = sd(.fitted, na.rm = TRUE) / sqrt(n()),
      n = n(),
      .groups = "drop"
    ) %>%
    rename(group = !!sym(iv_col))
}


# Generate diagnostic plot data
generate_diagnostic_data <- function(model) {
  if (is.null(model)) return(NULL)

  tibble(
    fitted = fitted(model),
    residuals = residuals(model),
    std_residuals = rstandard(model),
    theoretical = qqnorm(residuals(model), plot.it = FALSE)$x
  )
}


# Interpret results in plain language
interpret_covariate_results <- function(analysis_result, dv, iv, covariates) {
  if (!is.null(analysis_result$error)) {
    return(analysis_result$error)
  }

  model_sum <- analysis_result$model_summary
  anova_tbl <- analysis_result$anova_table
  r_sq <- round(model_sum$r.squared, 3)
  adj_r_sq <- round(model_sum$adj.r.squared, 3)

  lines <- c()
  lines <- c(lines, paste0(
    "<h4>Model Interpretation</h4>",
    "<p>The model explains <strong>", round(r_sq * 100, 1),
    "%</strong> of the variance in ", dv,
    " (Adjusted R-squared = ", adj_r_sq, ", N = ", analysis_result$n_obs, ").</p>"
  ))

  # Identify significant predictors
  coefs <- as.data.frame(model_sum$coefficients)
  sig_terms <- rownames(coefs)[coefs[, 4] < 0.05 & rownames(coefs) != "(Intercept)"]

  if (length(sig_terms) > 0) {
    lines <- c(lines, paste0(
      "<p><strong>Significant predictors (p < .05):</strong> ",
      paste(sig_terms, collapse = ", "), "</p>"
    ))

    for (term in sig_terms) {
      beta <- round(coefs[term, 1], 3)
      p_val <- format.pval(coefs[term, 4], digits = 3)
      lines <- c(lines, paste0(
        "<li><strong>", term, "</strong>: b = ", beta, ", p = ", p_val, "</li>"
      ))
    }
  } else {
    lines <- c(lines, "<p>No predictors reached statistical significance (p < .05).</p>")
  }

  # Effect sizes from ANOVA table
  anova_rows <- rownames(anova_tbl)
  anova_rows <- anova_rows[anova_rows != "Residuals"]
  if (length(anova_rows) > 0) {
    lines <- c(lines, "<h4>Effect Sizes (Partial Eta-Squared)</h4><ul>")
    for (term in anova_rows) {
      eta <- anova_tbl[term, "partial_eta_sq"]
      size_label <- case_when(
        eta >= 0.14 ~ "large",
        eta >= 0.06 ~ "medium",
        eta >= 0.01 ~ "small",
        TRUE ~ "negligible"
      )
      lines <- c(lines, paste0(
        "<li><strong>", term, "</strong>: partial eta-sq = ", eta,
        " (", size_label, " effect)</li>"
      ))
    }
    lines <- c(lines, "</ul>")
  }

  if (length(covariates) > 0) {
    lines <- c(lines, paste0(
      "<p><em>Note: Results control for: ",
      paste(covariates, collapse = ", "), ".</em></p>"
    ))
  }

  paste(lines, collapse = "\n")
}
