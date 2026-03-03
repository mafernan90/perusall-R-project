# =============================================================================
# power_analysis.R
# Power analysis functions using the pwr package
# Supports: t-test, ANOVA, correlation, regression
# =============================================================================

# Cohen's effect size conventions
cohens_conventions <- function() {
  tibble::tribble(
    ~test,               ~small, ~medium, ~large,
    "Two-sample t-test",   0.2,    0.5,    0.8,
    "One-sample t-test",   0.2,    0.5,    0.8,
    "Paired t-test",       0.2,    0.5,    0.8,
    "One-way ANOVA",       0.1,    0.25,   0.4,
    "Correlation",         0.1,    0.3,    0.5,
    "Linear Regression",   0.02,   0.15,   0.35
  )
}


# Get effect size for a given test type and preset
get_effect_size <- function(test_type, preset) {
  conventions <- cohens_conventions()
  row <- conventions %>% filter(test == test_type)
  if (nrow(row) == 0) return(0.5)

  switch(preset,
    "Small" = row$small,
    "Medium" = row$medium,
    "Large" = row$large,
    row$medium  # default
  )
}


# Compute required sample size for given parameters
# Returns list with n (per group or total), and descriptive info
compute_sample_size <- function(test_type, effect_size, alpha = 0.05,
                                 power = 0.80, k = 2, u = 1) {
  tryCatch({
    result <- switch(test_type,
      "Two-sample t-test" = {
        res <- pwr::pwr.t.test(d = effect_size, sig.level = alpha,
                               power = power, type = "two.sample")
        list(n = ceiling(res$n), per = "per group",
             total = ceiling(res$n) * 2, test_used = "pwr.t.test (two.sample)")
      },
      "One-sample t-test" = {
        res <- pwr::pwr.t.test(d = effect_size, sig.level = alpha,
                               power = power, type = "one.sample")
        list(n = ceiling(res$n), per = "total",
             total = ceiling(res$n), test_used = "pwr.t.test (one.sample)")
      },
      "Paired t-test" = {
        res <- pwr::pwr.t.test(d = effect_size, sig.level = alpha,
                               power = power, type = "paired")
        list(n = ceiling(res$n), per = "pairs",
             total = ceiling(res$n), test_used = "pwr.t.test (paired)")
      },
      "One-way ANOVA" = {
        res <- pwr::pwr.anova.test(k = k, f = effect_size, sig.level = alpha,
                                    power = power)
        list(n = ceiling(res$n), per = "per group",
             total = ceiling(res$n) * k, test_used = "pwr.anova.test")
      },
      "Correlation" = {
        res <- pwr::pwr.r.test(r = effect_size, sig.level = alpha,
                               power = power)
        list(n = ceiling(res$n), per = "total",
             total = ceiling(res$n), test_used = "pwr.r.test")
      },
      "Linear Regression" = {
        res <- pwr::pwr.f2.test(u = u, f2 = effect_size, sig.level = alpha,
                                power = power)
        v <- ceiling(res$v)
        list(n = v + u + 1, per = "total (v + u + 1)",
             total = v + u + 1, test_used = "pwr.f2.test")
      }
    )

    result$effect_size <- effect_size
    result$alpha <- alpha
    result$power <- power
    result
  }, error = function(e) {
    list(n = NA, per = "", total = NA,
         test_used = test_type, error = e$message)
  })
}


# Compute power curve: power vs sample size
# Returns tibble with columns: n, power
compute_power_curve <- function(test_type, effect_size, alpha = 0.05,
                                 k = 2, u = 1, n_max = 300) {
  n_seq <- unique(c(seq(5, 50, by = 1), seq(52, 100, by = 2),
                     seq(105, n_max, by = 5)))

  power_vals <- sapply(n_seq, function(n) {
    tryCatch({
      res <- switch(test_type,
        "Two-sample t-test" =
          pwr::pwr.t.test(n = n, d = effect_size, sig.level = alpha,
                          type = "two.sample")$power,
        "One-sample t-test" =
          pwr::pwr.t.test(n = n, d = effect_size, sig.level = alpha,
                          type = "one.sample")$power,
        "Paired t-test" =
          pwr::pwr.t.test(n = n, d = effect_size, sig.level = alpha,
                          type = "paired")$power,
        "One-way ANOVA" =
          pwr::pwr.anova.test(k = k, n = n, f = effect_size,
                               sig.level = alpha)$power,
        "Correlation" =
          pwr::pwr.r.test(n = n, r = effect_size, sig.level = alpha)$power,
        "Linear Regression" = {
          v <- max(n - u - 1, 1)
          pwr::pwr.f2.test(u = u, v = v, f2 = effect_size,
                           sig.level = alpha)$power
        }
      )
      res
    }, error = function(e) NA_real_)
  })

  tibble(n = n_seq, power = power_vals) %>%
    filter(!is.na(power))
}


# Compute sensitivity table: required N across effect sizes and power levels
compute_sensitivity_table <- function(test_type, alpha = 0.05, k = 2, u = 1) {
  conventions <- cohens_conventions() %>% filter(test == test_type)
  if (nrow(conventions) == 0) return(NULL)

  small <- conventions$small
  large <- conventions$large
  mid <- conventions$medium

  effect_sizes <- c(
    small,
    round((small + mid) / 2, 3),
    mid,
    round((mid + large) / 2, 3),
    large
  )
  effect_labels <- c("Small", "Small-Medium", "Medium", "Medium-Large", "Large")

  power_levels <- c(0.70, 0.75, 0.80, 0.85, 0.90, 0.95)

  rows <- lapply(seq_along(effect_sizes), function(i) {
    ns <- sapply(power_levels, function(pwr) {
      res <- compute_sample_size(test_type, effect_sizes[i], alpha, pwr, k, u)
      if (is.null(res$total) || is.na(res$total)) NA else res$total
    })
    c(Effect = effect_labels[i], `d/f/r/f2` = effect_sizes[i],
      setNames(ns, paste0("Power_", power_levels)))
  })

  do.call(rbind, lapply(rows, function(r) as.data.frame(t(r), stringsAsFactors = FALSE)))
}
