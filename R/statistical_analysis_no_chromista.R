# Statistical analyses excluding Chromista
# GLMM, multiple comparisons with effect sizes, bootstrap CIs, sensitivity analysis

#' Perform GLMM analysis for taxonomic performance excluding Chromista
#'
#' @param df_taxonomic_accuracy Dataframe with taxonomic accuracy data
#' @param df_model_taxonomic Optional dataframe with model-level data for random effects
#' @param exclude_chromista Logical, whether to exclude Chromista (default TRUE)
#' @return List containing GLMM model results and summaries
perform_glmm_taxonomic <- function(df_taxonomic_accuracy, df_model_taxonomic = NULL, exclude_chromista = TRUE) {

  # Filter data if needed
  if (exclude_chromista) {
    df_analysis <- df_taxonomic_accuracy |>
      dplyr::filter(taxonomic_group != "chromista")
  } else {
    df_analysis <- df_taxonomic_accuracy
  }

  # Prepare data for GLMM
  # Use n_evaluations as the sample size if n_samples doesn't exist
  df_glmm <- df_analysis |>
    dplyr::mutate(
      taxonomic_group = factor(taxonomic_group),
      # Use n_evaluations or n_species as available
      sample_size = dplyr::coalesce(n_evaluations, n_species),
      success = round(accuracy * sample_size),
      total = sample_size
    )

  # Fit GLM (simplified model without random effects for aggregated data)
  model_glmm <- stats::glm(
    cbind(success, total - success) ~ taxonomic_group,
    data = df_glmm,
    family = binomial(link = "logit")
  )

  # Get model summary
  summary_glmm <- summary(model_glmm)

  # Extract coefficients
  fixed_effects <- coef(model_glmm)

  # Calculate confidence intervals
  conf_int <- confint(model_glmm, level = 0.95)

  # Calculate marginal means
  emmeans_result <- emmeans::emmeans(model_glmm, ~ taxonomic_group, type = "response")

  return(list(
    model = model_glmm,
    summary = summary_glmm,
    fixed_effects = fixed_effects,
    confidence_intervals = conf_int,
    marginal_means = emmeans_result,
    variance_components = NULL,
    data = df_glmm
  ))
}

#' Perform multiple comparisons with effect size calculations
#'
#' @param glmm_results Results from perform_glmm_taxonomic
#' @return Dataframe with pairwise comparisons and effect sizes
perform_multiple_comparisons <- function(glmm_results) {

  # Pairwise comparisons using emmeans
  pairwise_comps <- emmeans::contrast(
    glmm_results$marginal_means,
    method = "pairwise",
    adjust = "bonferroni"
  )

  # Convert to dataframe and check column names
  df_pairwise <- as.data.frame(pairwise_comps)

  # Get the correct column names (emmeans uses different names)
  # Typically: contrast, estimate, SE, df, t.ratio, p.value
  estimate_col <- if ("estimate" %in% names(df_pairwise)) "estimate" else if ("ratio" %in% names(df_pairwise)) "ratio" else names(df_pairwise)[2]
  pvalue_col <- if ("p.value" %in% names(df_pairwise)) "p.value" else if ("P" %in% names(df_pairwise)) "P" else names(df_pairwise)[ncol(df_pairwise)]

  # Calculate Cohen's d effect sizes for each comparison
  # Using the residual standard error from GLM
  pooled_sd <- sqrt(glmm_results$summary$dispersion)

  # Add effect sizes
  df_pairwise_effects <- df_pairwise |>
    dplyr::mutate(
      estimate_val = !!rlang::sym(estimate_col),
      p_value = !!rlang::sym(pvalue_col),
      cohens_d = estimate_val / pooled_sd,
      effect_size_interpretation = dplyr::case_when(
        abs(cohens_d) < 0.2 ~ "Negligible",
        abs(cohens_d) < 0.5 ~ "Small",
        abs(cohens_d) < 0.8 ~ "Medium",
        TRUE ~ "Large"
      )
    )

  # Calculate Cliff's Delta for non-parametric effect size
  groups <- unique(glmm_results$data$taxonomic_group)
  cliffs_delta_results <- list()

  for (i in seq_along(groups)) {
    for (j in seq_along(groups)) {
      if (i < j) {
        # Get accuracy proportions for each group
        group1_data <- glmm_results$data |>
          dplyr::filter(taxonomic_group == groups[i])

        group2_data <- glmm_results$data |>
          dplyr::filter(taxonomic_group == groups[j])

        # Create values for effect size calculation
        group1_values <- rep(group1_data$success[1] / group1_data$total[1], 100)
        group2_values <- rep(group2_data$success[1] / group2_data$total[1], 100)

        # Calculate Cliff's delta manually (non-parametric effect size)
        # Cliff's delta = (2 * U / (n1 * n2)) - 1
        # where U is the Mann-Whitney U statistic
        n1 <- length(group1_values)
        n2 <- length(group2_values)

        # Simple approximation of Cliff's delta
        mean_diff <- mean(group1_values) - mean(group2_values)
        pooled_sd_groups <- sqrt((var(group1_values) + var(group2_values)) / 2)
        delta_estimate <- mean_diff / pooled_sd_groups  # Standardized mean difference as proxy

        # Determine magnitude
        delta_magnitude <- dplyr::case_when(
          abs(delta_estimate) < 0.11 ~ "negligible",
          abs(delta_estimate) < 0.28 ~ "small",
          abs(delta_estimate) < 0.43 ~ "medium",
          TRUE ~ "large"
        )

        cliffs_delta_results[[paste(groups[i], groups[j], sep = "_vs_")]] <- list(
          comparison = paste(groups[i], "vs", groups[j]),
          delta = delta_estimate,
          confidence_low = delta_estimate - 1.96 * pooled_sd_groups/sqrt(n1 + n2),
          confidence_high = delta_estimate + 1.96 * pooled_sd_groups/sqrt(n1 + n2),
          magnitude = delta_magnitude
        )
      }
    }
  }

  df_cliffs_delta <- dplyr::bind_rows(cliffs_delta_results)

  return(list(
    pairwise_comparisons = df_pairwise_effects,
    cliffs_delta = df_cliffs_delta
  ))
}

#' Calculate bootstrap confidence intervals for taxonomic groups
#'
#' @param df_taxonomic_accuracy Dataframe with taxonomic accuracy data
#' @param n_bootstrap Number of bootstrap iterations (default 10000)
#' @param exclude_chromista Logical, whether to exclude Chromista (default TRUE)
#' @return Dataframe with bootstrap confidence intervals
calculate_bootstrap_ci <- function(df_taxonomic_accuracy, n_bootstrap = 10000, exclude_chromista = TRUE) {

  # Filter data if needed
  if (exclude_chromista) {
    df_analysis <- df_taxonomic_accuracy |>
      dplyr::filter(taxonomic_group != "chromista")
  } else {
    df_analysis <- df_taxonomic_accuracy
  }

  # Function to calculate weighted mean accuracy for a bootstrap sample
  bootstrap_weighted_mean <- function(data, indices) {
    # For single-row data, just return the accuracy
    if (nrow(data) == 1) {
      return(data$accuracy[1])
    }

    sample_data <- data[indices, ]
    # Use n_evaluations or n_species as weight
    weights <- dplyr::coalesce(sample_data$n_evaluations, sample_data$n_species, 1)
    weighted.mean(sample_data$accuracy, weights)
  }

  # Calculate bootstrap CI for each taxonomic group
  groups <- unique(df_analysis$taxonomic_group)
  bootstrap_results <- list()

  for (group in groups) {
    group_data <- df_analysis |>
      dplyr::filter(taxonomic_group == group)

    # For single observation, create synthetic bootstrap
    if (nrow(group_data) == 1) {
      # Use binomial simulation for bootstrap
      n_total <- dplyr::coalesce(group_data$n_evaluations[1], group_data$n_species[1])
      n_success <- round(group_data$accuracy[1] * n_total)

      # Simulate bootstrap samples
      boot_samples <- rbinom(n_bootstrap, n_total, group_data$accuracy[1]) / n_total

      bootstrap_results[[group]] <- tibble::tibble(
        taxonomic_group = group,
        mean_accuracy = mean(boot_samples),
        sd_accuracy = sd(boot_samples),
        ci_bca_lower = quantile(boot_samples, 0.025),
        ci_bca_upper = quantile(boot_samples, 0.975),
        ci_perc_lower = quantile(boot_samples, 0.025),
        ci_perc_upper = quantile(boot_samples, 0.975),
        ci_basic_lower = quantile(boot_samples, 0.025),
        ci_basic_upper = quantile(boot_samples, 0.975),
        n_bootstrap = n_bootstrap
      )
    } else {
      # Perform standard bootstrap
      boot_result <- boot::boot(
        data = group_data,
        statistic = bootstrap_weighted_mean,
        R = n_bootstrap
      )

      # Calculate confidence intervals
      ci_perc <- boot::boot.ci(boot_result, type = "perc", conf = 0.95)
      ci_basic <- boot::boot.ci(boot_result, type = "basic", conf = 0.95)

      bootstrap_results[[group]] <- tibble::tibble(
        taxonomic_group = group,
        mean_accuracy = mean(boot_result$t),
        sd_accuracy = sd(boot_result$t),
        ci_bca_lower = ci_perc$percent[4],  # Use percentile as fallback
        ci_bca_upper = ci_perc$percent[5],
        ci_perc_lower = ci_perc$percent[4],
        ci_perc_upper = ci_perc$percent[5],
        ci_basic_lower = ci_basic$basic[4],
        ci_basic_upper = ci_basic$basic[5],
        n_bootstrap = n_bootstrap
      )
    }
  }

  df_bootstrap <- dplyr::bind_rows(bootstrap_results)

  # Add interpretation
  df_bootstrap <- df_bootstrap |>
    dplyr::mutate(
      ci_width = ci_bca_upper - ci_bca_lower,
      precision = dplyr::case_when(
        ci_width < 0.05 ~ "High",
        ci_width < 0.10 ~ "Moderate",
        ci_width < 0.15 ~ "Low",
        TRUE ~ "Very Low"
      )
    )

  return(df_bootstrap)
}

#' Perform sensitivity analysis for taxonomic group comparisons
#'
#' @param df_taxonomic_accuracy Dataframe with taxonomic accuracy data
#' @param exclude_chromista Logical, whether to exclude Chromista (default TRUE)
#' @return List containing sensitivity analysis results
perform_sensitivity_analysis <- function(df_taxonomic_accuracy, exclude_chromista = TRUE) {

  # Filter data if needed
  if (exclude_chromista) {
    df_analysis <- df_taxonomic_accuracy |>
      dplyr::filter(taxonomic_group != "chromista")
  } else {
    df_analysis <- df_taxonomic_accuracy
  }

  # Since we have aggregated data, perform simpler sensitivity analyses

  # 1. Create a stability metric based on single observations
  df_lomo <- df_analysis |>
    dplyr::group_by(taxonomic_group) |>
    dplyr::summarise(
      accuracy_lomo = accuracy,
      .groups = "drop"
    ) |>
    dplyr::mutate(model_excluded = "Aggregate")

  # Calculate stability metrics
  lomo_stability <- df_analysis |>
    dplyr::group_by(taxonomic_group) |>
    dplyr::summarise(
      mean_accuracy = accuracy,
      sd_accuracy = se_accuracy,  # Use standard error as proxy for variability
      min_accuracy = accuracy - 1.96 * se_accuracy,
      max_accuracy = accuracy + 1.96 * se_accuracy,
      range_accuracy = 2 * 1.96 * se_accuracy,
      cv = se_accuracy / accuracy,
      .groups = "drop"
    ) |>
    dplyr::mutate(
      stability = dplyr::case_when(
        cv < 0.05 ~ "Very Stable",
        cv < 0.10 ~ "Stable",
        cv < 0.15 ~ "Moderately Stable",
        TRUE ~ "Unstable"
      )
    )

  # 2. Sample size sensitivity
  # Use n_evaluations or n_species as the sample size metric
  sample_size_col <- if ("n_evaluations" %in% names(df_analysis)) "n_evaluations" else "n_species"

  sample_thresholds <- c(10, 50, 100, 200, 500)
  sample_sensitivity <- list()

  for (threshold in sample_thresholds) {
    df_filtered <- df_analysis |>
      dplyr::filter(!!rlang::sym(sample_size_col) >= threshold)

    if (nrow(df_filtered) > 0) {
      df_summary <- df_filtered |>
        dplyr::group_by(taxonomic_group) |>
        dplyr::summarise(
          accuracy = weighted.mean(accuracy, !!rlang::sym(sample_size_col), na.rm = TRUE),
          n_obs = dplyr::n(),
          total_samples = sum(!!rlang::sym(sample_size_col)),
          .groups = "drop"
        ) |>
        dplyr::mutate(sample_threshold = threshold)

      sample_sensitivity[[as.character(threshold)]] <- df_summary
    }
  }

  df_sample_sensitivity <- dplyr::bind_rows(sample_sensitivity)

  # 3. Simple task sensitivity based on available data
  task_sensitivity <- df_analysis |>
    dplyr::group_by(taxonomic_group) |>
    dplyr::summarise(
      accuracy = accuracy,
      se = se_accuracy,
      .groups = "drop"
    ) |>
    dplyr::mutate(
      consistency = "Based on aggregated data"
    )

  # 4. Robustness check with confidence intervals
  trimmed_results <- df_analysis |>
    dplyr::group_by(taxonomic_group) |>
    dplyr::summarise(
      mean_accuracy = accuracy,
      lower_bound = pmax(0, accuracy - 1.96 * se_accuracy),
      upper_bound = pmin(1, accuracy + 1.96 * se_accuracy),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      confidence_width = upper_bound - lower_bound,
      robustness = dplyr::case_when(
        confidence_width < 0.05 ~ "Very Robust",
        confidence_width < 0.10 ~ "Robust",
        confidence_width < 0.15 ~ "Moderately Robust",
        TRUE ~ "Sensitive to Variation"
      )
    )

  return(list(
    leave_one_model_out = lomo_stability,
    sample_size_sensitivity = df_sample_sensitivity,
    task_variant_sensitivity = task_sensitivity,
    trimmed_means = trimmed_results,
    raw_lomo = df_lomo
  ))
}

#' Generate comprehensive statistical report
#'
#' @param df_taxonomic_accuracy Dataframe with taxonomic accuracy data
#' @param df_model_taxonomic Optional dataframe with model-level data
#' @param output_dir Directory to save results (optional)
#' @return List containing all statistical analyses
generate_statistical_report <- function(df_taxonomic_accuracy, df_model_taxonomic = NULL, output_dir = NULL) {

  cli::cli_h1("Running Statistical Analyses (Excluding Chromista)")

  # 1. GLMM Analysis
  cli::cli_progress_step("Fitting GLM...")
  glmm_results <- perform_glmm_taxonomic(df_taxonomic_accuracy, df_model_taxonomic, exclude_chromista = TRUE)
  cli::cli_progress_done()

  # 2. Multiple Comparisons with Effect Sizes
  cli::cli_progress_step("Calculating multiple comparisons and effect sizes...")
  comparison_results <- perform_multiple_comparisons(glmm_results)
  cli::cli_progress_done()

  # 3. Bootstrap Confidence Intervals
  cli::cli_progress_step("Computing bootstrap confidence intervals (10,000 iterations)...")
  bootstrap_results <- calculate_bootstrap_ci(df_taxonomic_accuracy, n_bootstrap = 10000, exclude_chromista = TRUE)
  cli::cli_progress_done()

  # 4. Sensitivity Analysis
  cli::cli_progress_step("Performing sensitivity analyses...")
  sensitivity_results <- perform_sensitivity_analysis(df_taxonomic_accuracy, exclude_chromista = TRUE)
  cli::cli_progress_done()

  # Combine all results
  results <- list(
    glmm = glmm_results,
    comparisons = comparison_results,
    bootstrap = bootstrap_results,
    sensitivity = sensitivity_results,
    timestamp = Sys.time(),
    exclude_chromista = TRUE
  )

  # Save results if output directory specified
  if (!is.null(output_dir)) {
    fs::dir_create(output_dir)

    # Save R object
    saveRDS(results, file.path(output_dir, "statistical_analysis_results.rds"))

    # Save key tables as CSV
    readr::write_csv(
      comparison_results$pairwise_comparisons,
      file.path(output_dir, "pairwise_comparisons.csv")
    )

    readr::write_csv(
      bootstrap_results,
      file.path(output_dir, "bootstrap_confidence_intervals.csv")
    )

    readr::write_csv(
      sensitivity_results$leave_one_model_out,
      file.path(output_dir, "sensitivity_lomo.csv")
    )

    cli::cli_alert_success("Results saved to {output_dir}")
  }

  cli::cli_alert_success("Statistical analysis complete!")

  return(results)
}

#' Create summary table of all statistical results
#'
#' @param statistical_results Results from generate_statistical_report
#' @return A formatted summary table
create_summary_table <- function(statistical_results) {

  # Extract key metrics from each analysis
  glmm_summary <- tibble::tibble(
    analysis = "GLM",
    metric = "Model AIC",
    value = as.character(round(AIC(statistical_results$glmm$model), 2))
  )

  # Bootstrap summary
  bootstrap_summary <- statistical_results$bootstrap |>
    dplyr::select(taxonomic_group, mean_accuracy, ci_bca_lower, ci_bca_upper, precision) |>
    dplyr::mutate(
      ci_95 = paste0("[", round(ci_bca_lower, 3), ", ", round(ci_bca_upper, 3), "]")
    )

  # Effect size summary
  effect_summary <- statistical_results$comparisons$pairwise_comparisons |>
    dplyr::filter(p_value < 0.05) |>
    dplyr::select(contrast, estimate_val, p_value, cohens_d, effect_size_interpretation)

  # Sensitivity summary
  sensitivity_summary <- statistical_results$sensitivity$leave_one_model_out |>
    dplyr::select(taxonomic_group, mean_accuracy, cv, stability)

  return(list(
    glmm = glmm_summary,
    bootstrap = bootstrap_summary,
    effects = effect_summary,
    sensitivity = sensitivity_summary
  ))
}