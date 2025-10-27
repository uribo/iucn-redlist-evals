# ==============================================================================
# Task 2: Red List Category Assessment - Partial Scoring Implementation
# ==============================================================================

#' Apply partial scoring to Task 2 (Red List Category) evaluation results
#' 
#' This function implements post-evaluation partial scoring where adjacent 
#' categories (±1 position on the ordinal threat scale) receive 0.5 points.
#' 
#' @param parsed_eval_results List containing parsed evaluation results from targets
#' @param save_results Logical indicating whether to save enhanced results
#' @param output_path Path to save enhanced results (optional)
#' 
#' @return List with enhanced evaluation results including partial scores
apply_task2_partial_scoring <- function(parsed_eval_results, 
                                       save_results = FALSE,
                                       output_path = NULL) {
  
  # IUCN Red List categories in ordinal order
  # Note: DD and NE are excluded from adjacent scoring as they represent
  # fundamentally different assessment types rather than threat levels
  threat_categories <- c("EX", "EW", "CR", "EN", "VU", "NT", "LC")  # Threat continuum
  other_categories <- c("DD")  # Assessment status categories
  rl_categories <- c(threat_categories, other_categories)
  
  # Identify Task 2 (category) evaluation indices
  category_indices <- which(grepl("category", parsed_eval_results$metadata$task, ignore.case = TRUE))
  
  if (length(category_indices) == 0) {
    cli::cli_alert_warning("No category tasks found in evaluation results")
    return(parsed_eval_results)
  }
  
  cli::cli_alert_info("Processing {length(category_indices)} category evaluation{?s}")
  
  # Process each category evaluation
  enhanced_results <- parsed_eval_results
  
  for (idx in category_indices) {
    result_data <- parsed_eval_results$results[[idx]]
    
    if (is.null(result_data) || nrow(result_data) == 0) {
      cli::cli_alert_warning("Empty data for evaluation {idx}, skipping")
      next
    }
    
    # Extract model answers from list format if necessary
    if (is.list(result_data$model_answer)) {
      result_data$model_answer <- purrr::map_chr(result_data$model_answer, function(x) {
        if (is.list(x) && "answer" %in% names(x)) {
          return(as.character(x$answer))
        } else if (is.character(x) && length(x) > 0) {
          return(x[1])
        } else {
          return(NA_character_)
        }
      })
    }
    
    # Apply partial scoring logic
    enhanced_data <- 
      result_data |> 
      dplyr::mutate(
        # Convert categories to ordinal positions
        target_pos = match(target, rl_categories),
        answer_pos = match(model_answer, rl_categories),
        
        # Calculate category distance
        category_distance = abs(target_pos - answer_pos),
        
        # Original Inspect AI score (binary)
        original_score = score,
        
        # Enhanced score with partial matching (excluding DD/NE adjacency)
        enhanced_score = dplyr::case_when(
          is.na(target_pos) | is.na(answer_pos) ~ "I",  # Invalid categories
          category_distance == 0 ~ "C",                 # Exact match
          # Only allow adjacency within threat continuum (exclude DD/NE)
          category_distance == 1 & 
            target %in% threat_categories & 
            model_answer %in% threat_categories ~ "P",   # Adjacent threat levels
          TRUE ~ "I"                                     # Non-adjacent or DD/NE involved
        ),
        
        # Numeric scores for analysis
        original_score_numeric = dplyr::case_when(
          original_score == "C" ~ 1.0,
          original_score == "P" ~ 0.5,
          original_score == "I" ~ 0.0,
          TRUE ~ NA_real_
        ),
        
        enhanced_score_numeric = dplyr::case_when(
          enhanced_score == "C" ~ 1.0,
          enhanced_score == "P" ~ 0.5,
          enhanced_score == "I" ~ 0.0,
          TRUE ~ NA_real_
        ),
        
        # Exact match flags
        exact_match = (target == model_answer),
        
        # Error direction analysis (only for threat categories)
        error_direction = dplyr::case_when(
          enhanced_score == "C" ~ "correct",
          enhanced_score == "P" ~ "adjacent_threat",
          is.na(target_pos) | is.na(answer_pos) ~ "invalid",
          target %in% other_categories | model_answer %in% other_categories ~ "dd_ne_involved",
          target_pos < answer_pos ~ "overestimated",  # Predicted higher threat
          target_pos > answer_pos ~ "underestimated", # Predicted lower threat
          TRUE ~ "other"
        )
      )
    
    enhanced_data <-
      enhanced_data |> 
      dplyr::filter(target %in% c("EX", "EW", "CR", "EN", "VU", "NT", "LC", "DD"))
    
    # Update the results with enhanced scoring
    enhanced_results$results[[idx]] <- enhanced_data

    # Update metadata with new enhanced data info
    enhanced_results$metadata$accuracy[[idx]] <- nrow(subset(enhanced_data, score == "C")) / nrow(enhanced_data)
    enhanced_results$metadata$stderr[[idx]] <- sqrt((enhanced_results$metadata$accuracy[[idx]] * (1 - enhanced_results$metadata$accuracy[[idx]])) / nrow(enhanced_data))
    enhanced_results$metadata$input_tokens[[idx]] <- sum(enhanced_data$input_tokens, na.rm = TRUE)
    enhanced_results$metadata$output_tokens[[idx]] <- sum(enhanced_data$output_tokens, na.rm = TRUE)
    enhanced_results$metadata$total_samples[[idx]] <- nrow(enhanced_data)
    enhanced_results$metadata$completed_samples[[idx]] <- nrow(enhanced_data)
    
    # Log scoring changes
    original_correct <- sum(enhanced_data$original_score == "C", na.rm = TRUE)
    enhanced_correct <- sum(enhanced_data$enhanced_score == "C", na.rm = TRUE)
    partial_matches <- sum(enhanced_data$enhanced_score == "P", na.rm = TRUE)
    
    model_name <- parsed_eval_results$metadata$model[idx]
    
    cli::cli_alert_success("Enhanced scoring for {model_name}:")
    cli::cli_alert_info("  Original correct: {original_correct}")
    cli::cli_alert_info("  Enhanced correct: {enhanced_correct}")
    cli::cli_alert_info("  Partial matches: {partial_matches}")
    cli::cli_alert_info("  Total samples: {nrow(result_data)} to {nrow(enhanced_data)} ({abs(nrow(result_data) - nrow(enhanced_data))} removed due to invalid categories)")
  }
  
  # Note: File saving removed - should be handled by targets pipeline
  if (save_results && !is.null(output_path)) {
    cli::cli_alert_warning("File output should be handled by _targets.R pipeline, not within functions")
  }
  
  return(enhanced_results)
}

#' Generate summary statistics for enhanced Task 2 scoring
#' 
#' @param enhanced_results Enhanced evaluation results from apply_task2_partial_scoring()
#' 
#' @return Data frame with comparative scoring statistics
generate_task2_scoring_summary <- function(enhanced_results) {
  
  # Identify category task indices
  category_indices <- which(grepl("category", enhanced_results$metadata$task, ignore.case = TRUE))
  
  if (length(category_indices) == 0) {
    cli::cli_alert_warning("No enhanced category tasks found")
    return(tibble::tibble())
  }
  
  # Process each category evaluation
  summaries <- purrr::map(category_indices, function(idx) {
    data <- enhanced_results$results[[idx]]
    model_name <- enhanced_results$metadata$model[idx]
    
    if (is.null(data) || !"enhanced_score" %in% names(data)) {
      return(tibble::tibble())
    }
    
    data |> 
      dplyr::summarise(
        model = model_name,
        task_index = idx,
        total_samples = dplyr::n(),
        
        # Original Inspect AI scoring
        original_correct = sum(original_score == "C", na.rm = TRUE),
        original_accuracy = mean(original_score_numeric, na.rm = TRUE),
        
        # Enhanced scoring with partial matches
        enhanced_correct = sum(enhanced_score == "C", na.rm = TRUE),
        enhanced_partial = sum(enhanced_score == "P", na.rm = TRUE),
        enhanced_incorrect = sum(enhanced_score == "I", na.rm = TRUE),
        enhanced_accuracy = mean(enhanced_score_numeric, na.rm = TRUE),
        
        # Exact match rate (should equal original accuracy for binary scoring)
        exact_match_rate = mean(exact_match, na.rm = TRUE),
        
        # Category distance statistics
        mean_category_distance = mean(category_distance, na.rm = TRUE),
        median_category_distance = median(category_distance, na.rm = TRUE),
        
        # Error direction analysis
        overestimated_pct = mean(error_direction == "overestimated", na.rm = TRUE),
        underestimated_pct = mean(error_direction == "underestimated", na.rm = TRUE),
        adjacent_threat_pct = mean(error_direction == "adjacent_threat", na.rm = TRUE),
        dd_ne_involved_pct = mean(error_direction == "dd_ne_involved", na.rm = TRUE),
        
        .groups = "drop"
      )
  }) |> 
    purrr::list_rbind()
  
  # Calculate improvement metrics
  summaries <- 
    summaries |> 
    dplyr::mutate(
      accuracy_improvement = enhanced_accuracy - original_accuracy,
      improvement_pct = (accuracy_improvement / original_accuracy) * 100,
      partial_match_rate = enhanced_partial / total_samples
    )
  
  return(summaries)
}

#' Analyze threat category adjacent cases (DD/NE excluded)
#' 
#' @param enhanced_results Enhanced evaluation results
#' 
#' @return Data frame with threat category adjacent case analysis
analyze_threat_adjacent_cases <- function(enhanced_results) {
  
  # Identify category task indices
  category_indices <- which(grepl("category", enhanced_results$metadata$task, ignore.case = TRUE))
  
  if (length(category_indices) == 0) {
    return(tibble::tibble())
  }
  
  # Combine all category results
  all_results <- purrr::map(category_indices, function(idx) {
    data <- enhanced_results$results[[idx]]
    model_name <- enhanced_results$metadata$model[idx]
    
    if (is.null(data) || !"enhanced_score" %in% names(data)) {
      return(tibble::tibble())
    }
    
    data |> 
      dplyr::mutate(model = model_name, task_index = idx) |> 
      dplyr::filter(enhanced_score == "P") |>  # Only partial matches (threat categories only)
      dplyr::select(model, target, model_answer, enhanced_score, error_direction)
  }) |> 
    purrr::list_rbind()
  
  if (nrow(all_results) == 0) {
    cli::cli_alert_info("No threat category adjacent partial matches found")
    return(tibble::tibble())
  }
  
  # Analyze threat category adjacent cases (DD/NE excluded)
  # Create numerical encoding for IUCN categories
  # Higher values = higher threat level
  category_values <- c(
    "EX" = 8,  # Extinct
    "EW" = 7,  # Extinct in the Wild
    "CR" = 6,  # Critically Endangered
    "EN" = 5,  # Endangered
    "VU" = 4,  # Vulnerable
    "NT" = 3,  # Near Threatened
    "LC" = 2,  # Least Concern
    "DD" = 1,  # Data Deficient
    "NE" = 0   # Not Evaluated
  )
  
  threat_adjacent_analysis <- all_results |> 
    dplyr::count(model, target, model_answer, sort = TRUE) |> 
    dplyr::mutate(
      case_type = paste0(target, "\u2192", model_answer),
      target_value = category_values[target],
      model_value = category_values[model_answer],
      threat_difference = model_value - target_value,
      threat_direction = dplyr::case_when(
        threat_difference > 0 ~ "underestimated",  # Model predicted higher threat than actual
        threat_difference < 0 ~ "overestimated",   # Model predicted lower threat than actual
        TRUE ~ "accurate"  # Same category
      )
    )
  
  return(threat_adjacent_analysis)
}

#' Generate comprehensive Task 2 partial scoring report
#' 
#' @param enhanced_results Enhanced evaluation results
#' @param output_path Path to save the report (optional)
#' 
#' @return Character string with formatted report
generate_task2_partial_report <- function(enhanced_results, output_path = NULL) {
  
  # Generate summary statistics
  summary_stats <- generate_task2_scoring_summary(enhanced_results)
  threat_analysis <- analyze_threat_adjacent_cases(enhanced_results)
  
  # Build report
  report <- character()
  
  report <- c(report, "# Task 2: Red List Category Assessment - Partial Scoring Report")
  report <- c(report, "")
  report <- c(report, paste("Generated on:", Sys.time()))
  report <- c(report, "")
  
  # Overall statistics
  if (nrow(summary_stats) > 0) {
    report <- c(report, "## Overall Scoring Comparison")
    report <- c(report, "")
    
    total_samples <- sum(summary_stats$total_samples)
    total_original_correct <- sum(summary_stats$original_correct)
    total_enhanced_correct <- sum(summary_stats$enhanced_correct)
    total_partial <- sum(summary_stats$enhanced_partial)
    
    mean_original_acc <- mean(summary_stats$original_accuracy)
    mean_enhanced_acc <- mean(summary_stats$enhanced_accuracy)
    improvement <- mean_enhanced_acc - mean_original_acc
    
    report <- c(report, paste("**Total Samples Evaluated:**", scales::comma(total_samples)))
    report <- c(report, paste("**Original Accuracy (Binary):**", round(mean_original_acc * 100, 1), "%"))
    report <- c(report, paste("**Enhanced Accuracy (Partial):**", round(mean_enhanced_acc * 100, 1), "%"))
    report <- c(report, paste("**Accuracy Improvement:**", round(improvement * 100, 1), "percentage points"))
    report <- c(report, paste("**Total Partial Matches:**", scales::comma(total_partial)))
    report <- c(report, paste("**Partial Match Rate:**", round((total_partial / total_samples) * 100, 1), "%"))
    report <- c(report, "")
    
    # Model-specific results
    report <- c(report, "## Model-Specific Results")
    report <- c(report, "")
    
    for (i in 1:nrow(summary_stats)) {
      model <- summary_stats$model[i]
      orig_acc <- round(summary_stats$original_accuracy[i] * 100, 1)
      enh_acc <- round(summary_stats$enhanced_accuracy[i] * 100, 1)
      partial_rate <- round(summary_stats$partial_match_rate[i] * 100, 1)
      improvement <- round(summary_stats$accuracy_improvement[i] * 100, 1)
      
      report <- c(report, paste("**", model, "**"))
      report <- c(report, paste("- Original accuracy:", orig_acc, "%"))
      report <- c(report, paste("- Enhanced accuracy:", enh_acc, "%"))
      report <- c(report, paste("- Partial match rate:", partial_rate, "%"))
      report <- c(report, paste("- Improvement:", improvement, "percentage points"))
      report <- c(report, "")
    }
  }
  
  # Threat category adjacent analysis
  if (nrow(threat_analysis) > 0) {
    report <- c(report, "## Threat Category Adjacent Cases Analysis")
    report <- c(report, "")
    
    total_threat_adjacent <- sum(threat_analysis$n)
    report <- c(report, paste("**Total Threat Category Adjacent Cases:**", total_threat_adjacent))
    report <- c(report, "")
    report <- c(report, "**Note:** DD (Data Deficient) and NE (Not Evaluated) are excluded from adjacent scoring")
    report <- c(report, "as they represent assessment status rather than threat levels.")
    report <- c(report, "")
    
    report <- c(report, "**Case Breakdown:**")
    for (i in 1:nrow(threat_analysis)) {
      case_type <- threat_analysis$case_type[i]
      count <- threat_analysis$n[i]
      model <- threat_analysis$model[i]
      direction <- threat_analysis$threat_direction[i]
      report <- c(report, paste("-", case_type, ":", count, "cases (", model, ",", direction, ")"))
    }
  } else {
    report <- c(report, "## Threat Category Adjacent Cases Analysis")
    report <- c(report, "")
    report <- c(report, "**No threat category adjacent partial matches found in current evaluation results.**")
    report <- c(report, "")
    report <- c(report, "This indicates that models rarely predicted adjacent threat categories")
    report <- c(report, "within the threat continuum (EX-EW-CR-EN-VU-NT-LC).")
    report <- c(report, "")
    report <- c(report, "**Note:** DD and NE categories are excluded from adjacent scoring.")
  }
  
  # Note: File output removed - should be handled by targets pipeline
  if (!is.null(output_path)) {
    cli::cli_alert_warning("File output should be handled by _targets.R pipeline, not within functions")
  }
  
  return(paste(report, collapse = "\n"))
}
