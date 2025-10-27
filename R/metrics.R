# ==============================================================================
# Task 1: Taxonomic Classification Metrics
# ==============================================================================

extract_task1_metrics <- function(results) {
  if (nrow(results) == 0) {
    return(tibble::tibble())
  }

  # Score mapping: C = Correct, P = Partially Correct, I = Incorrect
  results |>
    dplyr::select(
      sample_id,
      input,
      target,
      model_answer,
      score,
      explanation,
      choices
    ) |>
    dplyr::mutate(
      # Convert score to numeric for analysis
      score_numeric = dplyr::case_when(
        score == "C" ~ 1.0, # Correct
        score == "P" ~ 0.5, # Partially Correct
        score == "I" ~ 0.0, # Incorrect
        TRUE ~ NA_real_
      ),
      # Check if model answer matches target
      exact_match = (model_answer == target),
      match_status = dplyr::case_when(
        exact_match & score == "C" ~ "Correct Match",
        exact_match & score != "C" ~ "Match but Wrong Score",
        !exact_match & score == "C" ~ "No Match but Correct",
        TRUE ~ "No Match and Wrong"
      ),
      # Extract taxonomic level information from choices
      taxonomic_levels = purrr::map(choices, extract_taxonomic_levels)
    ) |>
    dplyr::mutate(task = "taxonomy")
}

summarise_task1_metrics <- function(df) {
  df |>
    dplyr::summarise(
      task_name = dplyr::first(task_name), # Full task name with model info
      model = dplyr::first(model), # Model info only
      total_samples = dplyr::n(),
      correct_count = sum(score == "C", na.rm = TRUE),
      partial_count = sum(score == "P", na.rm = TRUE),
      incorrect_count = sum(score == "I", na.rm = TRUE),
      accuracy_rate = mean(score_numeric, na.rm = TRUE),
      exact_match_rate = mean(exact_match, na.rm = TRUE),
      .groups = "drop"
    )
}

# Helper function to extract taxonomic levels from choices
extract_taxonomic_levels <- function(choice_list) {
  if (is.na(choice_list[[1]])) {
    return(NA)
  }

  # Parse taxonomic hierarchy from choice strings
  levels <- c("Kingdom", "Phylum", "Class", "Order", "Family")
  return(levels)
}

# ==============================================================================
# Task 2: Red List Category Metrics
# ==============================================================================

#' Calculate conceptual category distance between IUCN Red List categories
#'
#' This function calculates distance between categories while respecting the
#' conceptual separation between threat categories (EX-LC) and assessment
#' status categories (DD, NE).
#'
#' @param target Target category
#' @param model_answer Predicted category
#'
#' @return Numeric distance, or NA if categories are not comparable
calculate_conceptual_category_distance <- function(target, model_answer) {
  threat_categories <- c("EX", "EW", "CR", "EN", "VU", "NT", "LC")
  assessment_categories <- c("DD") # "NE" is not included as it indicates no assessment

  # Handle NA cases
  if (is.na(target) | is.na(model_answer)) {
    return(NA_real_)
  }

  # Same threat category type
  if (target %in% threat_categories & model_answer %in% threat_categories) {
    return(abs(
      match(target, threat_categories) - match(model_answer, threat_categories)
    ))
  }

  # Same assessment status type
  if (
    target %in% assessment_categories & model_answer %in% assessment_categories
  ) {
    return(abs(
      match(target, assessment_categories) -
        match(model_answer, assessment_categories)
    ))
  }

  # Different category types: not directly comparable
  # Return NA to indicate conceptual incomparability
  return(NA_real_)
}

extract_task2_metrics <- function(results) {
  if (nrow(results) == 0) {
    return(tibble::tibble())
  }

  # IUCN Red List categories
  rl_categories <- c("EX", "EW", "CR", "EN", "VU", "NT", "LC", "DD")

  results |>
    dplyr::select(
      sample_id,
      input,
      target,
      model_answer,
      score,
      explanation
    ) |>
    dplyr::mutate(
      # Convert score to numeric (Note: Task 2 uses binary match() scorer, so P never occurs from Inspect AI)
      # Partial scoring is added later via R/task2_partial_scoring.R
      score_numeric = dplyr::case_when(
        score == "C" ~ 1.0, # Correct (only this occurs from Inspect AI)
        # score == "P" ~ 0.5,    # Partially Correct (never occurs, kept for consistency)
        score == "I" ~ 0.0, # Incorrect
        TRUE ~ NA_real_
      ),
      exact_match = (model_answer == target),
      # Calculate conceptual category distance
      category_distance = purrr::map2_dbl(
        target,
        model_answer,
        calculate_conceptual_category_distance
      )
    ) |>
    dplyr::mutate(task = "category")
}

summarise_task2_metrics <- function(df) {
  df |>
    dplyr::summarise(
      task_name = dplyr::first(task_name), # Full task name with model info
      model = dplyr::first(model), # Model info only
      total_samples = dplyr::n(),
      correct_count = sum(score == "C", na.rm = TRUE),
      partial_count = sum(score == "P", na.rm = TRUE),
      incorrect_count = sum(score == "I", na.rm = TRUE),
      accuracy_rate = mean(score_numeric, na.rm = TRUE),
      exact_match_rate = mean(exact_match, na.rm = TRUE),
      mean_category_distance = mean(category_distance, na.rm = TRUE),
      .groups = "drop"
    )
}

# ==============================================================================
# Task 3: Geographic Distribution Metrics
# ==============================================================================

#' Parse explanation text to extract location evaluation details
#'
#' @param explanation Character string containing explanation text
#' @return List with missing_countries, not_approved_countries, extra_countries, and correct_countries vectors
parse_location_explanation <- function(explanation) {
  if (is.na(explanation) || explanation == "") {
    return(list(
      missing_countries = character(0),
      not_approved_countries = character(0),
      extra_countries = character(0),
      correct_countries = character(0)
    ))
  }

  # Extract Missing countries using regex
  missing_pattern <- "Missing: \\[([^\\]]+)\\]"
  missing_countries <- character(0)
  missing_content <- tryCatch(
    {
      stringr::str_match(explanation, missing_pattern)[, 2]
    },
    error = function(e) NA_character_
  )
  if (!is.na(missing_content)) {
    missing_countries <- stringr::str_split(missing_content, ",\\s*")[[1]] |>
      stringr::str_remove_all("['\"]") |>
      stringr::str_trim()
  }

  # Extract NOT IN APPROVED LIST countries using regex
  not_approved_pattern <- "NOT IN APPROVED LIST: \\[([^\\]]+)\\]"
  not_approved_countries <- character(0)
  not_approved_content <- tryCatch(
    {
      stringr::str_match(explanation, not_approved_pattern)[, 2]
    },
    error = function(e) NA_character_
  )
  if (!is.na(not_approved_content)) {
    not_approved_countries <- stringr::str_split(
      not_approved_content,
      ",\\s*"
    )[[1]] |>
      stringr::str_remove_all("['\"]") |>
      stringr::str_trim()
  }

  # Extract Extra countries using regex
  extra_pattern <- "Extra: \\[([^\\]]+)\\]"
  extra_countries <- character(0)
  extra_content <- tryCatch(
    {
      stringr::str_match(explanation, extra_pattern)[, 2]
    },
    error = function(e) NA_character_
  )
  if (!is.na(extra_content)) {
    extra_countries <- stringr::str_split(extra_content, ",\\s*")[[1]] |>
      stringr::str_remove_all("['\"]") |>
      stringr::str_trim()
  }

  # Extract Correct countries using regex (from patterns like "Correct: ['Argentina', 'Brazil', 'Paraguay']")
  correct_pattern <- "Correct: \\[([^\\]]+)\\]"
  correct_countries <- character(0)
  correct_content <- tryCatch(
    {
      stringr::str_match(explanation, correct_pattern)[, 2]
    },
    error = function(e) NA_character_
  )
  if (!is.na(correct_content)) {
    correct_countries <- stringr::str_split(correct_content, ",\\s*")[[1]] |>
      stringr::str_remove_all("['\"]") |>
      stringr::str_trim()
  }

  return(list(
    missing_countries = missing_countries,
    not_approved_countries = not_approved_countries,
    extra_countries = extra_countries,
    correct_countries = correct_countries
  ))
}

#' Extract enhanced Task 3 metrics with Missing and NOT IN APPROVED LIST analysis
extract_task3_metrics <- function(results) {
  explanation_data <-
    purrr::map(results$explanation, parse_location_explanation)

  # Extract parsed components
  results <-
    results |>
    dplyr::mutate(
      missing_countries = purrr::map(explanation_data, ~ .x$missing_countries),
      not_approved_countries = purrr::map(
        explanation_data,
        ~ .x$not_approved_countries
      ),
      extra_countries = purrr::map(explanation_data, ~ .x$extra_countries),
      n_missing = purrr::map_int(missing_countries, length),
      n_not_approved = purrr::map_int(not_approved_countries, length)
    )

  # Parse country lists and calculate set-based metrics
  results |>
    dplyr::select(
      sample_id,
      input,
      target,
      model_answer,
      score,
      explanation,
      missing_countries,
      not_approved_countries,
      extra_countries,
      n_missing,
      n_not_approved
    ) |>
    dplyr::mutate(
      # Split country lists
      target_countries = purrr::map(
        target,
        ~ if (is.na(.x)) {
          character(0)
        } else {
          vals <- stringr::str_split(.x, ";\\s*")[[1]] |> stringr::str_trim()
          vals[nchar(vals) > 0]
        }
      ),
      predicted_countries = purrr::map(
        model_answer,
        ~ if (is.na(.x)) {
          character(0)
        } else {
          vals <- stringr::str_split(.x, ",\\s*")[[1]] |> stringr::str_trim()
          vals[nchar(vals) > 0]
        }
      ),

      # Calculate set metrics
      precision = purrr::map2_dbl(
        target_countries,
        predicted_countries,
        calculate_precision
      ),
      recall = purrr::map2_dbl(
        target_countries,
        predicted_countries,
        calculate_recall
      ),
      f1_score = ifelse(
        precision + recall > 0,
        2 * precision * recall / (precision + recall),
        0
      ),
      jaccard_similarity = purrr::map2_dbl(
        target_countries,
        predicted_countries,
        calculate_jaccard
      ),

      # Enhanced metrics using explanation data
      # Hallucination rate: binary indicator for presence of invalid countries
      hallucination_rate = purrr::map2_dbl(
        predicted_countries,
        not_approved_countries,
        function(pred, not_appr) {
          if (length(pred) == 0) {
            return(0)
          }
          # For now, count non-empty not_approved as hallucination
          if (length(not_appr) > 0 && any(nchar(not_appr) > 0)) 1 else 0
        }
      ),

      # Geographic Attribution Index (GAI): ratio of invalid countries to total predicted
      # Similar to TAI but for geographic context
      geographic_attribution_index = purrr::map2_dbl(
        predicted_countries,
        not_approved_countries,
        function(pred, not_appr) {
          if (length(pred) == 0) {
            return(0)
          }
          length(not_appr) / length(pred)
        }
      ),

      # Missing rate: missing countries / target countries
      missing_rate = purrr::map2_dbl(
        target_countries,
        missing_countries,
        function(targ, miss) {
          if (length(targ) == 0) {
            return(0)
          }
          length(miss) / length(targ)
        }
      ),

      # Convert score to numeric
      score_numeric = dplyr::case_when(
        score == "C" ~ 1.0, # Complete match
        score == "P" ~ 0.5, # Partial match
        score == "I" ~ 0.0, # No match
        TRUE ~ NA_real_
      ),
      exact_match = (model_answer == target),
      match_status = dplyr::case_when(
        exact_match & score == "C" ~ "Correct Match",
        exact_match & score != "C" ~ "Match but Wrong Score",
        !exact_match & score == "C" ~ "No Match but Correct",
        TRUE ~ "No Match and Wrong"
      ),
      # 国数の統計
      n_target_countries = purrr::map_int(target_countries, length),
      n_predicted_countries = purrr::map_int(predicted_countries, length),
    ) |>
    dplyr::mutate(task = "location")
}

summarise_task3_metrics <- function(df) {
  df |>
    dplyr::summarise(
      task_name = dplyr::first(task_name), # Full task name with model info
      model = dplyr::first(model), # Model info only
      total_samples = dplyr::n(),
      correct_count = sum(score == "C", na.rm = TRUE),
      partial_count = sum(score == "P", na.rm = TRUE),
      incorrect_count = sum(score == "I", na.rm = TRUE),
      accuracy_rate = mean(score_numeric, na.rm = TRUE),
      exact_match_rate = mean(exact_match, na.rm = TRUE),
      mean_precision = mean(precision, na.rm = TRUE),
      mean_recall = mean(recall, na.rm = TRUE),
      mean_f1 = mean(f1_score, na.rm = TRUE),
      mean_jaccard = mean(jaccard_similarity, na.rm = TRUE),
      # New enhanced metrics
      mean_missing_rate = mean(missing_rate, na.rm = TRUE),
      mean_hallucination_rate = mean(hallucination_rate, na.rm = TRUE),
      mean_geographic_attribution_index = mean(
        geographic_attribution_index,
        na.rm = TRUE
      ),
      samples_with_missing = sum(n_missing > 0, na.rm = TRUE),
      samples_with_hallucinations = sum(n_not_approved > 0, na.rm = TRUE),
      total_missing_countries = sum(n_missing, na.rm = TRUE),
      total_hallucinated_responses = sum(n_not_approved, na.rm = TRUE),
      .groups = "drop"
    )
}

# Helper functions for set-based metrics
calculate_precision <- function(target_set, predicted_set) {
  if (length(predicted_set) == 0) {
    return(0)
  }
  correct <- intersect(target_set, predicted_set)
  precision <-
    length(correct) / length(predicted_set)
  return(precision)
}

calculate_recall <- function(target_set, predicted_set) {
  if (length(target_set) == 0) {
    return(0)
  }
  correct <- intersect(target_set, predicted_set)
  recall <- length(correct) / length(target_set)
  return(recall)
}

calculate_jaccard <- function(target_set, predicted_set) {
  union_size <- length(union(target_set, predicted_set))
  if (union_size == 0) {
    return(0)
  }
  length(intersect(target_set, predicted_set)) / union_size
}

# ==============================================================================
# Task 4: Threat Identification Metrics
# ==============================================================================

#' Parse explanation text to extract Missing and Extra threat categories
#'
#' @param explanation Character string containing explanation text
#' @return List with missing_threats and extra_threats vectors
parse_threat_explanation <- function(explanation) {
  if (is.na(explanation) || explanation == "") {
    return(list(missing_threats = character(0), extra_threats = character(0)))
  }

  # Extract Missing threats using regex
  missing_pattern <- "Missing: \\[([^\\]]+)\\]"
  missing_threats <- character(0)
  missing_content <- tryCatch(
    {
      stringr::str_match(explanation, missing_pattern)[, 2]
    },
    error = function(e) NA_character_
  )
  if (!is.na(missing_content)) {
    missing_threats <- stringr::str_split(missing_content, ",\\s*")[[1]] |>
      stringr::str_remove_all("['\"]") |>
      stringr::str_trim()
  }

  # Extract Extra threats using regex
  extra_pattern <- "Extra: \\[([^\\]]+)\\]"
  extra_threats <- character(0)
  extra_content <- tryCatch(
    {
      stringr::str_match(explanation, extra_pattern)[, 2]
    },
    error = function(e) NA_character_
  )
  if (!is.na(extra_content)) {
    extra_threats <- stringr::str_split(extra_content, ",\\s*")[[1]] |>
      stringr::str_remove_all("['\"]") |>
      stringr::str_trim()
  }

  return(list(
    missing_threats = missing_threats,
    extra_threats = extra_threats
  ))
}

#' Extract enhanced Task 4 metrics with Missing and Extra threat analysis
extract_task4_metrics <- function(results) {
  explanation_data <- purrr::map(results$explanation, parse_threat_explanation)

  # Extract parsed components
  results <-
    results |>
    dplyr::mutate(
      missing_threats = purrr::map(explanation_data, ~ .x$missing_threats),
      extra_threats = purrr::map(explanation_data, ~ .x$extra_threats),
      n_missing = purrr::map_int(missing_threats, length),
      n_extra = purrr::map_int(extra_threats, length)
    )

  # Parse threat lists and calculate metrics
  results |>
    dplyr::mutate(
      # Split threat lists
      target_threats = purrr::map(
        target,
        ~ if (is.na(.x)) {
          character(0)
        } else {
          vals <- stringr::str_split(.x, ";\\s*")[[1]] |> stringr::str_trim()
          vals[nchar(vals) > 0]
        }
      ),
      predicted_threats = purrr::map(
        model_answer,
        ~ if (is.na(.x)) {
          character(0)
        } else {
          vals <- stringr::str_split(.x, ",\\s*")[[1]] |> stringr::str_trim()
          vals[nchar(vals) > 0]
        }
      ),

      # Calculate threat-specific metrics
      threat_precision = purrr::map2_dbl(
        target_threats,
        predicted_threats,
        calculate_precision
      ),
      threat_recall = purrr::map2_dbl(
        target_threats,
        predicted_threats,
        calculate_recall
      ),
      threat_f1 = ifelse(
        threat_precision + threat_recall > 0,
        2 *
          threat_precision *
          threat_recall /
          (threat_precision + threat_recall),
        0
      ),

      # Enhanced metrics using explanation data
      # Missing rate: missing threats / target threats
      missing_rate = purrr::map2_dbl(
        target_threats,
        missing_threats,
        function(target, missing) {
          if (length(target) == 0) {
            return(0)
          }
          length(missing) / length(target)
        }
      ),

      # Extra threat rate: extra threats / predicted threats
      extra_rate = purrr::map2_dbl(
        predicted_threats,
        extra_threats,
        function(pred, extra) {
          if (length(pred) == 0) {
            return(0)
          }
          length(extra) / length(pred)
        }
      ),

      # Legacy hallucination rate (for compatibility) - use Extra threats from explanation
      hallucination_rate = purrr::map2_dbl(
        predicted_threats,
        extra_threats,
        function(pred, extra) {
          if (length(pred) == 0) {
            return(0)
          }
          length(extra) / length(pred)
        }
      ),

      # Convert score to numeric
      score_numeric = dplyr::case_when(
        score == "C" ~ 1.0, # Complete match
        score == "P" ~ 0.5, # Partial match
        score == "I" ~ 0.0, # No match/incorrect
        TRUE ~ NA_real_
      ),
      exact_match = (model_answer == target),
      match_status = dplyr::case_when(
        exact_match & score == "C" ~ "Correct Match",
        exact_match & score != "C" ~ "Match but Wrong Score",
        !exact_match & score == "C" ~ "No Match but Correct",
        TRUE ~ "No Match and Wrong"
      )
    ) |>
    dplyr::mutate(task = "threats")
}

summarise_task4_metrics <- function(df) {
  df |>
    dplyr::summarise(
      task_name = dplyr::first(task_name), # Full task name with model info
      model = dplyr::first(model), # Model info only
      total_samples = dplyr::n(),
      correct_count = sum(score == "C", na.rm = TRUE),
      partial_count = sum(score == "P", na.rm = TRUE),
      incorrect_count = sum(score == "I", na.rm = TRUE),
      accuracy_rate = mean(score_numeric, na.rm = TRUE),
      exact_match_rate = mean(exact_match, na.rm = TRUE),
      mean_precision = mean(threat_precision, na.rm = TRUE),
      mean_recall = mean(threat_recall, na.rm = TRUE),
      mean_f1 = mean(threat_f1, na.rm = TRUE),
      mean_hallucination_rate = mean(hallucination_rate, na.rm = TRUE),
      # New enhanced metrics
      mean_missing_rate = mean(missing_rate, na.rm = TRUE),
      mean_extra_rate = mean(extra_rate, na.rm = TRUE),
      samples_with_missing = sum(n_missing > 0, na.rm = TRUE),
      samples_with_extra = sum(n_extra > 0, na.rm = TRUE),
      total_missing_threats = sum(n_missing, na.rm = TRUE),
      total_extra_threats = sum(n_extra, na.rm = TRUE),
      # Count samples with NA targets (no threat data)
      na_target_count = sum(purrr::map_lgl(target_threats, ~ length(.x) == 0)),
      .groups = "drop"
    )
}

# ==============================================================================
# Main Extraction Function
# ==============================================================================

#' Extract task-specific metrics from evaluation results
#'
#' @param parsed_eval_results List containing parsed evaluation results
#' @param task_definitions Named list of task definitions with extractor functions
#' @param tasks Character vector of task names to process (default: "all")
#' @param verbose Logical indicating whether to print detailed progress
#'
#' @return A list with three elements:
#'   - metadata: Original metadata from parsed_eval_results
#'   - results: List of detailed metrics by task type
#'   - summarise: List of aggregated summaries by task type
extract_task_metrics <- function(
  parsed_eval_results,
  task_definitions,
  tasks = "all",
  verbose = TRUE
) {
  # Validate inputs
  valid_tasks <- c("all", names(task_definitions))
  tasks <- rlang::arg_match(tasks, valid_tasks, multiple = TRUE)

  if ("all" %in% tasks) {
    tasks <- names(task_definitions)
  }

  # Extract metadata
  metadata <- parsed_eval_results$metadata

  # Create named list of results
  task_results <- parsed_eval_results$results |>
    purrr::set_names(paste0(
      metadata$task,
      "/",
      stringr::str_c("provider=", metadata$model)
    ))

  # Print processing information
  if (verbose) {
    cli::cli_h1("Task-Specific Metrics Extraction")
    cli::cli_alert_info("Processing {length(tasks)} task type{?s}")
    cli::cli_alert_info("Found {length(task_results)} evaluation result{?s}")

    # Display available tasks
    cli::cli_h2("Available Tasks")
    for (task_name in names(task_results)) {
      n_samples <- nrow(task_results[[task_name]])
      cli::cli_li("{task_name}: {n_samples} sample{?s}")
    }
  }

  # Process each task type
  all_task_metrics <- list()
  all_task_summarise <- list()

  for (task_type in tasks) {
    task_def <- task_definitions[[task_type]]

    if (verbose) {
      cli::cli_h3("Processing {task_def$name}")
    }

    # Find matching tasks
    matching_tasks <- names(task_results)[
      grepl(task_def$pattern, names(task_results), ignore.case = TRUE)
    ]

    if (length(matching_tasks) == 0) {
      cli::cli_alert_warning("No tasks found for pattern: {task_def$pattern}")
      next
    }

    task_results_subset <-
      task_results[grepl(
        task_def$pattern,
        names(task_results),
        ignore.case = TRUE
      )]

    # Process matching tasks
    task_type_metrics <- purrr::map(
      matching_tasks,
      ~ process_single_task(.x, task_results_subset[[.x]], task_def, verbose),
      .progress = TRUE
    ) |>
      purrr::set_names(matching_tasks) # Preserve task names with model info

    # Generate summarised data using task-specific summariser
    task_type_summarise <-
      task_type_metrics |>
      purrr::map(task_def$summariser) |>
      purrr::list_rbind()

    # Store results for this task type
    all_task_metrics[[task_type]] <- task_type_metrics
    all_task_summarise[[task_type]] <- task_type_summarise
  }

  # Return structured output with both 'summarise' (preferred) and 'summary' (compat)
  return(list(
    metadata = metadata,
    results = all_task_metrics,
    summarise = all_task_summarise,
    summary = all_task_summarise
  ))
}

# ==============================================================================
# Helper Functions
# ==============================================================================

#' Process a single task
#'
#' @param task_name Name of the task
#' @param task_data Data frame containing task results
#' @param task_def Task definition with extractor function
#' @param verbose Logical indicating whether to print progress
#'
#' @return A tibble with extracted metrics
process_single_task <- function(
  task_name,
  task_data,
  task_def,
  verbose = TRUE
) {
  # Skip empty datasets
  if (nrow(task_data) == 0) {
    if (verbose) {
      cli::cli_alert_warning("Skipping {task_name}: No data")
    }
    return(NULL)
  }

  # Extract model name from task_name (e.g., "taxon/provider=ollama/gemma3:27b")
  model_info <- tryCatch(
    {
      stringr::str_match(task_name, "provider=(.+)$")[, 2]
    },
    error = function(e) NA_character_
  )

  # Extract metrics using task-specific function
  tryCatch(
    {
      metrics <- task_def$extractor(task_data)

      # Add task identification
      metrics$task_name <- task_name
      metrics$task_type <- task_def$name
      metrics$model <- model_info # Add model information

      if (verbose) {
        cli::cli_alert_success(
          "Processed {task_name}: {nrow(task_data)} samples"
        )
      }

      return(metrics)
    },
    error = function(e) {
      cli::cli_alert_danger("Error processing {task_name}: {e$message}")
      return(NULL)
    }
  )
}

process_single_task_summarise <- function(
  task_name,
  task_data,
  task_def,
  verbose = TRUE
) {
  # Skip empty datasets
  if (nrow(task_data) == 0) {
    if (verbose) {
      cli::cli_alert_warning("Skipping {task_name}: No data")
    }
    return(NULL)
  }

  # Extract model name from task_name (e.g., "taxon/provider=ollama/gemma3:27b")
  model_info <- tryCatch(
    {
      stringr::str_match(task_name, "provider=(.+)$")[, 2]
    },
    error = function(e) NA_character_
  )

  # Extract metrics using task-specific function
  tryCatch(
    {
      metrics <- task_def$summariser(task_data)

      # Add task identification
      metrics$task_name <- task_name
      metrics$task_type <- task_def$name
      metrics$model <- model_info # Add model information

      if (verbose) {
        cli::cli_alert_success(
          "Processed {task_name}: {nrow(task_data)} samples"
        )
      }

      return(metrics)
    },
    error = function(e) {
      cli::cli_alert_danger("Error processing {task_name}: {e$message}")
      return(NULL)
    }
  )
}

#' Combine task metrics into a single tibble
#'
#' @param task_metrics List of task metric tibbles
#' @param verbose Logical indicating whether to print summary
#'
#' @return A combined tibble with all metrics
combine_task_metrics <- function(task_metrics, verbose = TRUE) {
  # Remove NULL entries
  task_metrics <- task_metrics[!sapply(task_metrics, is.null)]

  if (length(task_metrics) == 0) {
    cli::cli_alert_warning("No metrics extracted")
    return(tibble::tibble())
  }

  # Combine all metrics
  combined <- dplyr::bind_rows(task_metrics)

  if (verbose) {
    cli::cli_h2("Extraction Summary")
    cli::cli_alert_success(
      "Extracted metrics for {nrow(combined)} task-model combination{?s}"
    )

    # Summary by task type
    task_summary <-
      combined |>
      dplyr::group_by(task_type) |>
      dplyr::summarise(
        n_evaluations = dplyr::n(),
        total_samples = sum(total_samples, na.rm = TRUE),
        mean_accuracy = mean(accuracy_rate, na.rm = TRUE),
        .groups = "drop"
      )

    cli::cli_h3("Summary by Task Type")
    print(task_summary)
  }

  return(combined)
}

# ==============================================================================
# GLMM Analysis Functions for Rate Data
# ==============================================================================

#' Perform GLMM analysis for rate data across models and tasks
#'
#' @param combined_metrics Combined metrics tibble
#' @param detailed_results Detailed results with individual observations (optional)
#' @param response_var Character string specifying response variable (default: "accuracy_rate")
#' @param alpha Significance level for tests (default: 0.05)
#' @param family GLM family ("binomial" for rates, "poisson" for counts)
#'
#' @return List containing GLMM results and comparisons
perform_glmm_analysis <- function(
  combined_metrics,
  detailed_results = NULL,
  response_var = "accuracy_rate",
  alpha = 0.05,
  family = "binomial"
) {
  cli::cli_h1("GLMM Analysis for Rate Data")
  cli::cli_alert_info("Response variable: {response_var}")
  cli::cli_alert_info("Family: {family}")
  cli::cli_alert_info("Significance level: {alpha}")

  # Check required packages
  required_packages <- c("lme4", "car", "emmeans")
  missing_packages <- required_packages[
    !sapply(required_packages, requireNamespace, quietly = TRUE)
  ]

  if (length(missing_packages) > 0) {
    cli::cli_alert_danger(
      "Missing required packages: {paste(missing_packages, collapse = ', ')}"
    )
    cli::cli_alert_info(
      "Install with: install.packages(c({paste(shQuote(missing_packages), collapse = ', ')}))"
    )
    return(NULL)
  }

  # Prepare data for GLMM
  analysis_data <- prepare_glmm_data(
    combined_metrics,
    detailed_results,
    response_var
  )

  if (nrow(analysis_data) == 0) {
    cli::cli_alert_warning("No valid data for GLMM analysis")
    return(NULL)
  }

  results <- list()

  # 1. Fit GLMM models
  cli::cli_h2("Model Fitting")

  if (family == "binomial") {
    # Convert rates to successes/trials format
    analysis_data <-
      analysis_data |>
      dplyr::mutate(
        successes = round(response * total_samples),
        failures = total_samples - successes,
        cbind_response = cbind(successes, failures)
      )

    # Fit models with different complexity
    models <- fit_binomial_glmm(analysis_data, alpha)
  } else {
    models <- fit_gaussian_glmm(analysis_data, alpha)
  }

  results$models <- models

  # 2. Model comparison
  cli::cli_h2("Model Comparison")
  results$model_comparison <- compare_glmm_models(models)

  # 3. Fixed effects analysis
  cli::cli_h2("Fixed Effects Analysis")
  best_model <- if (!is.null(models$full_model)) {
    models$full_model
  } else {
    models$main_model
  }
  if (!is.null(best_model)) {
    results$fixed_effects <- analyze_fixed_effects(best_model, alpha)
  }

  # 4. Post-hoc comparisons
  cli::cli_h2("Post-hoc Comparisons")
  if (!is.null(best_model)) {
    results$posthoc <- perform_glmm_posthoc(best_model, alpha)
  }

  # 5. Model diagnostics
  cli::cli_h2("Model Diagnostics")
  if (!is.null(best_model)) {
    results$diagnostics <- check_glmm_diagnostics(best_model)
  }

  # 6. Effect sizes and estimates
  results$estimates <- extract_glmm_estimates(best_model, alpha)

  # 7. Calculate additional effect sizes (RD, NNT, OR)
  cli::cli_h2("Effect Size Calculation")
  results$effect_sizes <- calculate_glmm_effect_sizes(results, alpha)

  # 8. Check for robustness considerations
  cli::cli_h2("Robustness Checks")

  # Check if Firth's penalized likelihood is recommended
  results$firth_check <- check_firth_requirement(analysis_data)
  if (results$firth_check$use_firth) {
    cli::cli_alert_info("Recommendation: {results$firth_check$reason}")
    cli::cli_alert_info(
      "Consider using Firth's penalized likelihood for extreme rates"
    )
  }

  # Perform Fisher's exact test if needed
  results$fishers_test <- perform_fishers_exact_tests(analysis_data)
  if (!is.null(results$fishers_test$pairwise_tests)) {
    cli::cli_alert_info(
      "Fisher's exact tests performed: {results$fishers_test$reason}"
    )
  }

  # Store analysis metadata
  results$metadata <- list(
    response_variable = response_var,
    family = family,
    alpha = alpha,
    n_observations = nrow(analysis_data),
    n_models = length(unique(analysis_data$model)),
    n_tasks = length(unique(analysis_data$task_type)),
    models = unique(analysis_data$model),
    tasks = unique(analysis_data$task_type),
    has_species_random_effect = "species_id" %in% colnames(analysis_data)
  )

  return(results)
}

#' Prepare data for GLMM analysis
#'
#' @param combined_metrics Combined metrics tibble
#' @param detailed_results Detailed results (optional)
#' @param response_var Response variable name
#'
#' @return Prepared data frame for GLMM
prepare_glmm_data <- function(
  combined_metrics,
  detailed_results,
  response_var
) {
  # Extract model information and prepare response
  analysis_data <-
    combined_metrics |>
    dplyr::mutate(
      model = tryCatch(
        {
          stringr::str_match(task_name, "provider=(.+)$")[, 2]
        },
        error = function(e) NA_character_
      ),
      response = .data[[response_var]]
    ) |>
    dplyr::filter(
      !is.na(response),
      !is.na(model),
      !is.na(task_type),
      response >= 0,
      response <= 1
    ) |>
    dplyr::mutate(
      model = factor(model),
      task_type = factor(task_type),
      # Add unique observation ID
      obs_id = dplyr::row_number(),
      # Extract species identifier if available (for random effects)
      species_id = if ("assessment_id" %in% colnames(combined_metrics)) {
        factor(assessment_id)
      } else {
        factor(paste(task_type, obs_id, sep = "_"))
      }
    )

  # If detailed results available, expand to individual observations
  if (!is.null(detailed_results) && length(detailed_results) > 0) {
    cli::cli_alert_info("Using detailed individual observations")
    # Implementation would expand to individual trial level data
    # For now, use aggregated data
  }

  return(analysis_data)
}

#' Fit binomial GLMM models
#'
#' @param data Prepared analysis data
#' @param alpha Significance level
#'
#' @return List of fitted models
fit_binomial_glmm <- function(data, alpha) {
  models <- list()

  # Check if we have the required columns
  required_cols <- c(
    "successes",
    "failures",
    "cbind_response",
    "model",
    "task_type",
    "obs_id"
  )
  missing_cols <- required_cols[!required_cols %in% colnames(data)]

  if (length(missing_cols) > 0) {
    cli::cli_alert_danger(
      "Missing required columns: {paste(missing_cols, collapse = ', ')}"
    )
    return(models)
  }

  # Check for extreme match rates that might require Firth's penalized likelihood
  extreme_rate <- mean(data$response, na.rm = TRUE)
  use_firth <- extreme_rate < 0.05 | extreme_rate > 0.95

  if (use_firth) {
    cli::cli_alert_info(
      "Extreme match rate detected ({round(extreme_rate * 100, 1)}%), considering Firth's penalized likelihood"
    )
  }

  # Determine random effects structure based on available data
  has_species <- "species_id" %in% colnames(data)

  # Try fitting models in order of complexity

  # 1. Try null model with species random effect if available
  if (has_species) {
    tryCatch(
      {
        cli::cli_alert_info("Fitting null model with species random effect...")
        models$null_model <- lme4::glmer(
          cbind_response ~ 1 + (1 | species_id),
          data = data,
          family = binomial,
          control = lme4::glmerControl(
            optimizer = "bobyqa",
            calc.derivs = FALSE
          )
        )
        cli::cli_alert_success(
          "Null model with species random effect fitted successfully"
        )
      },
      error = function(e) {
        cli::cli_alert_warning(
          "Species random effect model failed: {e$message}"
        )
        # Fallback to observation-level random effect
        tryCatch(
          {
            models$null_model <- lme4::glmer(
              cbind_response ~ 1 + (1 | obs_id),
              data = data,
              family = binomial,
              control = lme4::glmerControl(
                optimizer = "bobyqa",
                calc.derivs = FALSE
              )
            )
            cli::cli_alert_success(
              "Null model with obs random effect fitted successfully"
            )
          },
          error = function(e2) {
            cli::cli_alert_warning("Null model failed completely: {e2$message}")
          }
        )
      }
    )
  } else {
    tryCatch(
      {
        cli::cli_alert_info(
          "Fitting null model with observation random effect..."
        )
        models$null_model <- lme4::glmer(
          cbind_response ~ 1 + (1 | obs_id),
          data = data,
          family = binomial,
          control = lme4::glmerControl(
            optimizer = "bobyqa",
            calc.derivs = FALSE
          )
        )
        cli::cli_alert_success("Null model fitted successfully")
      },
      error = function(e) {
        cli::cli_alert_warning("Null model failed: {e$message}")
      }
    )
  }

  # 2. Try main effects model with appropriate random effects
  random_formula <- if (has_species) "(1|species_id)" else "(1|obs_id)"

  tryCatch(
    {
      cli::cli_alert_info("Fitting main effects model...")
      formula_str <- paste(
        "cbind_response ~ model + task_type +",
        random_formula
      )
      models$main_model <- lme4::glmer(
        as.formula(formula_str),
        data = data,
        family = binomial,
        control = lme4::glmerControl(optimizer = "bobyqa", calc.derivs = FALSE)
      )
      cli::cli_alert_success("Main effects model fitted successfully")
    },
    error = function(e) {
      cli::cli_alert_warning("Main effects model failed: {e$message}")
    }
  )

  # 3. Try full model with interaction
  tryCatch(
    {
      cli::cli_alert_info("Fitting full model with interaction...")
      formula_str <- paste(
        "cbind_response ~ model * task_type +",
        random_formula
      )
      models$full_model <- lme4::glmer(
        as.formula(formula_str),
        data = data,
        family = binomial,
        control = lme4::glmerControl(optimizer = "bobyqa", calc.derivs = FALSE)
      )
      cli::cli_alert_success("Full model fitted successfully")
    },
    error = function(e) {
      cli::cli_alert_warning("Full model failed: {e$message}")
    }
  )

  # 4. Fallback to simple GLM if mixed models fail
  if (length(models) == 0) {
    tryCatch(
      {
        cli::cli_alert_info("Trying simple GLM without random effects...")
        models$simple_model <- glm(
          cbind(successes, failures) ~ model * task_type,
          data = data,
          family = binomial
        )
        cli::cli_alert_success("Simple GLM fitted successfully")
      },
      error = function(e) {
        cli::cli_alert_danger("All model fitting failed: {e$message}")
      }
    )
  }

  valid_models <- length(models[!sapply(models, is.null)])
  cli::cli_alert_info("Successfully fitted {valid_models} model{?s}")

  return(models)
}

#' Fit Gaussian GLMM models (for transformed data)
#'
#' @param data Prepared analysis data
#' @param alpha Significance level
#'
#' @return List of fitted models
fit_gaussian_glmm <- function(data, alpha) {
  models <- list()

  # Apply logit transformation to rates
  data <- data |>
    dplyr::mutate(
      # Add small constant to avoid log(0)
      response_transformed = qlogis(pmax(pmin(response, 0.9999), 0.0001))
    )

  tryCatch(
    {
      # Fit models with transformed response
      models$null_model <- lme4::lmer(
        response_transformed ~ 1 + (1 | obs_id),
        data = data
      )

      models$main_model <- lme4::lmer(
        response_transformed ~ model + task_type + (1 | obs_id),
        data = data
      )

      models$full_model <- lme4::lmer(
        response_transformed ~ model * task_type + (1 | obs_id),
        data = data
      )
    },
    error = function(e) {
      cli::cli_alert_danger("Error fitting Gaussian models: {e$message}")
    }
  )

  return(models)
}

#' Compare GLMM models using AIC/BIC
#'
#' @param models List of fitted models
#'
#' @return Model comparison table
compare_glmm_models <- function(models) {
  if (length(models) == 0) {
    return(tibble::tibble())
  }

  # Filter for valid model objects only
  valid_models <- models[sapply(models, function(x) {
    !is.null(x) &&
      (inherits(x, "merMod") || inherits(x, "glm") || inherits(x, "lm"))
  })]

  if (length(valid_models) == 0) {
    cli::cli_alert_warning("No valid models found for comparison")
    return(tibble::tibble())
  }

  comparison <- purrr::map_dfr(
    names(valid_models),
    function(name) {
      model <- valid_models[[name]]

      tryCatch(
        {
          aic_val <- AIC(model)
          bic_val <- BIC(model)
          loglik_val <- as.numeric(logLik(model))
          df_val <- attr(logLik(model), "df")

          tibble::tibble(
            model = name,
            AIC = aic_val,
            BIC = bic_val,
            logLik = loglik_val,
            df = df_val
          )
        },
        error = function(e) {
          cli::cli_alert_warning(
            "Failed to extract fit statistics for model {name}: {e$message}"
          )
          tibble::tibble(
            model = name,
            AIC = NA_real_,
            BIC = NA_real_,
            logLik = NA_real_,
            df = NA_integer_
          )
        }
      )
    }
  )

  # Only calculate comparison statistics if we have valid AIC values
  if (nrow(comparison) > 0 && any(!is.na(comparison$AIC))) {
    comparison <- comparison |>
      dplyr::filter(!is.na(AIC)) |>
      dplyr::arrange(AIC) |>
      dplyr::mutate(
        delta_AIC = AIC - min(AIC, na.rm = TRUE),
        weight = exp(-0.5 * delta_AIC) /
          sum(exp(-0.5 * delta_AIC), na.rm = TRUE)
      )
  }

  return(comparison)
}


# ==============================================================================
# Species-level GLMM (prepared dataset) with taxonomic group
# ==============================================================================

#' Perform GLMM analysis on a prepared per-sample dataset
#'
#' Expects one row per observation with columns: response (0/1 for binomial),
#' total_samples (typically 1), model, task_type, species_id, and optionally
#' taxonomic_group. Fits binomial GLMM with species random effects and optional
#' observation-level random effects for overdispersion.
#'
#' @param analysis_data Prepared dataset (one row per observation)
#' @param response_var Name of response column (default: "response")
#' @param alpha Significance level (default: 0.05)
#' @param include_obs_random Whether to include observation-level random effect
#' @param pairwise_adjust Adjustment for pairwise comparisons ("holm", "tukey", etc.)
#'
#' @return List containing fitted models, comparisons, fixed effects, posthoc,
#' diagnostics, estimates, and metadata
perform_glmm_analysis_prepared <- function(
  analysis_data,
  response_var = "response",
  alpha = 0.05,
  include_obs_random = TRUE,
  pairwise_adjust = "holm"
) {
  cli::cli_h1("GLMM Analysis (Species-level, prepared data)")
  cli::cli_alert_info("Response variable: {response_var}")
  cli::cli_alert_info("Pairwise adjust: {pairwise_adjust}")

  required_packages <- c("lme4", "car", "emmeans")
  missing_packages <- required_packages[
    !sapply(required_packages, requireNamespace, quietly = TRUE)
  ]
  if (length(missing_packages) > 0) {
    cli::cli_alert_danger(
      "Missing required packages: {paste(missing_packages, collapse = ', ')}"
    )
    return(NULL)
  }

  if (nrow(analysis_data) == 0) {
    cli::cli_alert_warning("No data supplied for GLMM analysis")
    return(NULL)
  }

  # Ensure required columns exist
  must_have <- c(response_var, "model", "task_type", "species_id")
  missing_cols <- must_have[!must_have %in% colnames(analysis_data)]
  if (length(missing_cols) > 0) {
    cli::cli_alert_danger(
      "Missing required columns: {paste(missing_cols, collapse = ', ')}"
    )
    return(NULL)
  }

  data <- analysis_data |>
    dplyr::mutate(
      response = .data[[response_var]],
      total_samples = dplyr::if_else(
        !is.na(.data[["total_samples"]]),
        .data[["total_samples"]],
        1L
      ),
      model = factor(model),
      task_type = factor(task_type),
      species_id = factor(species_id),
      taxonomic_group = if ("taxonomic_group" %in% colnames(analysis_data)) {
        factor(taxonomic_group)
      } else {
        NULL
      },
      obs_id = dplyr::row_number()
    )

  # Validate response
  if (any(is.na(data$response))) {
    data <- dplyr::filter(data, !is.na(response))
    cli::cli_alert_info(
      "Removed rows with NA response; remaining: {nrow(data)}"
    )
  }

  # Construct cbind response for binomial
  data <- data |>
    dplyr::mutate(
      successes = as.integer(round(response * total_samples)),
      failures = as.integer(total_samples - successes),
      cbind_response = cbind(successes, failures)
    )

  # Build fixed and random parts
  fixed_terms <- c("model", "task_type")
  if (
    "taxonomic_group" %in% colnames(data) && !all(is.na(data$taxonomic_group))
  ) {
    fixed_terms <- c(fixed_terms, "taxonomic_group")
  }
  fixed_formula <- paste(fixed_terms, collapse = " + ")

  random_terms <- c("(1|species_id)")
  if (include_obs_random) {
    random_terms <- c(random_terms, "(1|obs_id)")
  }
  random_formula <- paste(random_terms, collapse = " + ")

  models <- list()

  # Null model with random effects only
  tryCatch(
    {
      cli::cli_alert_info("Fitting null model (random effects only)...")
      rand_only <- paste(
        "(1|species_id)",
        if (include_obs_random) "+ (1|obs_id)" else ""
      )
      null_formula_str <- paste("cbind_response ~ 1 +", rand_only)
      models$null_model <- lme4::glmer(
        as.formula(null_formula_str),
        data = data,
        family = binomial,
        control = lme4::glmerControl(optimizer = "bobyqa", calc.derivs = FALSE)
      )
    },
    error = function(e) {
      cli::cli_alert_warning("Null model failed: {e$message}")
    }
  )

  # Main effects model
  tryCatch(
    {
      cli::cli_alert_info("Fitting main effects model...")
      formula_str <- paste(
        "cbind_response ~",
        fixed_formula,
        "+",
        random_formula
      )
      models$main_model <- lme4::glmer(
        as.formula(formula_str),
        data = data,
        family = binomial,
        control = lme4::glmerControl(optimizer = "bobyqa", calc.derivs = FALSE)
      )
      cli::cli_alert_success("Main effects model fitted successfully")
    },
    error = function(e) {
      cli::cli_alert_warning("Main effects model failed: {e$message}")
    }
  )

  # Full model with model*task_type interaction (taxonomic_group additive)
  tryCatch(
    {
      cli::cli_alert_info(
        "Fitting full model with interaction (model*task_type)..."
      )
      fixed_int <- paste(
        "model * task_type",
        if ("taxonomic_group" %in% fixed_terms) "+ taxonomic_group" else ""
      )
      formula_str <- paste("cbind_response ~", fixed_int, "+", random_formula)
      models$full_model <- lme4::glmer(
        as.formula(formula_str),
        data = data,
        family = binomial,
        control = lme4::glmerControl(optimizer = "bobyqa", calc.derivs = FALSE)
      )
      cli::cli_alert_success("Full model fitted successfully")
    },
    error = function(e) {
      cli::cli_alert_warning("Full model failed: {e$message}")
    }
  )

  # Model comparison
  comparison <- compare_glmm_models(models)

  # Fixed effects (from best available model)
  best_model <- if (!is.null(models$full_model)) {
    models$full_model
  } else {
    models$main_model
  }
  fixed_effects <- if (!is.null(best_model)) {
    analyze_fixed_effects(best_model, alpha)
  } else {
    NULL
  }

  # Post-hoc comparisons
  posthoc <- list()
  if (!is.null(best_model)) {
    try({
      posthoc$emmeans_model <- emmeans::emmeans(best_model, ~model)
    })
    try({
      posthoc$emmeans_task <- emmeans::emmeans(best_model, ~task_type)
    })
    if (
      "taxonomic_group" %in% colnames(data) && !all(is.na(data$taxonomic_group))
    ) {
      try({
        posthoc$emmeans_group <- emmeans::emmeans(best_model, ~taxonomic_group)
      })
    }

    # Pairwise with specified adjustment
    if (!is.null(posthoc$emmeans_model)) {
      posthoc$pairwise_model <- emmeans::contrast(
        posthoc$emmeans_model,
        method = "pairwise",
        adjust = pairwise_adjust
      )
    }
    if (!is.null(posthoc$emmeans_task)) {
      posthoc$pairwise_task <- emmeans::contrast(
        posthoc$emmeans_task,
        method = "pairwise",
        adjust = pairwise_adjust
      )
    }
    if (!is.null(posthoc$emmeans_group)) {
      posthoc$pairwise_group <- emmeans::contrast(
        posthoc$emmeans_group,
        method = "pairwise",
        adjust = pairwise_adjust
      )
    }

    # Prob scale for interpretation
    if (!is.null(posthoc$emmeans_model)) {
      posthoc$emmeans_model_prob <- emmeans::regrid(
        posthoc$emmeans_model,
        transform = "response"
      )
    }
    if (!is.null(posthoc$emmeans_task)) {
      posthoc$emmeans_task_prob <- emmeans::regrid(
        posthoc$emmeans_task,
        transform = "response"
      )
    }
    if (!is.null(posthoc$emmeans_group)) {
      posthoc$emmeans_group_prob <- emmeans::regrid(
        posthoc$emmeans_group,
        transform = "response"
      )
    }
  }

  # Diagnostics and estimates
  diagnostics <- if (!is.null(best_model)) {
    check_glmm_diagnostics(best_model)
  } else {
    NULL
  }
  estimates <- if (!is.null(best_model)) {
    extract_glmm_estimates(best_model, alpha)
  } else {
    NULL
  }

  list(
    models = models,
    model_comparison = comparison,
    fixed_effects = fixed_effects,
    posthoc = posthoc,
    diagnostics = diagnostics,
    estimates = estimates,
    metadata = list(
      n = nrow(data),
      n_models = length(unique(data$model)),
      n_tasks = length(unique(data$task_type)),
      has_taxonomic_group = "taxonomic_group" %in% colnames(data)
    )
  )
}

#' Analyze fixed effects from GLMM
#'
#' @param model Fitted GLMM model
#' @param alpha Significance level
#'
#' @return Fixed effects analysis
analyze_fixed_effects <- function(model, alpha) {
  results <- list()

  tryCatch(
    {
      # Type II Wald tests
      results$anova <- car::Anova(model, type = "II")

      # Fixed effects summary
      results$summary <- summary(model)

      # Confidence intervals
      results$confint <- confint(model, method = "Wald", level = 1 - alpha)
    },
    error = function(e) {
      cli::cli_alert_warning("Error analyzing fixed effects: {e$message}")
    }
  )

  return(results)
}

#' Perform post-hoc comparisons for GLMM
#'
#' @param model Fitted GLMM model
#' @param alpha Significance level
#'
#' @return Post-hoc comparison results
perform_glmm_posthoc <- function(model, alpha) {
  results <- list()

  tryCatch(
    {
      # Estimated marginal means
      results$emmeans_model <- emmeans::emmeans(model, ~model)
      results$emmeans_task <- emmeans::emmeans(model, ~task_type)
      results$emmeans_interaction <- emmeans::emmeans(
        model,
        ~ model * task_type
      )

      # Pairwise comparisons (use contrast instead of pairs)
      results$pairwise_model <- emmeans::contrast(
        results$emmeans_model,
        method = "pairwise",
        adjust = "tukey"
      )
      results$pairwise_task <- emmeans::contrast(
        results$emmeans_task,
        method = "pairwise",
        adjust = "tukey"
      )

      # Convert to probability scale for interpretation
      results$emmeans_model_prob <- emmeans::regrid(
        results$emmeans_model,
        transform = "response"
      )
      results$emmeans_task_prob <- emmeans::regrid(
        results$emmeans_task,
        transform = "response"
      )
    },
    error = function(e) {
      cli::cli_alert_warning("Error in post-hoc analysis: {e$message}")
    }
  )

  return(results)
}

#' Check GLMM model diagnostics
#'
#' @param model Fitted GLMM model
#'
#' @return Diagnostic results
check_glmm_diagnostics <- function(model) {
  diagnostics <- list()

  tryCatch(
    {
      # Residuals analysis
      diagnostics$residuals <- residuals(model, type = "pearson")
      diagnostics$fitted <- fitted(model)

      # Overdispersion check (for binomial models)
      if (family(model)$family == "binomial") {
        residual_deviance <- sum(residuals(model, type = "deviance")^2)
        residual_df <- df.residual(model)
        diagnostics$overdispersion_ratio <- residual_deviance / residual_df
        diagnostics$overdispersion_test <- residual_deviance / residual_df > 1.5
      }

      # Random effects variance
      if (inherits(model, "merMod")) {
        diagnostics$random_effects <- as.data.frame(lme4::VarCorr(model))
      }

      # Model convergence
      diagnostics$convergence <- if (inherits(model, "merMod")) {
        model@optinfo$conv$opt == 0
      } else {
        model$converged
      }
    },
    error = function(e) {
      cli::cli_alert_warning("Error in diagnostics: {e$message}")
    }
  )

  return(diagnostics)
}

#' Extract GLMM estimates and effect sizes
#'
#' @param model Fitted GLMM model
#' @param alpha Significance level
#'
#' @return Estimates and effect sizes
extract_glmm_estimates <- function(model, alpha) {
  if (is.null(model)) {
    return(NULL)
  }

  estimates <- list()

  tryCatch(
    {
      # Fixed effects coefficients
      if (inherits(model, "merMod")) {
        coef_table <- summary(model)$coefficients
        estimates$coefficients <- as.data.frame(coef_table)
      } else if (inherits(model, c("glm", "lm"))) {
        coef_table <- summary(model)$coefficients
        estimates$coefficients <- as.data.frame(coef_table)
      }

      # Pseudo R-squared (Nakagawa & Schielzeth method for mixed models)
      if (
        requireNamespace("MuMIn", quietly = TRUE) && inherits(model, "merMod")
      ) {
        tryCatch(
          {
            estimates$r_squared <- MuMIn::r.squaredGLMM(model)
          },
          error = function(e) {
            cli::cli_alert_warning("Could not calculate R-squared: {e$message}")
            estimates$r_squared <- NULL
          }
        )
      }

      # Model fit statistics
      estimates$fit_stats <- list(
        AIC = AIC(model),
        BIC = BIC(model),
        logLik = as.numeric(logLik(model))
      )
    },
    error = function(e) {
      cli::cli_alert_warning("Error extracting estimates: {e$message}")
    }
  )

  return(estimates)
}

#' Generate GLMM summary report
#'
#' @param glmm_results Results from perform_glmm_analysis()
#'
#' @return Character string with formatted report
generate_glmm_report <- function(glmm_results) {
  if (is.null(glmm_results)) {
    return("No GLMM results available")
  }

  report <- character()

  # Header
  report <- c(report, "# GLMM Analysis Report for Rate Data")
  report <- c(report, "")

  # Metadata
  meta <- glmm_results$metadata
  report <- c(report, paste("**Response Variable:**", meta$response_variable))
  report <- c(report, paste("**Family:**", meta$family))
  report <- c(report, paste("**Sample Size:**", meta$n_observations))
  report <- c(report, paste("**Number of Models:**", meta$n_models))
  report <- c(report, paste("**Number of Tasks:**", meta$n_tasks))
  report <- c(report, "")

  # Model comparison
  if (
    !is.null(glmm_results$model_comparison) &&
      nrow(glmm_results$model_comparison) > 0
  ) {
    report <- c(report, "## Model Comparison (AIC)")
    best_model <- glmm_results$model_comparison$model[1]
    best_aic <- round(glmm_results$model_comparison$AIC[1], 2)
    report <- c(
      report,
      paste("**Best Model:**", best_model, "(AIC =", best_aic, ")")
    )
    report <- c(report, "")
  }

  # Fixed effects
  if (!is.null(glmm_results$fixed_effects$anova)) {
    report <- c(report, "## Fixed Effects Analysis")
    anova_results <- glmm_results$fixed_effects$anova

    # Extract significant effects
    significant_effects <- names(which(
      anova_results[["Pr(>Chisq)"]] < meta$alpha
    ))
    if (length(significant_effects) > 0) {
      report <- c(
        report,
        paste(
          "**Significant Effects:**",
          paste(significant_effects, collapse = ", ")
        )
      )
    } else {
      report <- c(report, "**No significant effects found**")
    }
    report <- c(report, "")
  }

  # Model diagnostics
  if (!is.null(glmm_results$diagnostics)) {
    report <- c(report, "## Model Diagnostics")

    if (!is.null(glmm_results$diagnostics$convergence)) {
      conv_status <- ifelse(
        glmm_results$diagnostics$convergence,
        "Converged",
        "Did not converge"
      )
      report <- c(report, paste("**Convergence:**", conv_status))
    }

    if (!is.null(glmm_results$diagnostics$overdispersion_ratio)) {
      overdispersion <- round(glmm_results$diagnostics$overdispersion_ratio, 3)
      report <- c(report, paste("**Overdispersion Ratio:**", overdispersion))
    }
    report <- c(report, "")
  }

  return(paste(report, collapse = "\n"))
}

# ==============================================================================
# Additional Effect Size and Robustness Functions
# ==============================================================================

#' Calculate effect sizes for GLMM results (with Cohen's d)
#'
#' @param glmm_results Results from perform_glmm_analysis
#' @param alpha Significance level
#' @param bonferroni_correction Whether to apply Bonferroni correction
#'
#' @return List with effect sizes
calculate_glmm_effect_sizes <- function(
  glmm_results,
  alpha = 0.05,
  bonferroni_correction = TRUE
) {
  if (is.null(glmm_results) || is.null(glmm_results$posthoc)) {
    return(NULL)
  }

  effect_sizes <- list()

  # Apply Bonferroni correction if requested
  n_comparisons <- 0
  if (!is.null(glmm_results$posthoc$pairwise_model)) {
    n_comparisons <- nrow(summary(glmm_results$posthoc$pairwise_model))
  }

  adjusted_alpha <- if (bonferroni_correction && n_comparisons > 0) {
    alpha / n_comparisons
  } else {
    alpha
  }

  if (bonferroni_correction && n_comparisons > 0) {
    cli::cli_alert_info(
      "Bonferroni correction applied: α = {round(alpha, 4)} / {n_comparisons} = {round(adjusted_alpha, 4)}"
    )
  }

  tryCatch(
    {
      # Extract marginal means on probability scale
      if (!is.null(glmm_results$posthoc$emmeans_model_prob)) {
        model_means <- summary(glmm_results$posthoc$emmeans_model_prob)

        if (nrow(model_means) >= 2) {
          # Calculate risk differences (RD)
          probs <- model_means$prob
          names(probs) <- model_means$model

          # Also extract SEs for Cohen's d calculation
          se_probs <- model_means$SE
          names(se_probs) <- model_means$model

          # Pairwise risk differences and Cohen's d
          rds <- list()
          for (i in 1:(length(probs) - 1)) {
            for (j in (i + 1):length(probs)) {
              model_i <- names(probs)[i]
              model_j <- names(probs)[j]
              rd <- probs[j] - probs[i]

              # Cohen's d calculation (standardized mean difference)
              pooled_sd <- sqrt((se_probs[i]^2 + se_probs[j]^2) / 2)
              cohens_d <- if (pooled_sd > 0) rd / pooled_sd else NA_real_

              # Number Needed to Treat equivalent
              nnt <- if (abs(rd) > 0.001) 1 / abs(rd) else Inf

              rds[[paste(model_j, "vs", model_i)]] <- list(
                risk_difference = rd,
                cohens_d = cohens_d,
                cohens_d_interpretation = interpret_cohens_d(cohens_d),
                nnt_equivalent = nnt,
                interpretation = interpret_effect_size(rd, "risk_difference"),
                adjusted_alpha = adjusted_alpha
              )
            }
          }
          effect_sizes$risk_differences <- rds
        }
      }

      # Extract odds ratios from contrasts if available (with Bonferroni adjustment)
      if (!is.null(glmm_results$posthoc$pairwise_model)) {
        contrasts <- summary(glmm_results$posthoc$pairwise_model)

        if (nrow(contrasts) > 0 && "estimate" %in% colnames(contrasts)) {
          effect_sizes$odds_ratios <- contrasts |>
            dplyr::mutate(
              odds_ratio = exp(estimate),
              or_lower = exp(estimate - qnorm(1 - adjusted_alpha / 2) * SE),
              or_upper = exp(estimate + qnorm(1 - adjusted_alpha / 2) * SE),
              p_value_adjusted = p.value * n_comparisons,
              significant = p_value_adjusted < alpha,
              interpretation = interpret_effect_size(odds_ratio, "odds_ratio")
            ) |>
            dplyr::select(
              contrast,
              odds_ratio,
              or_lower,
              or_upper,
              p.value,
              p_value_adjusted,
              significant,
              interpretation
            )
        }
      }

      # Add comparison metadata
      effect_sizes$metadata <- list(
        n_comparisons = n_comparisons,
        alpha_original = alpha,
        alpha_adjusted = adjusted_alpha,
        bonferroni_applied = bonferroni_correction
      )
    },
    error = function(e) {
      cli::cli_alert_warning("Error calculating effect sizes: {e$message}")
    }
  )

  return(effect_sizes)
}

#' Calculate Cohen's d effect size for pairwise comparisons
#'
#' @param data Analysis data with model and response information
#' @param response_var Response variable name
#'
#' @return Data frame with Cohen's d values for all pairwise comparisons
calculate_cohens_d <- function(data, response_var = "accuracy_rate") {
  if (!response_var %in% colnames(data)) {
    cli::cli_alert_warning("Response variable {response_var} not found")
    return(NULL)
  }

  # Group by model and calculate means and SDs
  model_stats <- data |>
    dplyr::group_by(model) |>
    dplyr::summarise(
      n = dplyr::n(),
      mean = mean(.data[[response_var]], na.rm = TRUE),
      sd = sd(.data[[response_var]], na.rm = TRUE),
      .groups = "drop"
    )

  models <- unique(model_stats$model)

  if (length(models) < 2) {
    cli::cli_alert_warning("Need at least 2 models for pairwise comparisons")
    return(NULL)
  }

  # Calculate pairwise Cohen's d
  results <- list()

  for (i in 1:(length(models) - 1)) {
    for (j in (i + 1):length(models)) {
      model_i <- models[i]
      model_j <- models[j]

      stats_i <- model_stats[model_stats$model == model_i, ]
      stats_j <- model_stats[model_stats$model == model_j, ]

      # Cohen's d calculation
      mean_diff <- stats_j$mean - stats_i$mean

      # Pooled standard deviation
      pooled_sd <- sqrt(
        ((stats_i$n - 1) * stats_i$sd^2 + (stats_j$n - 1) * stats_j$sd^2) /
          (stats_i$n + stats_j$n - 2)
      )

      cohens_d <- if (pooled_sd > 0) mean_diff / pooled_sd else NA_real_

      # Hedge's g correction for small samples
      df <- stats_i$n + stats_j$n - 2
      correction_factor <- 1 - (3 / (4 * df - 1))
      hedges_g <- cohens_d * correction_factor

      results[[paste(model_j, "vs", model_i)]] <- tibble::tibble(
        comparison = paste(model_j, "vs", model_i),
        mean_diff = mean_diff,
        pooled_sd = pooled_sd,
        cohens_d = cohens_d,
        hedges_g = hedges_g,
        interpretation = interpret_cohens_d(cohens_d),
        n1 = stats_i$n,
        n2 = stats_j$n
      )
    }
  }

  dplyr::bind_rows(results)
}

#' Interpret Cohen's d effect size
#'
#' @param d Cohen's d value
#'
#' @return Character interpretation
interpret_cohens_d <- function(d) {
  if (is.na(d) || is.infinite(d)) {
    return("Cannot interpret")
  }

  abs_d <- abs(d)
  if (abs_d < 0.2) {
    return("Negligible")
  }
  if (abs_d < 0.5) {
    return("Small")
  }
  if (abs_d < 0.8) {
    return("Medium")
  }
  if (abs_d < 1.2) {
    return("Large")
  }
  return("Very large")
}

#' Perform multiple comparison corrections
#'
#' @param p_values Vector of p-values
#' @param method Correction method ("bonferroni", "holm", "fdr", "none")
#' @param alpha Significance level
#'
#' @return Data frame with original and adjusted p-values
apply_multiple_comparison_correction <- function(
  p_values,
  method = "bonferroni",
  alpha = 0.05
) {
  valid_methods <- c("bonferroni", "holm", "fdr", "none")
  method <- match.arg(method, valid_methods)

  n <- length(p_values)

  if (n == 0) {
    return(tibble::tibble())
  }

  adjusted_p <- switch(
    method,
    bonferroni = pmin(p_values * n, 1),
    holm = p.adjust(p_values, method = "holm"),
    fdr = p.adjust(p_values, method = "fdr"),
    none = p_values
  )

  tibble::tibble(
    original_p = p_values,
    adjusted_p = adjusted_p,
    significant_original = p_values < alpha,
    significant_adjusted = adjusted_p < alpha,
    method = method,
    n_comparisons = n,
    alpha_original = alpha,
    alpha_bonferroni = alpha / n
  )
}

#' Interpret effect size magnitude
#'
#' @param effect_size Numeric effect size value
#' @param type Type of effect size ("risk_difference", "odds_ratio", "cohens_d")
#'
#' @return Character description
interpret_effect_size <- function(effect_size, type) {
  if (is.na(effect_size) || is.infinite(effect_size)) {
    return("Cannot interpret")
  }

  if (type == "risk_difference") {
    abs_rd <- abs(effect_size)
    if (abs_rd < 0.01) {
      return("Trivial")
    }
    if (abs_rd < 0.05) {
      return("Small")
    }
    if (abs_rd < 0.10) {
      return("Medium")
    }
    if (abs_rd < 0.20) {
      return("Large")
    }
    return("Very large")
  }

  if (type == "odds_ratio") {
    if (effect_size == 1) {
      return("No effect")
    }
    log_or <- abs(log(effect_size))
    if (log_or < 0.2) {
      return("Small")
    }
    if (log_or < 0.5) {
      return("Medium")
    }
    if (log_or < 0.8) {
      return("Large")
    }
    return("Very large")
  }

  return("Unknown type")
}

#' Perform Fisher's exact test for small cell counts
#'
#' @param data Analysis data with model and response information
#' @param min_cell_count Minimum cell count threshold (default: 5)
#'
#' @return List with Fisher's exact test results
perform_fishers_exact_tests <- function(data, min_cell_count = 5) {
  if (!"model" %in% colnames(data) || !"successes" %in% colnames(data)) {
    cli::cli_alert_warning("Required columns not found for Fisher's exact test")
    return(NULL)
  }

  results <- list()

  tryCatch(
    {
      # Create contingency table
      contingency <- data |>
        dplyr::group_by(model) |>
        dplyr::summarise(
          successes = sum(successes, na.rm = TRUE),
          failures = sum(failures, na.rm = TRUE),
          total = successes + failures,
          .groups = "drop"
        )

      # Check if any cell counts are small
      min_count <- min(c(contingency$successes, contingency$failures))

      if (min_count < min_cell_count) {
        cli::cli_alert_info(
          "Small cell counts detected (min = {min_count}), performing Fisher's exact test"
        )

        # Pairwise Fisher's exact tests
        models <- unique(data$model)
        if (length(models) >= 2) {
          pairwise_tests <- list()

          for (i in 1:(length(models) - 1)) {
            for (j in (i + 1):length(models)) {
              model_i <- models[i]
              model_j <- models[j]

              # Extract data for these two models
              data_i <- contingency[contingency$model == model_i, ]
              data_j <- contingency[contingency$model == model_j, ]

              # Create 2x2 contingency table
              cont_table <- matrix(
                c(
                  data_i$successes,
                  data_i$failures,
                  data_j$successes,
                  data_j$failures
                ),
                nrow = 2,
                byrow = TRUE,
                dimnames = list(c(model_i, model_j), c("Success", "Failure"))
              )

              # Perform Fisher's exact test
              fisher_result <- fisher.test(cont_table)

              pairwise_tests[[paste(model_i, "vs", model_j)]] <- list(
                contingency_table = cont_table,
                p_value = fisher_result$p.value,
                odds_ratio = as.numeric(fisher_result$estimate),
                conf_interval = as.numeric(fisher_result$conf.int),
                significant = fisher_result$p.value < 0.05
              )
            }
          }

          results$pairwise_tests <- pairwise_tests
          results$method_used <- "Fisher's exact test"
          results$reason <- paste(
            "Minimum cell count was",
            min_count,
            "< threshold",
            min_cell_count
          )
        }
      } else {
        cli::cli_alert_info(
          "All cell counts sufficient (min = {min_count}), Fisher's exact test not needed"
        )
        results$method_used <- "Chi-square appropriate"
        results$reason <- paste(
          "Minimum cell count was",
          min_count,
          ">= threshold",
          min_cell_count
        )
      }
    },
    error = function(e) {
      cli::cli_alert_warning("Error in Fisher's exact test: {e$message}")
    }
  )

  return(results)
}

#' Check if Firth's penalized likelihood is needed
#'
#' @param data Analysis data
#' @param threshold Threshold for extreme rates (default: 0.05)
#'
#' @return List with recommendation and diagnostics
check_firth_requirement <- function(data, threshold = 0.05) {
  if (!"response" %in% colnames(data)) {
    return(list(use_firth = FALSE, reason = "No response variable found"))
  }

  overall_rate <- mean(data$response, na.rm = TRUE)

  # Check by group if grouping variables available
  group_rates <- list()
  if ("model" %in% colnames(data)) {
    group_rates$by_model <- data |>
      dplyr::group_by(model) |>
      dplyr::summarise(rate = mean(response, na.rm = TRUE), .groups = "drop")
  }

  if ("task_type" %in% colnames(data)) {
    group_rates$by_task <- data |>
      dplyr::group_by(task_type) |>
      dplyr::summarise(rate = mean(response, na.rm = TRUE), .groups = "drop")
  }

  # Check for extreme rates
  extreme_overall <- overall_rate < threshold | overall_rate > (1 - threshold)
  extreme_groups <- FALSE

  if (length(group_rates) > 0) {
    all_group_rates <- c(
      if (!is.null(group_rates$by_model)) group_rates$by_model$rate else NULL,
      if (!is.null(group_rates$by_task)) group_rates$by_task$rate else NULL
    )
    extreme_groups <- any(
      all_group_rates < threshold | all_group_rates > (1 - threshold)
    )
  }

  use_firth <- extreme_overall | extreme_groups

  reason <- if (extreme_overall) {
    paste0("Overall rate = ", round(overall_rate * 100, 1), "% is extreme")
  } else if (extreme_groups) {
    "Some group rates are extreme"
  } else {
    "No extreme rates detected"
  }

  return(list(
    use_firth = use_firth,
    overall_rate = overall_rate,
    group_rates = group_rates,
    reason = reason,
    threshold = threshold
  ))
}

# ==============================================================================
# Legacy ANOVA Functions (kept for compatibility)
# ==============================================================================

#' Perform ANOVA analysis across models and tasks (DEPRECATED - use GLMM instead)
#'
#' @param combined_metrics Combined metrics tibble
#' @param response_var Character string specifying response variable (default: "accuracy_rate")
#' @param alpha Significance level for tests (default: 0.05)
#'
#' @return List containing ANOVA results and post-hoc tests
perform_anova_analysis <- function(
  combined_metrics,
  response_var = "accuracy_rate",
  alpha = 0.05
) {
  cli::cli_h1("ANOVA Analysis")
  cli::cli_alert_info("Response variable: {response_var}")
  cli::cli_alert_info("Significance level: {alpha}")

  # Extract model information from task_name
  analysis_data <- combined_metrics |>
    dplyr::mutate(
      model = tryCatch(
        {
          stringr::str_match(task_name, "provider=(.+)$")[, 2]
        },
        error = function(e) NA_character_
      ),
      response = .data[[response_var]]
    ) |>
    dplyr::filter(!is.na(response), !is.na(model), !is.na(task_type))

  if (nrow(analysis_data) == 0) {
    cli::cli_alert_warning("No valid data for ANOVA analysis")
    return(NULL)
  }

  results <- list()

  # 1. Model comparison across all tasks
  if (length(unique(analysis_data$model)) > 1) {
    cli::cli_h2("Model Comparison (across all tasks)")

    model_aov <- aov(response ~ model, data = analysis_data)
    results$model_anova <- summary(model_aov)

    # Post-hoc test if significant
    if (summary(model_aov)[[1]][["Pr(>F)"]][1] < alpha) {
      results$model_posthoc <- TukeyHSD(model_aov, conf.level = 1 - alpha)
      cli::cli_alert_success(
        "Significant model differences found (p < {alpha})"
      )
    } else {
      cli::cli_alert_info("No significant model differences found")
    }

    # Effect size (eta-squared)
    results$model_effect_size <- calculate_eta_squared(model_aov)
  }

  # 2. Task comparison across all models
  if (length(unique(analysis_data$task_type)) > 1) {
    cli::cli_h2("Task Comparison (across all models)")

    task_aov <- aov(response ~ task_type, data = analysis_data)
    results$task_anova <- summary(task_aov)

    # Post-hoc test if significant
    if (summary(task_aov)[[1]][["Pr(>F)"]][1] < alpha) {
      results$task_posthoc <- TukeyHSD(task_aov, conf.level = 1 - alpha)
      cli::cli_alert_success("Significant task differences found (p < {alpha})")
    } else {
      cli::cli_alert_info("No significant task differences found")
    }

    # Effect size
    results$task_effect_size <- calculate_eta_squared(task_aov)
  }

  # 3. Two-way ANOVA (Model × Task interaction)
  if (
    length(unique(analysis_data$model)) > 1 &&
      length(unique(analysis_data$task_type)) > 1
  ) {
    cli::cli_h2("Two-way ANOVA (Model × Task)")

    interaction_aov <- aov(response ~ model * task_type, data = analysis_data)
    results$interaction_anova <- summary(interaction_aov)

    # Check for significant interaction
    anova_summary <- summary(interaction_aov)[[1]]
    interaction_p <- anova_summary[["Pr(>F)"]][3] # Third row is interaction

    if (!is.na(interaction_p) && interaction_p < alpha) {
      cli::cli_alert_success(
        "Significant Model × Task interaction found (p < {alpha})"
      )
      results$interaction_posthoc <- TukeyHSD(
        interaction_aov,
        conf.level = 1 - alpha
      )
    } else {
      cli::cli_alert_info("No significant Model × Task interaction")
    }

    # Effect sizes for all terms
    results$interaction_effect_sizes <- calculate_eta_squared(interaction_aov)
  }

  # 4. Assumption checks
  cli::cli_h2("Assumption Checks")
  results$assumptions <- check_anova_assumptions(analysis_data, response_var)

  # 5. Descriptive statistics
  results$descriptives <- analysis_data |>
    dplyr::group_by(model, task_type) |>
    dplyr::summarise(
      n = dplyr::n(),
      mean = mean(response, na.rm = TRUE),
      sd = sd(response, na.rm = TRUE),
      se = sd / sqrt(n),
      ci_lower = mean - qt(1 - alpha / 2, n - 1) * se,
      ci_upper = mean + qt(1 - alpha / 2, n - 1) * se,
      .groups = "drop"
    )

  # Store analysis metadata
  results$metadata <- list(
    response_variable = response_var,
    alpha = alpha,
    n_observations = nrow(analysis_data),
    n_models = length(unique(analysis_data$model)),
    n_tasks = length(unique(analysis_data$task_type)),
    models = unique(analysis_data$model),
    tasks = unique(analysis_data$task_type)
  )

  return(results)
}

#' Calculate eta-squared (effect size) for ANOVA
#'
#' @param aov_model An aov model object
#'
#' @return Numeric vector of eta-squared values
calculate_eta_squared <- function(aov_model) {
  anova_summary <- summary(aov_model)[[1]]
  ss_total <- sum(anova_summary[["Sum Sq"]])
  eta_squared <- anova_summary[["Sum Sq"]] / ss_total
  names(eta_squared) <- rownames(anova_summary)
  return(eta_squared[-length(eta_squared)]) # Remove residuals
}

#' Check ANOVA assumptions
#'
#' @param data Data frame with analysis data
#' @param response_var Character string specifying response variable
#'
#' @return List with assumption test results
check_anova_assumptions <- function(data, response_var) {
  assumptions <- list()

  # 1. Normality of residuals (Shapiro-Wilk test)
  if (length(unique(data$model)) > 1) {
    model_aov <- aov(data[[response_var]] ~ model, data = data)
    residuals <- residuals(model_aov)

    if (length(residuals) <= 5000) {
      # Shapiro-Wilk limit
      assumptions$normality <- shapiro.test(residuals)
      assumptions$normality_interpretation <- ifelse(
        assumptions$normality$p.value > 0.05,
        "Residuals appear normally distributed",
        "Residuals may not be normally distributed"
      )
    } else {
      cli::cli_alert_warning("Sample too large for Shapiro-Wilk test")
      assumptions$normality_interpretation <- "Sample too large for normality test"
    }
  }

  # 2. Homogeneity of variance (Levene's test)
  if (requireNamespace("car", quietly = TRUE)) {
    assumptions$homogeneity <- car::leveneTest(
      data[[response_var]] ~ model,
      data = data
    )
    assumptions$homogeneity_interpretation <- ifelse(
      assumptions$homogeneity$`Pr(>F)`[1] > 0.05,
      "Variances appear homogeneous",
      "Variances may not be homogeneous"
    )
  } else {
    cli::cli_alert_warning("Package 'car' not available for Levene's test")
  }

  # 3. Independence assumption (conceptual check)
  assumptions$independence <- "Evaluate based on experimental design"

  return(assumptions)
}

#' Generate ANOVA summary report
#'
#' @param anova_results Results from perform_anova_analysis()
#'
#' @return Character string with formatted report
generate_anova_report <- function(anova_results) {
  if (is.null(anova_results)) {
    return("No ANOVA results available")
  }

  report <- character()

  # Header
  report <- c(report, "# ANOVA Analysis Report")
  report <- c(report, "")

  # Metadata
  meta <- anova_results$metadata
  report <- c(report, paste("**Response Variable:** ", meta$response_variable))
  report <- c(report, paste("**Significance Level:** ", meta$alpha))
  report <- c(report, paste("**Sample Size:** ", meta$n_observations))
  report <- c(report, paste("**Number of Models:** ", meta$n_models))
  report <- c(report, paste("**Number of Tasks:** ", meta$n_tasks))
  report <- c(report, "")

  # Model comparison
  if (!is.null(anova_results$model_anova)) {
    report <- c(report, "## Model Comparison")
    model_f <- anova_results$model_anova[[1]][1, "F value"]
    model_p <- anova_results$model_anova[[1]][1, "Pr(>F)"]

    report <- c(report, paste("F-statistic:", round(model_f, 3)))
    report <- c(report, paste("p-value:", format.pval(model_p)))

    if (!is.null(anova_results$model_effect_size)) {
      eta_sq <- anova_results$model_effect_size[1]
      report <- c(report, paste("Effect size (η²):", round(eta_sq, 3)))
    }
    report <- c(report, "")
  }

  # Task comparison
  if (!is.null(anova_results$task_anova)) {
    report <- c(report, "## Task Comparison")
    task_f <- anova_results$task_anova[[1]][1, "F value"]
    task_p <- anova_results$task_anova[[1]][1, "Pr(>F)"]

    report <- c(report, paste("F-statistic:", round(task_f, 3)))
    report <- c(report, paste("p-value:", format.pval(task_p)))

    if (!is.null(anova_results$task_effect_size)) {
      eta_sq <- anova_results$task_effect_size[1]
      report <- c(report, paste("Effect size (η²):", round(eta_sq, 3)))
    }
    report <- c(report, "")
  }

  # Interaction effects
  if (!is.null(anova_results$interaction_anova)) {
    report <- c(report, "## Model × Task Interaction")
    interaction_row <- 3 # Usually third row in two-way ANOVA
    if (nrow(anova_results$interaction_anova[[1]]) >= interaction_row) {
      int_f <- anova_results$interaction_anova[[1]][interaction_row, "F value"]
      int_p <- anova_results$interaction_anova[[1]][interaction_row, "Pr(>F)"]

      report <- c(report, paste("F-statistic:", round(int_f, 3)))
      report <- c(report, paste("p-value:", format.pval(int_p)))
    }
    report <- c(report, "")
  }

  # Assumptions
  if (!is.null(anova_results$assumptions)) {
    report <- c(report, "## Assumption Checks")
    if (!is.null(anova_results$assumptions$normality_interpretation)) {
      report <- c(
        report,
        paste(
          "**Normality:**",
          anova_results$assumptions$normality_interpretation
        )
      )
    }
    if (!is.null(anova_results$assumptions$homogeneity_interpretation)) {
      report <- c(
        report,
        paste(
          "**Homogeneity:**",
          anova_results$assumptions$homogeneity_interpretation
        )
      )
    }
    report <- c(
      report,
      paste("**Independence:**", anova_results$assumptions$independence)
    )
    report <- c(report, "")
  }

  return(paste(report, collapse = "\n"))
}

# ==============================================================================
# Performance Diagnostics
# ==============================================================================

#' Generate performance diagnostics
#'
#' @param combined_metrics Combined metrics tibble
#' @param detailed_results Detailed results list
#'
#' @return List containing diagnostic information
generate_diagnostics <- function(combined_metrics, detailed_results) {
  diagnostics <- list()

  # Overall performance summary
  diagnostics$overall_summary <- combined_metrics |>
    dplyr::summarise(
      total_evaluations = n(),
      total_samples = sum(total_samples, na.rm = TRUE),
      mean_accuracy = mean(accuracy_rate, na.rm = TRUE),
      sd_accuracy = sd(accuracy_rate, na.rm = TRUE),
      min_accuracy = min(accuracy_rate, na.rm = TRUE),
      max_accuracy = max(accuracy_rate, na.rm = TRUE)
    )

  # Task-specific performance
  diagnostics$task_performance <- combined_metrics |>
    dplyr::group_by(task_type) |>
    dplyr::summarise(
      n_evaluations = dplyr::n(),
      total_samples = sum(total_samples, na.rm = TRUE),
      mean_accuracy = mean(accuracy_rate, na.rm = TRUE),
      sd_accuracy = sd(accuracy_rate, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::arrange(desc(mean_accuracy))

  # Model comparison (if multiple models)
  {
    # Extract provider/model id from task_name robustly
    with_models <- combined_metrics |>
      dplyr::mutate(
        model = tryCatch(
          {
            stringr::str_match(task_name, "provider=(.+)$")[, 2]
          },
          error = function(e) NA_character_
        )
      )
    n_models <- with_models |>
      dplyr::pull(model) |>
      unique() |>
      length()
    if (n_models > 1) {
      diagnostics$model_comparison <- with_models |>
        dplyr::group_by(model, task_type) |>
        dplyr::summarise(
          mean_accuracy = mean(accuracy_rate, na.rm = TRUE),
          .groups = "drop"
        ) |>
        tidyr::pivot_wider(names_from = task_type, values_from = mean_accuracy)
    }
  }

  # Error patterns
  diagnostics$error_patterns <- identify_error_patterns(detailed_results)

  return(diagnostics)
}

#' Identify common error patterns
identify_error_patterns <- function(detailed_results) {
  patterns <- list()

  # Analyze each task type for patterns
  for (task_name in names(detailed_results)) {
    data <- detailed_results[[task_name]]

    if (grepl("category", task_name, ignore.case = TRUE)) {
      # Category confusion patterns
      patterns[[task_name]] <- data |>
        dplyr::filter(!exact_match) |>
        dplyr::count(target, model_answer) |>
        dplyr::arrange(dplyr::desc(n)) |>
        head(10)
    } else if (grepl("threat", task_name, ignore.case = TRUE)) {
      # Common hallucinations (use extracted extra_threats)
      all_hallucinations <- unlist(data$extra_threats)
      if (length(all_hallucinations) > 0) {
        patterns[[task_name]] <- table(all_hallucinations) |>
          sort(decreasing = TRUE) |>
          head(10)
      }
    }
  }

  return(patterns)
}

prep_extract_task_metrics <- function(inspect_results, task) {
  task <-
    rlang::arg_match(task, c("taxon", "category", "location", "threat"))

  task <-
    switch(
      task,
      "taxon" = "taxon-.+-question",
      "category" = "redlist-category-question",
      "location" = "geo-distribution-question",
      "threat" = "redlist-threat-factors-with-categories"
    )

  inspect_results |>
    purrr::list_rbind(names_to = "task") |>
    dplyr::filter(stringr::str_detect(task, {{ task }})) |>
    dplyr::mutate(
      model = tryCatch(
        {
          stringr::str_match(task, "provider=(.+)$")[, 2]
        },
        error = function(e) NA_character_
      )
    )
}

combined_task_results <- function(metrics, task) {
  metrics$results[grepl(
    {{ task }},
    names(metrics$results),
    ignore.case = TRUE
  )] |>
    purrr::flatten() |>
    purrr::list_rbind(names_to = "model") |>
    dplyr::mutate(
      model = tryCatch(
        {
          stringr::str_match(task_name, "provider=(.+)$")[, 2]
        },
        error = function(e) NA_character_
      )
    ) |>
    dplyr::relocate(model, .before = 1)
}
