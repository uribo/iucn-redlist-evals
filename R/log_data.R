# Extract evaluation metadata
extract_eval_metadata <- function(json_data) {
  eval_info <- json_data$eval

  if (identical(unname(json_data$stats$model_usage), list())) {
    model_usage <- tibble::tibble(
      input_tokens = NA,
      output_tokens = NA,
    )
  } else {
    model_usage <- tibble::tibble(
      input_tokens = json_data$stats$model_usage[[1]]$input_tokens,
      output_tokens = json_data$stats$model_usage[[1]]$output_tokens,
    )
  }
  
  tibble::tibble(
    status = json_data$status,
    json_data$results$scores |>
      purrr::map(\(x) x$metrics) |>
      purrr::map_depth(2, "value") |>
      purrr::flatten() |>
      tibble::as_tibble(),
    eval_id = eval_info$eval_id,
    task = eval_info$task,
    task_file = eval_info$task_file,
    model = eval_info$model,
    created = eval_info$created,
    total_samples = json_data$results$total_samples,
    completed_samples = json_data$results$completed_samples
  ) |> 
    dplyr::bind_cols(model_usage) |> 
    dplyr::relocate(input_tokens, output_tokens, .after = total_samples)
}

# Extract sample-level results with token information
extract_sample_results <- function(json_data) {
  if (is.null(json_data$samples)) {
    return(tibble::tibble())
  }  
  purrr::map(json_data$samples, function(sample) {
    scores <- sample$scores
    score_value <- if (!is.null(scores) && length(scores) > 0) {
      scores[[1]]$value
    } else {
      NA
    }
    explanation <- if (!is.null(scores) && length(scores) > 0) {
      scores[[1]]$explanation
    } else {
      NA
    }
    
    # Extract token usage if available
    token_usage <- if (!is.null(sample$output$usage)) {
      list(
        input_tokens = sample$output$usage$input_tokens,
        output_tokens = sample$output$usage$output_tokens,
        total_tokens = sample$output$usage$total_tokens
      )
    } else {
      list(
        input_tokens = NA,
        output_tokens = NA,
        total_tokens = NA
      )
    }
    
    tibble::tibble(
      sample_id = sample$id,
      input = sample$input,
      target = sample$target,
      # Extract model answer from output content and reductions
      model_answer = extract_model_answer(sample, json_data),
      score = score_value,
      explanation = explanation,
      # Token usage
      input_tokens = token_usage$input_tokens,
      output_tokens = token_usage$output_tokens,
      total_tokens = token_usage$total_tokens,
      # Time taken for response
      time = if (!is.null(sample$output$time)) sample$output$time else NA,
      # Additional fields will be task-specific
      choices = list(sample$choices %||% NA),
      metadata = list(sample$metadata %||% NA)
    )
  }) |> 
    purrr::list_rbind()
}

# Helper function to extract model answer from sample output
extract_model_answer <- function(sample, json_data = NULL) {
  # First, try to get answer directly from sample scores (most reliable)
  if (!is.null(sample$scores)) {
    # For category tasks: scores.match.answer
    if (!is.null(sample$scores$match) && !is.null(sample$scores$match$answer)) {
      return(as.character(sample$scores$match$answer))
    }
    
    # For threat tasks: scores.threat_assessment_scorer.answer
    if (!is.null(sample$scores$threat_assessment_scorer) && 
        !is.null(sample$scores$threat_assessment_scorer$answer)) {
      return(as.character(sample$scores$threat_assessment_scorer$answer))
    }
    
    # For other scorers, try to find any scorer with an answer field
    for (scorer_name in names(sample$scores)) {
      scorer <- sample$scores[[scorer_name]]
      if (!is.null(scorer$answer)) {
        return(as.character(scorer$answer))
      }
    }
  }
  
  # Fallback: try to get answer from reductions
  if (!is.null(json_data) && !is.null(json_data$reductions)) {
    reduction_match <- purrr::keep(json_data$reductions[[1]]$samples, 
                                   ~ .x$sample_id == sample$id)
    if (length(reduction_match) > 0 && !is.null(reduction_match[[1]]$answer)) {
      return(as.character(reduction_match[[1]]$answer))
    }
  }
  
  # Final fallback: extract from output content
  if (is.null(sample$output) || is.null(sample$output$choices)) {
    return(NA)
  }
  
  # Extract content - handle different content structures
  content <- sample$output$choices[[1]]$message$content
  
  # If content is a list with text field (common structure)
  if (is.list(content) && length(content) > 0) {
    if (!is.null(content[[1]]$text)) {
      content <- content[[1]]$text
    } else if (is.character(content[[1]])) {
      content <- content[[1]]
    } else {
      content <- as.character(content[[1]])
    }
  }
  
  # Ensure content is character
  if (!is.character(content)) {
    content <- as.character(content)
  }
  
  # For Task 2 (Red List Category), extract IUCN codes directly
  iucn_code <- stringr::str_extract(content, "\\b(EX|EW|CR|EN|VU|NT|LC|DD|NE)\\b")
  if (!is.na(iucn_code)) {
    return(iucn_code)
  }
  
  # Extract answer pattern "ANSWER: [letter]" (for other tasks)
  answer_match <- stringr::str_extract(content, "ANSWER:\\s*([A-Z])", group = 1)
  if (!is.na(answer_match)) {
    return(answer_match)
  }
  
  # If no pattern found, return the content (cleaned)
  return(stringr::str_trim(content))
}

# Visualization functions
plot_accuracy_by_task_model <- function(performance_summary) {
  ggplot2::ggplot(performance_summary, aes(x = model, y = accuracy, fill = task)) +
    ggplot2::geom_bar(stat = "identity", position = "dodge") +
    ggplot2::geom_errorbar(
      aes(ymin = ci_lower, ymax = ci_upper),
      position = position_dodge(0.9),
      width = 0.2
    ) +
    ggplot2::labs(
      title = "Model Accuracy by Task",
      x = "Model",
      y = "Accuracy",
      fill = "Task"
    ) +
    ggplot2::scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
    ggplot2::theme(axis.text.x = element_text(angle = 45, hjust = 1))
}

plot_token_usage <- function(token_usage) {
  if (nrow(token_usage) == 0) {
    cli::cli_alert_warning("No token usage data to plot")
    return(NULL)
  }

  token_usage_long <-
    token_usage |>
    tidyr::pivot_longer(
      cols = c(mean_input_tokens, mean_output_tokens),
      names_to = "token_type",
      values_to = "mean_tokens"
    ) |>
    dplyr::mutate(
      token_type = dplyr::case_when(
        token_type == "mean_input_tokens" ~ "Input",
        token_type == "mean_output_tokens" ~ "Output"
      )
    )

  ggplot2::ggplot(token_usage_long, aes(x = model, y = mean_tokens, fill = token_type)) +
    ggplot2::geom_bar(stat = "identity", position = "stack") +
    ggplot2::facet_wrap(~task, scales = "free_y") +
    ggplot2::labs(
      title = "Average Token Usage by Model and Task",
      x = "Model",
      y = "Average Tokens",
      fill = "Token Type"
    ) +
    ggplot2::theme(axis.text.x = element_text(angle = 45, hjust = 1))
}

# Function to create detailed error analysis
analyze_errors <- function(df_df_parse_eval_results) {
  # Include partial matches and errors
  errors <- df_df_parse_eval_results |>
    dplyr::filter(score != "correct") |>
    dplyr::select(
      task,
      model,
      id,
      input,
      target,
      output,
      score,
      partial_score
    ) |>
    dplyr::arrange(task, model, dplyr::desc(partial_score))

  error_summary <- errors |>
    dplyr::group_by(task, model) |>
    dplyr::summarise(
      n_errors = dplyr::n(),
      n_partial = sum(score == "partial"),
      n_incorrect = sum(score == "incorrect"),
      error_rate = dplyr::n() /
        nrow(df_df_parse_eval_results[
          df_df_parse_eval_results$task == dplyr::first(task) &
            df_df_parse_eval_results$model == dplyr::first(model),
        ]),
      .groups = "drop"
    )

  return(list(
    detailed_errors = errors,
    error_summary = error_summary
  ))
}
