choice_random_taxonomy <- function(taxonomy, df_taxon, size = 4) {
  df_taxon |>
    dplyr::filter(!taxonomy %in% {{ taxonomy }}) |>
    dplyr::sample_n(size = size) |> 
    dplyr::rename(choice = taxonomy)
}

make_question_taxon <- function(df, assessment_id) {
  d1 <-
    df |>
    dplyr::filter(assessment_id == {{ assessment_id }})
  d2 <-
      df |>
      dplyr::filter(assessment_id == {{ assessment_id }}) 

  if (sum(colnames(d1) %in% "taxonomy") == 1L) {
    d1 <-
      d1 |>
      dplyr::select(!taxonomy) |> 
      dplyr::distinct(choice, .keep_all = TRUE)
    d2 <- 
      d2 |>
      pointblank::row_count_match(4L) |>
      dplyr::select(!choice) |>
      dplyr::rename(choice = taxonomy) |> 
      dplyr::select(!distance)
  } else {
    d1 <- 
      d1 |> 
      dplyr::select(!data)
    d2 <- 
      d2 |> 
      dplyr::select(data) |> 
      tidyr::unnest(cols = data)
  }
  d1 <-
    d1 |>
    pointblank::row_count_match(1L) |>
    dplyr::mutate(is_correct = TRUE)

  d <-
    dplyr::bind_rows(d1, d2) |>
    tidyr::fill(assessment_id, sis_id, scientific_name, year_published, .direction = "down") |> 
    dplyr::mutate(scientific_name = paste0("*", scientific_name, "*")) |> 
    dplyr::sample_frac(size = 1)

  d <-
    d |>
    dplyr::mutate(choice_mark = LETTERS[seq.int(nrow(d))]) |>
    dplyr::mutate(target = dplyr::first(choice_mark[!is.na(is_correct)]))
  d
}
