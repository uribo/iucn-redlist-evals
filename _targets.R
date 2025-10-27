library(targets)
library(tarchetypes)
targets::tar_source()
# pak::pak("IUCN-UK/iucnredlist")
# library(iucnredlist)
api <-
  iucnredlist::init_api(Sys.getenv("IUCN_REDLIST_KEY"))

tgt_setup <-
  list(
    tar_target(
      pkgs,
      pak::pak(c(
        "car",
        "dplyr",
        "emmeans",
        "fs",
        "here",
        "ggplot2",
        "iucnredlist",
        "lme4",
        "MuMIn",
        "RcppEigen",
        "rgbif",
        "tidyselect",
        "stringr",
        "pointblank",
        "tibble",
        "ggalluvial",
        "fmsb",
        "scales"
      )),
      deployment = "main"
    ),
    tar_target(
      gbif_backbone_taxonomy,
      rgbif::dataset_get(uuid = "d7dddbf4-2cf0-4f39-9b2a-bb099caae36c"),
      description = "GBIF Backbone Taxonomy",
      deployment = "main"
    ),
    tar_download(
      gbif_backbone_zip,
      # urls = gbif_backbone_taxonomy$endpoints[[1]]$url,
      urls = "https://hosted-datasets.gbif.org/datasets/backbone/2023-08-28/backbone.zip",
      paths = "data-raw/backbone-current.zip",
      method = "wget",
      error = "continue"
    ),
    tar_target(
      gbif_backbone_taxon_tsv,
      {
        gbif_backbone_zip
        fs::dir_create(here::here("data-raw/backbone-current"))
        if (
          !length(fs::dir_ls(
            here::here("data-raw/backbone-current"),
            type = "file"
          )) ==
            1L
        ) {
          unzip(
            here::here("data-raw/backbone-current.zip"),
            exdir = here::here("data-raw/backbone-current")
          )
          unlink(
            here::here("data-raw/backbone-current/dataset/"),
            recursive = TRUE
          )
          unlink(here::here("data-raw/backbone-current/Description.tsv"))
          unlink(here::here("data-raw/backbone-current/Distribution.tsv"))
          unlink(here::here("data-raw/backbone-current/eml.xml"))
          unlink(here::here("data-raw/backbone-current/meta.xml"))
          unlink(here::here("data-raw/backbone-current/Multimedia.tsv"))
          unlink(here::here("data-raw/backbone-current/Reference.tsv"))
          unlink(here::here("data-raw/backbone-current/TypesAndSpecimen.tsv"))
          unlink(here::here("data-raw/backbone-current/VernacularName.tsv"))
        }
        here::here("data-raw/backbone-current/Taxon.tsv")
      },
      format = "file"
    ),
    tar_target(
      df_gbif_taxon,
      read_gbif_backbone_taxon_tsv(
        gbif_backbone_taxon_tsv,
        .col_select = FALSE,
        .filter = TRUE
      ) |>
        pointblank::row_count_match(6456758L) |>
        # dplyr::filter(kingdom %in% c("Animalia", "Fungi", "Plantae")) |>
        dplyr::filter(
          taxon_rank %in% c("species", "subspecies", "variety", "form")
        ) |>
        dplyr::distinct(kingdom, phylum, class, order, family, genus) |>
        pointblank::row_count_match(260388L) |>
        dplyr::filter(
          !is.na(phylum),
          !is.na(class),
          !is.na(order),
          !is.na(family),
          !is.na(genus)
        ) |>
        pointblank::row_count_match(213624L) |>
        dplyr::rename_with(
          \(x) {
            stringr::str_to_title(x)
          },
          tidyselect::contains(c(
            "kingdom",
            "phylum",
            "order",
            "class",
            "family",
            "genus"
          ))
        ) |>
        dplyr::mutate(id = dplyr::row_number()) |>
        tidyr::pivot_longer(
          cols = !id,
          names_to = "rank",
          values_to = "name"
        ) |>
        dplyr::mutate(rank = stringr::str_c("(", rank, ")")) |>
        dplyr::group_by(id) |>
        dplyr::reframe(taxonomy = paste(name, rank, collapse = " > ")) |>
        dplyr::distinct(taxonomy) |>
        pointblank::row_count_match(213624L),
      deployment = "main"
    ),
    tar_target(
      df_llm_model_spec,
      # fmt: skip
      tibble::tibble(
        provider = c("OpenAI", "Anthropic", "xAI", "Ollama", "Ollama"),
        model = c("GPT-4.1", "Claude Sonnet 4", "Grok 3", "gemma3:27b", "llama3.3:70b"),
        code = c("gpt-4.1-2025-04-14", "claude-sonnet-4-20250514", "grok-3", "a418f5838eaf", "a6eb4748fd29"),
        knowledge_cutoff = c(
          "2024-06", 
          "2025-01", 
          NA_character_,
          "2024-08", 
          "2023-12"),
        type = c("Proprietary", "Proprietary", "Proprietary", "Open-weight", "Open-weight"),
        context_window = c(1047576L, 200000L, 131072L, 131072L, 131072L),
        max_output_tokens = c(32768, 64000, NA_real_, NA_real_, NA_real_),
        color = c("#4477AA", "#EE6677", "#228833", "#CCBB44", "#66CCEE"),
        url = c("https://platform.openai.com/docs/models/gpt-4.1", 
        "https://docs.anthropic.com/en/docs/about-claude/models/overview",
        "https://docs.x.ai/docs/models/grok-3",
      "https://ollama.com/library/gemma3:27b",
    "https://ollama.com/library/llama3.3:70b"),
        note = c("Smartest non-reasoning model", "学習データのカットオフは2025年3月", NA_character_, "本人に確認すると'September 2021'と返却", NA_character_)
      ) |> 
        pointblank::row_count_match(5L) |> 
        pointblank::col_count_match(10L),
      deployment = "main"
    ),
    tar_target(
      df_llm_model_spec_mod,
      df_llm_model_spec |>
        dplyr::mutate(
          provider = dplyr::case_match(
            model,
            "gemma3:27b" ~ "Google",
            "llama3.3:70b" ~ "Meta",
            .default = provider
          ),
          model = dplyr::case_match(
            model,
            "gemma3:27b" ~ "Gemma3 27B",
            "llama3.3:70b" ~ "Llama3.3 70B",
            .default = model
          )
        ) |>
        dplyr::transmute(
          model,
          provider,
          model_full = paste0(model, "/", provider, " (", type, ")"),
          color
        ),
      deployment = "main",
    ),
    tar_target(
      model_colors,
      df_llm_model_spec_mod$color |>
        purrr::set_names(paste0(
          df_llm_model_spec_mod$model_full
        )),
      deployment = "main"
    ),
    tar_target(
      TASK_DEFINITIONS,
      list(
        taxon_multiple = list(
          pattern = "taxon_multiple_question",
          extractor = extract_task1_metrics,
          summariser = summarise_task1_metrics,
          name = "Taxonomic Classification (Phylogenetic distractors)"
        ),
        taxon_random = list(
          pattern = "taxon_random_question",
          extractor = extract_task1_metrics,
          summariser = summarise_task1_metrics,
          name = "Taxonomic Classification (Random distractors)"
        ),
        category = list(
          pattern = "category",
          extractor = extract_task2_metrics,
          summariser = summarise_task2_metrics,
          name = "Red List Category"
        ),
        location = list(
          pattern = "geo_distribution_question",
          extractor = extract_task3_metrics,
          summariser = summarise_task3_metrics,
          name = "Geographic Distribution"
        ),
        threat = list(
          pattern = "threat",
          extractor = extract_task4_metrics,
          summariser = summarise_task4_metrics,
          name = "Threat Identification"
        )
      ),
      deployment = "main"
    ),
    tar_target(
      task_names,
      names(TASK_DEFINITIONS),
      deployment = "main"
    ),
    tar_target(
      df_iucn_threat_categories,
      tibble::tibble(
        name = c(
          "Residential & commercial development",
          "Agriculture & aquaculture",
          "Energy production & mining",
          "Transportation & service corridors",
          "Biological resource use",
          "Human intrusions & disturbance",
          "Natural system modifications",
          "Invasive & other problematic species, genes & diseases",
          "Pollution",
          "Geological events",
          "Climate change & severe weather",
          "Other options"
        )
      ) |>
        pointblank::row_count_match(12L),
      deployment = "main"
    )
  )

tgt_iucn_redlist_sp <-
  list(
    tar_target(
      api_info,
      {
        res <-
          iucnredlist::rl_version(api)
        waldo::compare(
          res,
          list(
            api_version = "v4",
            red_list_version = "2025-1"
          )
        )
        res
      },
      deployment = "main"
    ),
    tar_target(
      df_iucn_rl_code,
      api |>
        iucnredlist::list_codes(endpoint_group = "red_list_categories") |>
        pointblank::row_count_match(50L) |>
        dplyr::filter(version == "3.1", description != "Unknown") |>
        pointblank::row_count_match(12L) |>
        dplyr::select(!version),
      deployment = "main"
    ),
    tar_target(
      iucn_rl_code,
      df_iucn_rl_code |>
        dplyr::filter(!code %in% c("NE", "NR")) |>
        dplyr::pull(code),
      description = "APIでリクエストできないカテゴリーを除外。10カテゴリ",
      deployment = "main"
    ),
    tar_target(
      focus_years,
      seq.int(2022, 2024),
      deployment = "main"
    ),
    tar_target(
      scope_codes,
      iucnredlist::list_codes(api, "scopes") |>
        pointblank::row_count_match(14L) |>
        purrr::pluck("code"),
      deployment = "main"
    ),
    tar_target(
      df_iucn_threats,
      iucnredlist::list_codes(api, "threats") |>
        pointblank::row_count_match(130L) |>
        tidyr::separate_wider_delim(
          cols = code,
          delim = "_",
          names = paste0("level", seq.int(3)),
          too_few = "align_start"
        ),
      deployment = "main"
    ),
    tar_target(
      df_rl_assesment,
      {
        iucnredlist::assessments_by_group(
          api,
          group = "red_list_categories",
          code = iucn_rl_code,
          year_published = focus_years,
          #scope_code = scope_codes,
          wait_time = 8
        ) |>
          dplyr::mutate(iucn_rl_code, .after = assessment_id)
      },
      pattern = cross(
        #scope_codes,
        iucn_rl_code,
        focus_years
      ),
      description = "1ページあたり100件。最大は2024のLCデータ（10918）、total-pages=110、14分ほど",
      error = "continue",
      deployment = "main"
    ),
    tar_target(
      df_rl_assesment_raw,
      df_rl_assesment |>
        dplyr::pull(assessment_id) |>
        iucnredlist::assessment_data_many(
          api,
          assessment_ids = _,
          wait_time = 3
        ),
      pattern = map(df_rl_assesment),
      deployment = "main"
    )
  )

tgt_iucn_question <-
  list(
    tar_target(
      df_iucn_taxon,
      iucnredlist::extract_element(df_rl_assesment_raw, "taxon") |>
        pointblank::row_count_match(39328L) |>
        # dplyr::filter(kingdom_name %in% c("ANIMALIA", "FUGI", "PLANTAE")) |>
        # pointblank::row_count_match(39046L) |>
        dplyr::select(!c(index, species, subpopulation, infrarank)) |>
        dplyr::left_join(
          iucnredlist::extract_element(df_rl_assesment_raw, "year_published") |>
            dplyr::select(!index) |>
            dplyr::rename(year_published = value) |>
            dplyr::filter(year_published %in% seq.int(2022, 2024)),
          #                                   ^^^^^^^^^^^^^^^^^^
          #                                   focus_years だと mapされるので直接指定
          by = dplyr::join_by(assessment_id)
        ) |>
        dplyr::filter(is.na(subpopulation_name) | is.na(infra_name)) |>
        pointblank::row_count_match(39328L) |>
        dplyr::left_join(
          iucnredlist::extract_element(
            df_rl_assesment_raw,
            "red_list_category"
          ) |>
            dplyr::select(!index) |>
            dplyr::filter(version == "3.1") |>
            dplyr::select(!c(version, description)) |>
            dplyr::rename(red_list_category = code),
          by = dplyr::join_by(assessment_id)
        ) |>
        pointblank::row_count_match(39328L) |>
        dplyr::filter(year_published == focus_years) |>
        dplyr::rename_with(
          \(x) {
            stringr::str_remove(x, "_name$") |>
              stringr::str_to_title()
          },
          tidyselect::contains(c(
            "kingdom",
            "phylum",
            "class",
            "order",
            "family",
            "genus"
          ))
        ) |>
        dplyr::mutate(dplyr::across(
          .cols = tidyselect::contains(c(
            "kingdom",
            "phylum",
            "class",
            "order",
            "family",
            "genus"
          )),
          .fns = stringr::str_to_title
        )) |>
        dplyr::select(
          assessment_id,
          sis_id,
          scientific_name,
          red_list_category,
          tidyselect::contains(c(
            "kingdom",
            "phylum",
            "class",
            "order",
            "family",
            "genus"
          )),
          year_published
        ) |>
        tidyr::pivot_longer(
          cols = !c(
            assessment_id,
            sis_id,
            scientific_name,
            red_list_category,
            year_published
          ),
          names_to = "rank",
          values_to = "name"
        ) |>
        dplyr::mutate(rank = stringr::str_c("(", rank, ")")) |>
        dplyr::group_by(
          assessment_id,
          sis_id,
          scientific_name,
          red_list_category,
          year_published
        ) |>
        dplyr::reframe(choice = paste(name, rank, collapse = " > ")) |>
        dplyr::relocate(year_published, .after = tidyselect::last_col()),
      deployment = "main",
      pattern = map(focus_years)
    ),
    tar_target(
      df_taxon_merged,
      dplyr::bind_rows(
        df_iucn_taxon |>
          dplyr::rename(taxonomy = choice) |>
          dplyr::distinct(taxonomy),
        df_gbif_taxon
      ) |>
        pointblank::row_count_match(221694L) |>
        dplyr::mutate(
          taxonomy = stringr::str_remove(taxonomy, "\\s*>\\s*[^>]+$")
        ) |>
        dplyr::distinct(taxonomy) |>
        pointblank::row_count_match(14041L),
      deployment = "main"
    ),
    tar_target(
      df_taxon_Kingdom2Family,
      df_taxon_merged |>
        tidyr::separate_wider_delim(
          cols = taxonomy,
          delim = " > ",
          names = c("Kingdom", "Phylum", "Class", "Order", "Family")
        ) |>
        dplyr::mutate(across(everything(), \(x) {
          stringr::str_remove(x, "\\(.+\\)") |>
            stringr::str_squish()
        })) |>
        dplyr::distinct(),
      deployment = "main"
    ),
    tar_target(
      taxdis,
      vegan::taxa2dist(as.data.frame(df_taxon_Kingdom2Family), varstep = TRUE),
      description = "階級間を等距離とし，TRUE でクラス数の減少割合に応じた可変ステップ長を設定。check = TRUEはデフォルト",
      deployment = "main"
    ),
    tar_target(
      df_taxon_Kingdom2Family_dist_nearest_top5,
      {
        # 各 Taxon1 ごとに Distance の小さい上位 5 件を抽出（自己を含む）
        result_tidy <-
          # 行名をタクソン名として列に移動し、長い形式へ
          # dist オブジェクトを行列に変換
          as.matrix(taxdis) |>
          as.data.frame() |>
          tibble::rownames_to_column("taxon1") |>
          tidyr::pivot_longer(
            -taxon1,
            names_to = "taxon2",
            values_to = "distance"
          ) |>
          # dplyr::filter(taxon1 != taxon2) |>  # 自己を除外
          dplyr::group_by(taxon1) |>
          dplyr::slice_min(order_by = distance, n = 5, with_ties = FALSE) |>
          dplyr::ungroup() |>
          dplyr::arrange(taxon1, distance)

        # 元のデータ(d)と紐づける
        d <-
          df_taxon_Kingdom2Family |>
          dplyr::mutate(taxon = rownames(as.matrix(taxdis))) |>
          dplyr::left_join(result_tidy, by = c("taxon" = "taxon1"))

        d <-
          dplyr::bind_rows(
            d |>
              dplyr::filter(distance == 0) |>
              dplyr::rename(taxon1 = taxon),
            result_tidy |>
              dplyr::filter(distance != 0) |>
              dplyr::left_join(
                df_taxon_Kingdom2Family |>
                  dplyr::mutate(taxon = rownames(as.matrix(taxdis))),
                by = c("taxon2" = "taxon")
              )
          ) |>
          dplyr::arrange(taxon1, distance)

        d <-
          d |>
          tidyr::pivot_longer(
            cols = !c(taxon1, taxon2, distance),
            names_to = "rank",
            values_to = "name"
          ) |>
          dplyr::mutate(rank = stringr::str_c("(", rank, ")")) |>
          dplyr::group_by(
            taxon1,
            taxon2,
            distance
          ) |>
          dplyr::reframe(choice = paste(name, rank, collapse = " > "))
        d
      },
      deployment = "main"
    ),
    tar_target(
      df_iucn_taxon_dist_nearest_top5,
      {
        d <-
          df_taxon_Kingdom2Family_dist_nearest_top5 |>
          dplyr::filter(distance == 0) |>
          dplyr::select(taxon1, choice) |>
          dplyr::left_join(
            df_taxon_Kingdom2Family_dist_nearest_top5 |>
              dplyr::filter(distance != 0) |>
              dplyr::rename(taxonomy = choice) |>
              tidyr::nest(data = c(taxon2, distance, taxonomy)),
            by = dplyr::join_by(taxon1)
          ) |>
          pointblank::row_count_match(nrow(df_taxon_merged))

        df_iucn_taxon |>
          dplyr::filter(year_published %in% c(2022, 2023)) |>
          dplyr::select(
            assessment_id,
            sis_id,
            scientific_name,
            choice,
            year_published
          ) |>
          dplyr::mutate(
            choice = stringr::str_remove(choice, "\\s*>\\s*[^>]+$")
          ) |>
          dplyr::left_join(d, by = dplyr::join_by(choice)) |>
          pointblank::col_count_match(7L) |>
          pointblank::row_count_match(21962L)
      },
      deployment = "main"
    ),
    tar_target(
      df_iucn_taxon_random5,
      df_iucn_taxon |>
        dplyr::filter(year_published %in% c(2022, 2023)) |>
        pointblank::row_count_match(21962L) |>
        dplyr::select(
          assessment_id,
          sis_id,
          scientific_name,
          choice,
          year_published
        ) |>
        dplyr::mutate(
          choice = stringr::str_remove(choice, "\\s*>\\s*[^>]+$")
        ) |>
        dplyr::mutate(
          data = list(choice_random_taxonomy(choice, df_taxon_merged, size = 4))
        ),
      deployment = "main"
    ),
    tar_target(
      evals1_taxon_jsonl,
      {
        fs::dir_create(here::here("data-raw/evals"))
        x <-
          df_iucn_taxon_dist_nearest_top5 |>
          dplyr::distinct(assessment_id) |>
          dplyr::pull(assessment_id) |>
          purrr::map(
            function(x) {
              make_question_taxon(
                df_iucn_taxon_dist_nearest_top5 |>
                  tidyr::unnest(cols = data),
                assessment_id = x
              ) |>
                dplyr::mutate(
                  choices = list(c(
                    paste0(choice_mark, ") ", choice)
                  )),
                ) |>
                dplyr::filter(is_correct) |>
                dplyr::mutate(
                  lang = "en",
                  name_type = "scientific"
                ) |>
                dplyr::rename(
                  input = scientific_name
                ) |>
                dplyr::select(!c(is_correct, choice, choice_mark))
            }
          ) |>
          purrr::list_rbind() |>
          dplyr::select(
            assessment_id,
            sis_id,
            input,
            year_published,
            target,
            choices,
            lang,
            name_type
          )
        con <- file(here::here("data-raw/evals/taxon.jsonl"), open = "w")
        jsonlite::stream_out(x, con)
        close(con)
        "data-raw/evals/taxon.jsonl"
      },
      deployment = "main",
      format = "file",
      description = "21962 rows, 8 cols"
    ),
    tar_target(
      evals1_taxon_random_jsonl,
      {
        fs::dir_create(here::here("data-raw/evals"))
        x <-
          df_iucn_taxon_random5 |>
          dplyr::distinct(assessment_id) |>
          dplyr::pull(assessment_id) |>
          purrr::map(
            \(x) {
              make_question_taxon(df_iucn_taxon_random5, assessment_id = x) |>
                dplyr::mutate(
                  choices = list(c(
                    paste0(choice_mark, ") ", choice)
                  )),
                ) |>
                dplyr::filter(is_correct) |>
                dplyr::mutate(
                  lang = "en",
                  name_type = "scientific"
                ) |>
                dplyr::rename(
                  input = scientific_name
                ) |>
                dplyr::select(!c(is_correct, choice, choice_mark))
            }
          ) |>
          purrr::list_rbind() |>
          dplyr::select(
            assessment_id,
            sis_id,
            input,
            year_published,
            target,
            choices,
            lang,
            name_type
          )
        con <- file(here::here("data-raw/evals/taxon_random.jsonl"), open = "w")
        jsonlite::stream_out(x, con)
        close(con)
        "data-raw/evals/taxon_random.jsonl"
      },
      deployment = "main",
      format = "file",
      description = "21962 rows, 8 cols"
    ),
    tar_target(
      evals2_category_csv,
      {
        fs::dir_create(here::here("data-raw/evals"))
        df_iucn_taxon |>
          dplyr::filter(year_published %in% c(2022, 2023)) |>
          pointblank::row_count_match(nrow(df_iucn_taxon_dist_nearest_top5)) |>
          dplyr::distinct(
            input = scientific_name,
            target = red_list_category,
            year_published
          ) |>
          pointblank::row_count_match(21959L) |>
          dplyr::mutate(
            input = paste0("*", input, "*"),
            lang = "en",
            name_type = "scientific"
          ) |>
          create_file_output("data-raw/evals/category.csv")
      },
      deployment = "main",
      format = "file",
      description = "21959 rows, 5 cols"
    ),
    tar_target(
      evals3_country_csv,
      {
        fs::dir_create(here::here("data-raw/evals"))
        df_iucn_taxon |>
          dplyr::filter(year_published %in% c(2022, 2023)) |>
          pointblank::row_count_match(nrow(df_iucn_taxon_dist_nearest_top5)) |>
          dplyr::distinct(
            assessment_id,
            input = scientific_name,
            year_published
          ) |>
          pointblank::row_count_match(21962L) |>
          dplyr::left_join(
            iucnredlist::extract_element(df_rl_assesment_raw, "locations") |>
              pointblank::row_count_match(242558L) |>
              dplyr::distinct(assessment_id, description, code) |>
              pointblank::row_count_match(242558L) |>
              # 国レベルのみ対象
              dplyr::filter(stringr::str_detect(code, "-", negate = TRUE)) |>
              pointblank::row_count_match(179231L) |>
              dplyr::select(!code),
            by = dplyr::join_by(assessment_id)
          ) |>
          pointblank::row_count_match(69423L) |>
          dplyr::group_by(assessment_id, input, year_published) |>
          dplyr::reframe(target = paste(description, collapse = "; ")) |>
          dplyr::transmute(
            input = paste0("*", input, "*"),
            target,
            lang = "en",
            name_type = "scientific"
          ) |>
          create_file_output("data-raw/evals/country.csv")
      },
      deployment = "main",
      format = "file",
      description = "21962 rows, 4 cols"
    ),
    tar_target(
      evals4_threats_csv,
      {
        fs::dir_create(here::here("data-raw/evals"))
        dd <-
          iucnredlist::extract_element(df_rl_assesment_raw, "threats") |>
          pointblank::row_count_match(106149L) |>
          dplyr::select(assessment_id, code) |>
          dplyr::mutate(code = stringr::str_remove(code, "_.+")) |>
          dplyr::distinct(assessment_id, code) |>
          pointblank::row_count_match(65481L) |>
          dplyr::left_join(
            df_iucn_threats |>
              dplyr::filter(is.na(level2)) |>
              dplyr::select(description, code = level1),
            by = dplyr::join_by(code)
          ) |>
          dplyr::select(!code) |>
          pointblank::row_count_match(65481L) |>
          dplyr::distinct(assessment_id, description) |>
          pointblank::row_count_match(65481L)

        dd2 <-
          dd |>
          dplyr::group_by(assessment_id) |>
          dplyr::reframe(target = paste(description, collapse = "; ")) |>
          pointblank::row_count_match(24013L)

        d_out <-
          df_iucn_taxon |>
          dplyr::filter(year_published %in% c(2022, 2023)) |>
          dplyr::distinct(assessment_id, input = scientific_name) |>
          pointblank::row_count_match(21962L) |>
          dplyr::inner_join(
            dd2,
            by = dplyr::join_by(assessment_id)
          ) |>
          pointblank::row_count_match(14476L)
        d_out |>
          dplyr::select(!assessment_id) |>
          dplyr::transmute(
            input = paste0("*", input, "*"),
            target,
            lang = "en",
            name_type = "scientific"
          ) |>
          create_file_output("data-raw/evals/threats.csv")
      },
      deployment = "main",
      format = "file",
      description = "14476 rows, 4 cols"
    )
  )

tgt_inspect <-
  list(
    tar_target(
      df_task,
      # fmt: skip
      tibble::tribble(
        ~task_code, ~name, 
        "1a", "taxon_multiple_question",
        "1b", "taxon_random_question",
        "2", "redlist_category_question",
        "3", "geo_distribution_question",
        "4", "redlist_threat_factors_with_categories"),
      deployment = "main"
    ),
    tar_target(
      total_samples_all_tasks,
      nrow(df_task) *
        nrow(dplyr::filter(
          df_llm_model_spec,
          provider %in%
            c("OpenAI", "Anthropic", "xAI", "Ollama")
        )),
      deployment = "main",
      description = "全タスクの総サンプル数 5 タスク * 5モデル",
    ),
    tar_target(
      df_log_files,
      {
        df_log_files_raw <-
          tibble::tibble(
            file = fs::dir_ls(
              here::here("logs/"),
              recurse = TRUE,
              regexp = "provider=.+/.+.json",
              type = "file"
            )
          ) |>
          pointblank::row_count_match(total_samples_all_tasks) |>
          dplyr::mutate(
            provider = basename(dirname(dirname(file))) |>
              stringr::str_remove("provider="),
            model = basename(dirname(file)) |>
              stringr::str_remove("model="),
            name = stringr::str_remove_all(
              stringr::str_extract(basename(file), "_.+_"),
              "_"
            ) |>
              stringr::str_replace_all("-", "_")
          ) |>
          dplyr::mutate(
            name = stringr::str_remove(
              name,
              "[0-9]{4}_[0-9]{2}_[0-9]{2}T[0-9]{2}_[0-9]{2}_[0-9]{2}\\+[0-9]{2}_[0-9]{2}"
            )
          )
        df_task |>
          dplyr::left_join(
            df_log_files_raw,
            by = dplyr::join_by(name)
          ) |>
          pointblank::row_count_match(nrow(df_log_files_raw))
      },
      deployment = "main"
    ),
    tar_target(
      parsed_eval_results,
      {
        d <-
          df_log_files |>
          dplyr::filter(!is.na(file)) |>
          pointblank::row_count_match(25L)
        # Load all sample files
        sample_data <-
          d |>
          dplyr::pull(file) |>
          purrr::map(jsonlite::read_json)

        # Generate metadata summary for all tasks
        metadata_summary <-
          purrr::map(sample_data, extract_eval_metadata) |>
          purrr::list_rbind(names_to = "task_name")

        # Extract results for each task
        sample_results <-
          purrr::map(sample_data, extract_sample_results)

        list(
          metadata = metadata_summary,
          results = sample_results
        )
      },
      deployment = "worker"
    )
  )


# Task 2 Partial Scoring Analysis
tgt_task2_partial_scoring <-
  list(
    tar_target(
      enhanced_eval_results,
      apply_task2_partial_scoring(
        parsed_eval_results,
        save_results = FALSE # File output handled by targets pipeline
      ),
      deployment = "main",
      description = "Enhanced evaluation results with Task 2 partial scoring for adjacent categories"
    ),
    tar_target(
      combined_metrics,
      extract_task_metrics(
        enhanced_eval_results,
        task_definitions = TASK_DEFINITIONS,
        tasks = "all",
        verbose = TRUE
      ),
      deployment = "main",
      description = "Combined metrics for all tasks with metadata, results, and summarise"
    ),
    tar_target(
      df_model_task_accyracy_set,
      combined_metrics$summary |>
        purrr::list_rbind(names_to = "task_type") |>
        dplyr::mutate(
          # Extract model name from task_name
          model = stringr::str_extract(task_name, "provider=(.+)$", group = 1)
        ) |>
        dplyr::mutate(
          model = forcats::fct_relevel(
            model,
            c(
              "openai/gpt-4.1",
              "anthropic/claude-sonnet-4-20250514",
              "grok/grok-3",
              "ollama/gemma3:27b",
              "ollama/llama3.3:70b"
            )
          ),
          task_type = forcats::fct_relevel(
            task_type,
            c(
              "taxon_multiple",
              "taxon_random",
              "category",
              "location",
              "threat"
            )
          )
        ) |>
        dplyr::arrange(model, task_type) |>
        dplyr::mutate(
          # Clean model names for display
          model_clean = dplyr::case_when(
            stringr::str_detect(model, "openai/gpt") ~
              "GPT-4.1/OpenAI (Proprietary)",
            stringr::str_detect(model, "anthropic/claude") ~
              "Claude Sonnet 4/Anthropic (Proprietary)",
            stringr::str_detect(model, "grok/grok") ~
              "Grok 3/xAI (Proprietary)",
            stringr::str_detect(model, "ollama/gemma") ~
              "Gemma3 27B/Google (Open-weight)",
            stringr::str_detect(model, "ollama/llama") ~
              "Llama3.3 70B/Meta (Open-weight)",
            TRUE ~ model
          ),
          # Clean task names for display
          task_display = dplyr::case_when(
            task_type == "taxon_multiple" ~ "Taxonomy\n(Phylogenetic)",
            task_type == "taxon_random" ~ "Taxonomy\n(Random)",
            task_type == "category" ~ "Red List\nCategory",
            task_type == "location" ~ "Geographic\nDistribution",
            task_type == "threat" ~ "Threat\nIdentification",
            TRUE ~ task_type
          ),
          # Convert accuracy to percentage
          accuracy_pct = round(accuracy_rate * 100, 1)
        ) |>
        dplyr::select(model_clean, task_display, accuracy_pct),
      deployment = "main"
    ),
    tar_target(
      task_accuracy_by_model_matrix,
      df_model_task_accyracy_set |>
        tidyr::pivot_wider(
          names_from = task_display,
          values_from = accuracy_pct
        ) |>
        tibble::column_to_rownames("model_clean") |>
        as.data.frame(),
      deployment = "main"
    ),
    tar_target(
      df_merge_eval_result_and_metadata,
      {
        # Flatten the nested structure of combined_metrics$results
        # combined_metrics$results is organized as list(task_type = list(model_results))
        flattened_results <-
          combined_metrics$results |>
          purrr::map(~.x) |>
          purrr::flatten()

        # Use optimized mapping function
        taxonomic_mapping <- create_species_taxonomy_mapping(
          df_iucn_taxon,
          c(2022, 2023)
        )

        d_taxon <-
          df_iucn_taxon |>
          dplyr::filter(year_published %in% c(2022, 2023)) |>
          pointblank::row_count_match(21962L) |>
          dplyr::distinct(
            # assessment_id,
            # sis_id,
            scientific_name,
            choice
          ) |>
          pointblank::row_count_match(21955L) |>
          dplyr::inner_join(
            taxonomic_mapping,
            by = dplyr::join_by(scientific_name)
          ) |>
          tidyr::separate_wider_delim(
            cols = choice,
            delim = " > ",
            names = c(
              "Kingdom",
              "Phylum",
              "Class",
              "Order",
              "Family",
              "Genus"
            )
          ) |>
          dplyr::mutate(across(everything(), \(x) {
            stringr::str_remove(x, "\\(.+\\)") |>
              stringr::str_squish()
          })) |>
          dplyr::select(!c(Order, Family, Genus)) |>
          dplyr::mutate(
            scientific_name = stringr::str_c("*", scientific_name, "*")
          ) |>
          dplyr::rename(input = scientific_name)

        # Since combined_metrics$results already contains processed metrics,
        # we can directly work with the dataframes and merge with taxonomic data
        flattened_results |>
          purrr::map(
            function(d) {
              d_out <-
                dplyr::left_join(
                  d,
                  d_taxon,
                  by = dplyr::join_by(input)
                )
              return(d_out)
            }
          )
      },
      deployment = "main"
    ),
    tar_target(
      task2_threat_adjacent_analysis,
      analyze_threat_adjacent_cases(enhanced_eval_results),
      deployment = "main",
      description = "Analysis of threat category adjacent cases (DD/NE excluded)"
    ),
    tar_target(
      df_task2_alluvial,
      task2_threat_adjacent_analysis |>
        dplyr::group_by(case_type) |>
        dplyr::summarise(n = sum(n, na.rm = TRUE), .groups = "drop") |>
        tidyr::separate(
          case_type,
          into = c("target", "predicted"),
          sep = "\u2192"
        ) |>
        dplyr::mutate(
          target = forcats::fct_relevel(
            target,
            c("EX", "EW", "CR", "EN", "VU", "NT", "LC")
          ),
          predicted = forcats::fct_relevel(
            predicted,
            c("EX", "EW", "CR", "EN", "VU", "NT", "LC")
          )
        ) |>
        dplyr::distinct(target, predicted, n) |>
        pointblank::row_count_match(12L) |>
        dplyr::mutate(
          threat_level_from = dplyr::case_when(
            target %in% c("EX", "EW") ~ "Extinct",
            target %in% c("CR", "EN", "VU") ~ "Threatened",
            target %in% c("NT", "LC") ~ "Not Threatened",
            TRUE ~ "NA"
          ),
          threat_level_to = dplyr::case_when(
            predicted %in% c("EX", "EW") ~ "Extinct",
            predicted %in% c("CR", "EN", "VU") ~ "Threatened",
            predicted %in% c("NT", "LC") ~ "Not Threatened",
            TRUE ~ "NA"
          )
        ) |>
        dplyr::mutate(dplyr::across(
          c(threat_level_from, threat_level_to),
          \(x) {
            forcats::fct_relevel(
              x,
              c("Extinct", "Threatened", "Not Threatened")
            )
          }
        )),
      deployment = "main"
    )
  )

# Summary statistics targets for reuse across analyses
tgt_summary_stats <-
  list(
    tar_target(
      task_detailed_metrics,
      combined_metrics$summary |>
        purrr::list_rbind(names_to = "task_type") |>
        dplyr::mutate(
          model = stringr::str_extract(task_name, "provider=(.+)$", group = 1)
        ) |>
        dplyr::group_by(task_type) |>
        dplyr::summarise(
          # ==============================================================================
          # メタデータ
          # ==============================================================================
          n_models = dplyr::n_distinct(model),
          total_samples = sum(total_samples, na.rm = TRUE),

          # ==============================================================================
          # 全タスク共通指標 (All Tasks Common Metrics)
          # ==============================================================================
          # 基本精度指標
          accuracy = round(mean(accuracy_rate, na.rm = TRUE) * 100, 1),
          accuracy_sd = round(sd(accuracy_rate, na.rm = TRUE) * 100, 1),
          exact_match = round(mean(exact_match_rate, na.rm = TRUE) * 100, 1),
          exact_match_sd = round(sd(exact_match_rate, na.rm = TRUE) * 100, 1),

          # カウントベース指標
          correct_count = sum(partial_count, na.rm = TRUE),
          partial_count = sum(partial_count, na.rm = TRUE),
          incorrect_count = sum(incorrect_count, na.rm = TRUE),
          correct_pct = round(
            100 *
              sum(partial_count, na.rm = TRUE) /
              sum(total_samples, na.rm = TRUE),
            1
          ),
          partial_pct = round(
            100 *
              sum(partial_count, na.rm = TRUE) /
              sum(total_samples, na.rm = TRUE),
            1
          ),
          incorrect_pct = round(
            100 *
              sum(incorrect_count, na.rm = TRUE) /
              sum(total_samples, na.rm = TRUE),
            1
          ),

          # ==============================================================================
          # タスク別個別指標 (Task-Specific Individual Metrics)
          # ==============================================================================

          # Task 1 & 1a & 1b: Taxonomic Classification - 共通指標以外の追加なし
          # (taxonomy_multiple, taxonomy_random - 共通指標で十分)

          # Task 2: Red List Category Assessment
          category_distance_mean = mean(mean_category_distance, na.rm = TRUE),
          category_distance_sd = sd(mean_category_distance, na.rm = TRUE),

          # Task 3: Geographic Distribution と Taks 4: Threat Identification で共通
          precision_mean = mean(mean_precision, na.rm = TRUE) * 100,
          precision_sd = sd(mean_precision, na.rm = TRUE) * 100,
          recall_mean = mean(mean_recall, na.rm = TRUE) * 100,
          recall_sd = sd(mean_recall, na.rm = TRUE) * 100,
          f1_mean = mean(mean_f1, na.rm = TRUE) * 100,
          f1_sd = sd(mean_f1, na.rm = TRUE) * 100,
          hallucination_mean = mean(mean_hallucination_rate, na.rm = TRUE),
          hallucination_sd = sd(mean_hallucination_rate, na.rm = TRUE),

          # Task 3 固有
          geo_jaccard_mean = mean(mean_jaccard, na.rm = TRUE) * 100,
          geo_jaccard_sd = sd(mean_jaccard, na.rm = TRUE) * 100,

          # Task 4: Threat Identification
          threat_na_targets = sum(na_target_count, na.rm = TRUE),

          .groups = "drop"
        ) |>
        pointblank::row_count_match(5L),
      deployment = "main",
      description = "統合タスクメトリクス: 全タスク共通指標（accuracy, exact_match, counts）とタスク別個別指標（category_distance, geo_precision/recall/f1/jaccard, threat_precision/recall/f1/hallucination）"
    ),
    tar_target(
      task_specific_summaries,
      task_detailed_metrics |>
        dplyr::mutate(
          # 統合precision/recall/f1メトリクス (Task 3,4のみ該当)
          mean_precision = dplyr::case_when(
            stringr::str_detect(
              task_type,
              "Geographic|location|Threat|threat"
            ) ~
              precision_mean,
            TRUE ~ NA_real_ # Task 1,2 (Taxonomy, Category) は precision/recall 不適用
          ),
          mean_recall = dplyr::case_when(
            stringr::str_detect(
              task_type,
              "Geographic|location|Threat|threat"
            ) ~
              recall_mean,
            TRUE ~ NA_real_ # Task 1,2 (Taxonomy, Category) は precision/recall 不適用
          ),
          mean_f1 = dplyr::case_when(
            stringr::str_detect(
              task_type,
              "Geographic|location|Threat|threat"
            ) ~
              f1_mean,
            TRUE ~ NA_real_ # Task 1,2 (Taxonomy, Category) は F1 不適用
          ),
          mean_hallucination = dplyr::case_when(
            stringr::str_detect(
              task_type,
              "Geographic|location|Threat|threat"
            ) ~
              hallucination_mean,
            TRUE ~ NA_real_ # Task 1,2 (Taxonomy, Category) は F1 不適用
          ),

          # タスク特有メトリクス
          mean_category_distance = category_distance_mean, # Task 2のみ
          mean_jaccard = geo_jaccard_mean, # Task 3のみ
          # メタデータ
          n_tasks = n_models
        ),
      deployment = "main",
      description = "タスク固有メトリクスの統合: 共通指標とタスク別個別指標を組み合わせた包括的サマリー"
    ),
    tar_target(
      task_characteristics_summary,
      {
        combined_metrics$summary |>
          purrr::list_rbind(names_to = "task_type") |>
          dplyr::select(
            task_type,
            tidyselect::starts_with("mean_"),
            na_target_count
          ) |>
          dplyr::filter(!is.na(task_type)) |>
          dplyr::group_by(task_type) |>
          dplyr::summarise(
            dplyr::across(tidyselect::everything(), ~ mean(.x, na.rm = TRUE)),
            .groups = "drop"
          )
      },
      deployment = "main",
      description = "Task characteristics and mean metrics summary"
    ),
    tar_target(
      best_models_by_task,
      combined_metrics$metadata |>
        pointblank::row_count_match(nrow(df_log_files)) |>
        dplyr::group_by(task_name) |>
        dplyr::slice_max(accuracy, n = 1, with_ties = FALSE) |>
        pointblank::row_count_match(nrow(df_log_files)) |>
        dplyr::select(task_name, model, best_accuracy = accuracy) |>
        dplyr::ungroup() |>
        dplyr::mutate(
          task_type = dplyr::case_when(
            stringr::str_detect(task_name, "taxon-multiple-question") ~
              "taxon_multiple",
            stringr::str_detect(task_name, "taxon-random-question") ~
              "taxon_random",
            stringr::str_detect(task_name, "redlist-category-question") ~
              "category",
            stringr::str_detect(task_name, "geo-distribution-question") ~
              "location",
            stringr::str_detect(
              task_name,
              "redlist-threat-factors-with-categories"
            ) ~
              "threat",
            TRUE ~ task_name
          )
        ) |>
        dplyr::mutate(
          # Clean model names and format display
          model_clean = stringr::str_extract(model, "[^/]+$") |>
            stringr::str_remove("-20250514"),
          best_model_display = paste0(
            model_clean,
            " (",
            round(best_accuracy * 100, 1),
            "%)"
          )
        ) |>
        dplyr::group_by(task_type) |>
        dplyr::slice_max(best_accuracy, n = 1, with_ties = FALSE) |>
        pointblank::row_count_match(nrow(df_task)) |>
        dplyr::ungroup() |>
        dplyr::select(task_type, best_model_display),
      deployment = "main",
      description = "Best performing model for each task type based on overall accuracy"
    ),
    tar_target(
      task_performance_summary_table,
      task_detailed_metrics |>
        dplyr::left_join(best_models_by_task, by = dplyr::join_by(task_type)) |>
        dplyr::mutate(
          task_type = forcats::fct_relevel(
            task_type,
            c(
              "taxon_multiple",
              "taxon_random",
              "category",
              "location",
              "threat"
            )
          )
        ) |>
        dplyr::arrange(task_type) |>
        dplyr::mutate(
          task_display = dplyr::case_when(
            task_type == "taxon_multiple" ~
              "Taxonomic Classification (Phylogenetic Distractors)",
            task_type == "taxon_random" ~
              "Taxonomic Classification (Random Distractors)",
            task_type == "category" ~ "Red List Category Assessment",
            task_type == "location" ~ "Geographic Distribution",
            task_type == "threat" ~ "Threat Identification",
            TRUE ~ task_type
          )
        ) |>
        dplyr::mutate(
          # Create performance tier labels
          performance_tier = dplyr::case_when(
            accuracy >= 90 ~ "High",
            accuracy >= 60 ~ "Moderate",
            accuracy >= 40 ~ "Moderate (with limitations)",
            TRUE ~ "Challenging"
          ),
          # Format exact match for display
          exact_match_display = dplyr::case_when(
            !is.na(exact_match) ~ paste0(round(exact_match, 1), "%"),
            TRUE ~ "N/A"
          ),
          # Format task-specific metrics
          task_specific_metric = dplyr::case_when(
            task_type == "location" ~
              paste0(
                "Precision: ",
                round(precision_mean, 3),
                " | Recall: ",
                round(recall_mean, 3)
              ),
            task_type == "category" ~
              paste0("Category Distance: ", round(category_distance_mean, 2)),
            task_type == "threat" ~
              paste0(
                "F1: ",
                round(f1_mean, 3),
                " | Hallucination: ",
                round(hallucination_mean, 3)
              ),
            task_type == "taxon_multiple" ~ "Phylogenetic Distractors",
            task_type == "taxon_random" ~ "Random Distractors",
            TRUE ~ "N/A"
          )
        ) |>
        dplyr::select(
          `Task Type` = task_display,
          `Samples` = total_samples,
          `Accuracy (%)` = accuracy,
          `± SD` = accuracy_sd,
          `Exact Match (%)` = exact_match,
          `Best Model` = best_model_display,
          `Performance` = performance_tier,
          `Task-Specific Metrics` = task_specific_metric
        ),
      deployment = "main"
    ),
    tar_target(
      taxonomic_composition_summary,
      {
        # Base dataset filtered for focus years (2022-2023)
        d <-
          df_iucn_taxon |>
          dplyr::filter(year_published %in% c(2022, 2023)) |>
          pointblank::row_count_match(21962L)

        # Taxonomic composition data
        d2 <-
          d |>
          dplyr::distinct(scientific_name, choice) |>
          pointblank::row_count_match(21955L) |>
          tidyr::separate_wider_delim(
            choice,
            delim = " > ",
            names = c("kingdom", "phylum", "class", "order", "family", "genus")
          ) |>
          dplyr::mutate(dplyr::across(
            .cols = c(kingdom, phylum, class, order, family, genus),
            .fns = \(x) {
              stringr::str_remove(x, "\\(.+\\)") |> stringr::str_trim()
            }
          ))

        # Calculate taxonomic group counts
        animals <-
          d2 |>
          dplyr::filter(kingdom == "Animalia") |>
          pointblank::row_count_match(11928L)
        plants <-
          d2 |>
          dplyr::filter(kingdom == "Plantae") |>
          pointblank::row_count_match(9800L)
        fungi <-
          d2 |>
          dplyr::filter(kingdom == "Fungi") |>
          pointblank::row_count_match(224L)
        chromista <-
          d2 |>
          dplyr::filter(kingdom == "Chromista") |>
          pointblank::row_count_match(3L)

        vertebrates <-
          d2 |>
          dplyr::filter(kingdom == "Animalia", phylum == "Chordata") |>
          pointblank::row_count_match(10575L)

        invertebrates <-
          d2 |>
          dplyr::filter(
            kingdom == "Animalia",
            phylum %in%
              c(
                "Mollusca",
                "Arthropoda",
                "Cnidaria",
                "Platyhelminthes",
                "Annelida",
                "Porifera"
              )
          ) |>
          pointblank::row_count_match(1353L)

        # Vertebrate subgroups
        mammals <-
          vertebrates |>
          dplyr::filter(class == "Mammalia") |>
          pointblank::row_count_match(193L)
        birds <-
          vertebrates |>
          dplyr::filter(class == "Aves") |>
          pointblank::row_count_match(1223L)
        reptiles <-
          vertebrates |>
          dplyr::filter(class == "Reptilia") |>
          pointblank::row_count_match(917L)
        amphibians <-
          vertebrates |>
          dplyr::filter(class == "Amphibia") |>
          pointblank::row_count_match(3187L)
        fishes <-
          vertebrates |>
          dplyr::filter(
            class %in%
              c(
                "Actinopterygii",
                "Sarcopterygii",
                "Chondrichthyes",
                "Petromyzonti",
                "Myxini"
              )
          ) |>
          pointblank::row_count_match(5055L)

        # Create comprehensive summary
        list(
          total_species = nrow(d2),
          major_groups = tibble::tibble(
            group = c(
              "Animals",
              "Plants",
              "Fungi",
              "Chromista"
            ),
            n_species = c(
              nrow(animals),
              nrow(plants),
              nrow(fungi),
              nrow(chromista)
            ),
            percentage = round(n_species / nrow(d2) * 100, 2)
          ),
          sub_groups1 = tibble::tibble(
            group = c("Vertebrates", "Invertebrates"),
            n_species = c(nrow(vertebrates), nrow(invertebrates)),
            percentage = round(n_species / nrow(d2) * 100, 2)
          ),
          sub_groups2 = tibble::tibble(
            group = c("Mammals", "Birds", "Reptiles", "Amphibians", "Fishes"),
            n_species = c(
              nrow(mammals),
              nrow(birds),
              nrow(reptiles),
              nrow(amphibians),
              nrow(fishes)
            ),
            percentage = round(n_species / nrow(d2) * 100, 2)
          )
        )
      },
      deployment = "main",
      description = "Comprehensive taxonomic composition summary with counts and percentages"
    ),
    tar_target(
      df_category_accuracy_summary,
      combined_task_results(combined_metrics, "category") |>
        dplyr::mutate(correct = (target == model_answer)) |>
        dplyr::group_by(target) |>
        dplyr::summarise(
          accuracy = mean(correct, na.rm = TRUE) * 100,
          .groups = "drop"
        ) |>
        pointblank::row_count_match(8L) |>
        dplyr::rename(rl_category = target) |>
        dplyr::mutate(
          rl_category = factor(
            rl_category,
            levels = c("DD", "LC", "NT", "VU", "EN", "CR", "EW", "EX")
          ),
          accuracy = round(accuracy, 1)
        ) |>
        dplyr::arrange(dplyr::desc(rl_category)),
      deployment = "main"
    )
  )

# GLMM analysis targets for rate data (preferred over ANOVA)
tgt_glmm_analysis <-
  list(
    tar_target(
      glmm_accuracy_results,
      perform_glmm_analysis(
        combined_metrics$summary |>
          purrr::list_rbind(names_to = "task_type"),
        detailed_results = NULL,
        response_var = "accuracy_rate",
        alpha = 0.05,
        family = "binomial"
      ),
      deployment = "main",
      description = "GLMM analysis of accuracy rates using binomial family. n_task = 5"
    ),
    tar_target(
      glmm_exact_match_results,
      perform_glmm_analysis(
        combined_metrics$summary |>
          purrr::list_rbind(names_to = "task_type"),
        detailed_results = NULL,
        response_var = "exact_match_rate",
        alpha = 0.05,
        family = "binomial"
      ),
      deployment = "main",
      description = "GLMM analysis of exact match rates using binomial family. n_taks = 3"
    ),
    tar_target(
      glmm_species_emr_data,
      {
        # Build per-sample dataset with species ID and taxonomic group
        df_merge_eval_result_and_metadata |>
          purrr::list_rbind() |>
          dplyr::mutate(
            # response as binary exact match
            response = dplyr::case_when(
              !is.na(.data[["exact_match"]]) ~
                as.numeric(.data[["exact_match"]]),
              !is.na(.data[["score"]]) ~ as.numeric(.data[["score"]] == "C"),
              TRUE ~ NA_real_
            ),
            total_samples = 1L
          ) |>
          dplyr::filter(
            !is.na(response),
            !is.na(model),
            !is.na(task_type),
            !is.na(sample_id)
          ) |>
          dplyr::select(
            response,
            model,
            task_type,
            species_id = sample_id,
            total_samples,
            taxonomic_group
          )
      },
      deployment = "main",
      description = "Per-sample dataset for GLMM with species random effect and taxonomic group fixed effect (EMR)"
    ),
    tar_target(
      glmm_species_emr_results,
      perform_glmm_analysis_prepared(
        glmm_species_emr_data,
        response_var = "response",
        alpha = 0.05,
        include_obs_random = TRUE,
        pairwise_adjust = "holm"
      ),
      deployment = "main",
      description = "Species-level binomial GLMM (EMR) with species random effect and taxonomic group fixed effect"
    ),
    tar_target(
      cohens_d_results,
      {
        # Extract model information for Cohen's d calculation
        analysis_data <- combined_metrics$summary |>
          purrr::list_rbind(names_to = "task_type") |>
          dplyr::mutate(
            model = stringr::str_extract(task_name, "provider=(.+)$", group = 1)
          ) |>
          dplyr::filter(!is.na(model))

        # Calculate Cohen's d for both metrics
        accuracy_cohens_d <- calculate_cohens_d(analysis_data, "accuracy_rate")
        exact_match_cohens_d <- calculate_cohens_d(
          analysis_data,
          "exact_match_rate"
        )

        list(
          accuracy = accuracy_cohens_d,
          exact_match = exact_match_cohens_d
        )
      },
      deployment = "main",
      description = "Cohen's d effect sizes for pairwise model comparisons"
    ),
    tar_target(
      bonferroni_corrected_comparisons,
      {
        # Extract p-values from GLMM post-hoc comparisons
        p_values_list <- list()

        if (!is.null(glmm_accuracy_results$posthoc$pairwise_model)) {
          accuracy_contrasts <- summary(
            glmm_accuracy_results$posthoc$pairwise_model
          )
          if ("p.value" %in% colnames(accuracy_contrasts)) {
            p_values_list$accuracy_model <- apply_multiple_comparison_correction(
              accuracy_contrasts$p.value,
              method = "holm",
              alpha = 0.05
            ) |>
              dplyr::mutate(
                contrast = accuracy_contrasts$contrast,
                metric = "accuracy_rate"
              )
          }
        }

        if (!is.null(glmm_exact_match_results$posthoc$pairwise_model)) {
          exact_contrasts <- summary(
            glmm_exact_match_results$posthoc$pairwise_model
          )
          if ("p.value" %in% colnames(exact_contrasts)) {
            p_values_list$exact_match_model <- apply_multiple_comparison_correction(
              exact_contrasts$p.value,
              method = "holm",
              alpha = 0.05
            ) |>
              dplyr::mutate(
                contrast = exact_contrasts$contrast,
                metric = "exact_match_rate"
              )
          }
        }

        # Add taxonomic group pairwise p-values (species-level EMR GLMM), if available
        if (
          !is.null(glmm_species_emr_results) &&
            !is.null(glmm_species_emr_results$posthoc$pairwise_group)
        ) {
          group_contrasts <- summary(
            glmm_species_emr_results$posthoc$pairwise_group
          )
          if ("p.value" %in% colnames(group_contrasts)) {
            p_values_list$taxonomic_group <- apply_multiple_comparison_correction(
              group_contrasts$p.value,
              method = "holm",
              alpha = 0.05
            ) |>
              dplyr::mutate(
                contrast = group_contrasts$contrast,
                metric = "taxonomic_group (EMR)"
              )
          }
        }

        # Combine results
        if (length(p_values_list) > 0) {
          dplyr::bind_rows(p_values_list)
        } else {
          tibble::tibble()
        }
      },
      deployment = "main",
      description = "Holm-corrected p-values for multiple comparisons (models, tasks, and taxonomic groups)"
    ),
    tar_target(
      glmm_model_comparison,
      {
        comparison_data <- list()

        # Extract model comparison data from both analyses
        if (
          !is.null(glmm_accuracy_results) &&
            !is.null(glmm_accuracy_results$model_comparison)
        ) {
          comparison_data$accuracy_models <- glmm_accuracy_results$model_comparison |>
            dplyr::mutate(response_var = "accuracy_rate")
        }

        if (
          !is.null(glmm_exact_match_results) &&
            !is.null(glmm_exact_match_results$model_comparison)
        ) {
          comparison_data$exact_match_models <- glmm_exact_match_results$model_comparison |>
            dplyr::mutate(response_var = "exact_match_rate")
        }

        # Combine if both exist
        if (length(comparison_data) > 0) {
          dplyr::bind_rows(comparison_data) |>
            dplyr::arrange(response_var, AIC)
        } else {
          tibble::tibble()
        }
      },
      deployment = "main",
      description = "Model comparison table from GLMM analyses"
    ),
    tar_target(
      glmm_effect_estimates,
      {
        estimates <- list()

        # Extract marginal means and contrasts
        if (
          !is.null(glmm_accuracy_results) &&
            !is.null(glmm_accuracy_results$posthoc)
        ) {
          estimates$accuracy <- list(
            model_means = if (
              !is.null(glmm_accuracy_results$posthoc$emmeans_model_prob)
            ) {
              summary(glmm_accuracy_results$posthoc$emmeans_model_prob)
            } else {
              NULL
            },
            task_means = if (
              !is.null(glmm_accuracy_results$posthoc$emmeans_task_prob)
            ) {
              summary(glmm_accuracy_results$posthoc$emmeans_task_prob)
            } else {
              NULL
            },
            model_contrasts = if (
              !is.null(glmm_accuracy_results$posthoc$pairwise_model)
            ) {
              summary(glmm_accuracy_results$posthoc$pairwise_model)
            } else {
              NULL
            }
          )
        }

        if (
          !is.null(glmm_exact_match_results) &&
            !is.null(glmm_exact_match_results$posthoc)
        ) {
          estimates$exact_match <- list(
            model_means = if (
              !is.null(glmm_exact_match_results$posthoc$emmeans_model_prob)
            ) {
              summary(glmm_exact_match_results$posthoc$emmeans_model_prob)
            } else {
              NULL
            },
            task_means = if (
              !is.null(glmm_exact_match_results$posthoc$emmeans_task_prob)
            ) {
              summary(glmm_exact_match_results$posthoc$emmeans_task_prob)
            } else {
              NULL
            },
            model_contrasts = if (
              !is.null(glmm_exact_match_results$posthoc$pairwise_model)
            ) {
              summary(glmm_exact_match_results$posthoc$pairwise_model)
            } else {
              NULL
            }
          )
        }

        estimates
      },
      deployment = "main",
      description = "Effect estimates and marginal means from GLMM analyses"
    ),
    tar_target(
      glmm_diagnostics_summary,
      {
        diagnostics <- list()

        if (
          !is.null(glmm_accuracy_results) &&
            !is.null(glmm_accuracy_results$diagnostics)
        ) {
          diagnostics$accuracy <- glmm_accuracy_results$diagnostics
        }

        if (
          !is.null(glmm_exact_match_results) &&
            !is.null(glmm_exact_match_results$diagnostics)
        ) {
          diagnostics$exact_match <- glmm_exact_match_results$diagnostics
        }

        # Create summary of key diagnostic metrics
        summary_metrics <- list()

        for (analysis_name in names(diagnostics)) {
          diag <- diagnostics[[analysis_name]]
          summary_metrics[[analysis_name]] <- list(
            converged = if (!is.null(diag$convergence)) {
              diag$convergence
            } else {
              NA
            },
            overdispersion = if (!is.null(diag$overdispersion_ratio)) {
              diag$overdispersion_ratio
            } else {
              NA
            },
            overdispersed = if (!is.null(diag$overdispersion_test)) {
              diag$overdispersion_test
            } else {
              NA
            }
          )
        }

        list(
          detailed = diagnostics,
          summary = summary_metrics
        )
      },
      deployment = "main",
      description = "Diagnostic summary for all GLMM models"
    ),
    # Shared metrics for Results and Discussion sections
    tar_target(
      shared_task_hierarchy,
      task_detailed_metrics |>
        dplyr::select(task_type, accuracy, accuracy_sd) |>
        dplyr::arrange(dplyr::desc(accuracy)) |>
        dplyr::mutate(
          rank = dplyr::row_number(),
          difficulty_level = dplyr::case_when(
            accuracy >= 90 ~ "High",
            accuracy >= 60 ~ "Moderate",
            accuracy >= 40 ~ "Moderate (with limitations)",
            TRUE ~ "Challenging"
          )
        ),
      deployment = "main",
      description = "accuracyと難易度レベルを含むタスクリスト。分類群の評価が最も難易度が易しく、脅威の特定が最も難易度が高い",
    ),
    tar_target(
      shared_model_performance,
      combined_metrics$metadata |>
        dplyr::group_by(model) |>
        dplyr::summarise(
          mean_accuracy = mean(accuracy, na.rm = TRUE),
          n_tasks = dplyr::n(),
          .groups = "drop"
        ) |>
        dplyr::arrange(dplyr::desc(mean_accuracy)) |>
        dplyr::mutate(
          model_clean = stringr::str_extract(model, "[^/]+$"),
          rank = dplyr::row_number()
        ),
      deployment = "main",
      description = "モデルごとの全タスクを通じた平均accuracyに基づく順位"
    ),
    tar_target(
      df_taxonomic_accuracy,
      calculate_actual_task_performance(
        df_merge_eval_result_and_metadata,
        "taxonomy"
      ) |>
        purrr::pluck("group_details") |>
        pointblank::row_count_match(17L),
      deployment = "main",
      description = "Taxonomic group accuracy calculated from evaluation data using multiple methods"
    ),
    tar_target(
      bootstrap_params,
      {
        n_boot <- 10000
        conf_level <- 0.95
        alpha_tail <- (1 - conf_level) / 2
        list(n_boot = n_boot, conf_level = conf_level, alpha_tail = alpha_tail)
      },
      deployment = "main"
    ),
    tar_target(
      df_taxonomic_accuracy_bootstrap,
      {
        set.seed(250918)

        taxonomy_samples <-
          df_merge_eval_result_and_metadata |>
          purrr::list_rbind() |>
          dplyr::filter(
            stringr::str_detect(task, "taxonomy"),
            !is.na(score_numeric)
          ) |>
          dplyr::group_by(
            sample_id,
            Kingdom,
            Phylum,
            Class,
            taxonomic_group,
            taxonomic_group2,
            taxonomic_group3,
            taxonomic_group4
          ) |>
          dplyr::summarise(
            mean_accuracy = mean(score_numeric, na.rm = TRUE),
            n_evaluations = dplyr::n(),
            .groups = "drop"
          ) |>
          dplyr::filter(n_evaluations >= 2)

        group_levels <- tibble::tibble(
          column = c(
            "taxonomic_group",
            "taxonomic_group2",
            "taxonomic_group3",
            "taxonomic_group4"
          ),
          level = c(
            "primary",
            "secondary",
            "tertiary",
            "quaternary"
          )
        )

        bootstrap_group <- function(data, group_name, level_label) {
          values <- stats::na.omit(data$mean_accuracy)
          n_species <- length(values)
          if (n_species == 0) {
            return(tibble::tibble())
          }

          boot_means <- replicate(
            bootstrap_params$n_boot,
            mean(sample(values, size = n_species, replace = TRUE), na.rm = TRUE)
          ) |>
            as.numeric()

          tibble::tibble(
            group = group_name,
            group_level = level_label,
            n_species = n_species,
            total_evaluations = sum(data$n_evaluations, na.rm = TRUE),
            empirical_mean = mean(values, na.rm = TRUE),
            bootstrap_mean = mean(boot_means, na.rm = TRUE),
            bootstrap_sd = stats::sd(boot_means, na.rm = TRUE),
            bootstrap_lower = stats::quantile(
              boot_means,
              probs = bootstrap_params$alpha_tail,
              names = FALSE,
              na.rm = TRUE
            ),
            bootstrap_upper = stats::quantile(
              boot_means,
              probs = 1 - bootstrap_params$alpha_tail,
              names = FALSE,
              na.rm = TRUE
            )
          ) |>
            dplyr::mutate(
              n_boot = bootstrap_params$n_boot,
              conf_level = bootstrap_params$conf_level
            )
        }

        dplyr::bind_rows(
          {
            d <-
              taxonomy_samples |>
              dplyr::filter(!is.na(taxonomic_group)) |>
              dplyr::mutate(group = taxonomic_group)

            d$group |>
              unique() |>
              purrr::map(
                \(x) {
                  bootstrap_group(
                    d |>
                      dplyr::filter(group == x),
                    x,
                    "primary"
                  )
                }
              ) |>
              purrr::list_rbind()
          },
          {
            d <-
              taxonomy_samples |>
              dplyr::filter(!is.na(taxonomic_group2)) |>
              dplyr::mutate(group = taxonomic_group2)
            d$group |>
              unique() |>
              purrr::map(
                \(x) {
                  bootstrap_group(
                    d |>
                      dplyr::filter(group == x),
                    x,
                    "secondary"
                  )
                }
              ) |>
              purrr::list_rbind()
          },
          {
            d <-
              taxonomy_samples |>
              dplyr::filter(!is.na(taxonomic_group3)) |>
              dplyr::mutate(group = taxonomic_group3)
            d$group |>
              unique() |>
              purrr::map(
                \(x) {
                  bootstrap_group(
                    d |>
                      dplyr::filter(group == x),
                    x,
                    "tertiary"
                  )
                }
              ) |>
              purrr::list_rbind()
          },
          {
            d <- taxonomy_samples |>
              dplyr::filter(!is.na(taxonomic_group4)) |>
              dplyr::mutate(group = taxonomic_group4)
            d$group |>
              unique() |>
              purrr::map(
                \(x) {
                  bootstrap_group(
                    d |>
                      dplyr::filter(group == x),
                    x,
                    "quaternary"
                  )
                }
              ) |>
              purrr::list_rbind()
          }
        ) |>
          dplyr::arrange(group_level, dplyr::desc(empirical_mean))
      },
      deployment = "main",
      description = "Bootstrap resampling (1,000 draws) for mean accuracy by taxonomic grouping"
    ),
    tar_target(
      df_taxonomic_accuracy_ci,
      {
        # Calculate z-score for the confidence level
        confidence_level <- 0.95
        alpha <- 1 - confidence_level
        z_score <- qnorm(1 - alpha / 2)

        # Add confidence intervals using the existing se_accuracy
        df_taxonomic_accuracy |>
          dplyr::mutate(
            # Lower and upper bounds using group-specific SE
            ci_lower = pmax(0, accuracy - z_score * se_accuracy),
            ci_upper = pmin(1, accuracy + z_score * se_accuracy),

            # CI half-width for reporting
            ci_half_width = z_score * se_accuracy,

            # Format for display
            accuracy_pct = round(accuracy * 100, 1),
            ci_lower_pct = round(ci_lower * 100, 1),
            ci_upper_pct = round(ci_upper * 100, 1),

            # Text representation
            ci_text = paste0(
              accuracy_pct,
              "% [",
              ci_lower_pct,
              "%, ",
              ci_upper_pct,
              "%]"
            )
          ) |>
          dplyr::arrange(dplyr::desc(accuracy))
      },
      deployment = "main"
    ),
    tar_target(
      df_model_taxonomic_accuracy,
      calculate_model_taxonomic_accuracy(
        df_merge_eval_result_and_metadata,
        "taxon"
      ),
      deployment = "main",
      description = "Model-specific taxonomic accuracy across all taxonomic group levels"
    ),
    tar_target(
      df_category_accuracy,
      calculate_actual_task_performance(
        df_merge_eval_result_and_metadata,
        "category"
      ) |>
        purrr::pluck("group_details") |>
        pointblank::row_count_match(17L),
      deployment = "main"
    ),
    tar_target(
      df_location_accuracy,
      calculate_actual_task_performance(
        df_merge_eval_result_and_metadata,
        "location"
      ) |>
        purrr::pluck("group_details") |>
        pointblank::row_count_match(17L),
      deployment = "main"
    ),
    tar_target(
      df_threats_accuracy,
      calculate_actual_task_performance(
        df_merge_eval_result_and_metadata,
        "threats"
      ) |>
        purrr::pluck("group_details") |>
        pointblank::row_count_match(16L),
      deployment = "main",
      description = "他のタスクより1分類群少ない"
    ),
    tar_target(
      statistical_analysis_no_chromista,
      {
        # Run comprehensive statistical analyses excluding Chromista
        generate_statistical_report(
          df_taxonomic_accuracy,
          output_dir = NULL
        )
      },
      deployment = "main",
      description = "GLMM, multiple comparisons, bootstrap CI, sensitivity analysis (excluding Chromista)"
    ),
    tar_target(
      glmm_taxonomic_results,
      statistical_analysis_no_chromista$glmm,
      deployment = "main",
      description = "GLMM results for taxonomic group comparisons (excluding Chromista)"
    ),
    tar_target(
      effect_size_comparisons,
      statistical_analysis_no_chromista$comparisons,
      deployment = "main",
      description = "Multiple comparisons with Cohen's d and Cliff's delta effect sizes"
    ),
    tar_target(
      bootstrap_ci_no_chromista,
      statistical_analysis_no_chromista$bootstrap,
      deployment = "main",
      description = "Bootstrap confidence intervals (BCa, percentile, basic) for taxonomic groups"
    ),
    tar_target(
      sensitivity_analysis_results,
      statistical_analysis_no_chromista$sensitivity,
      deployment = "main",
      description = "Leave-one-model-out, sample size, task variant, and trimmed mean sensitivity analyses"
    ),
    tar_target(
      statistical_summary_tables,
      create_summary_table(statistical_analysis_no_chromista),
      deployment = "main",
      description = "Summary tables of all statistical analyses"
    ),
    tar_target(
      shared_taxonomic_performance,
      {
        # Combine accuracy data with sample sizes from taxonomic composition
        accuracy_data <- df_taxonomic_accuracy
        composition <- taxonomic_composition_summary

        # Create the performance summary structure
        performance_summary <-
          accuracy_data |>
          dplyr::select(group = taxonomic_group, accuracy) |>
          tidyr::pivot_wider(
            names_from = group,
            values_from = accuracy,
            names_glue = "{group}_accuracy"
          ) |>
          as.list()

        # Add sample sizes from composition data
        if (!is.null(composition)) {
          major_groups <- composition$major_groups

          performance_summary$animals_n <- major_groups$n_species[
            major_groups$group == "Animals"
          ]
          performance_summary$plants_n <- major_groups$n_species[
            major_groups$group == "Plants"
          ]
          performance_summary$fungi_n <- major_groups$n_species[
            major_groups$group == "Fungi"
          ]
          performance_summary$chromista_n <- major_groups$n_species[
            major_groups$group == "Chromista"
          ]

          sub_groups1 <- composition$sub_groups1

          performance_summary$vertebrates_n <- sub_groups1$n_species[
            sub_groups1$group == "Vertebrates"
          ]
          performance_summary$invertebrates_n <- sub_groups1$n_species[
            sub_groups1$group == "Invertebrates"
          ]

          sub_groups2 <- composition$sub_groups2

          performance_summary$mammals_n <- sub_groups2$n_species[
            sub_groups2$group == "Mammals"
          ]
          performance_summary$birds_n <- sub_groups2$n_species[
            sub_groups2$group == "Birds"
          ]
          performance_summary$reptiles_n <- sub_groups2$n_species[
            sub_groups2$group == "Reptiles"
          ]
          performance_summary$amphibians_n <- sub_groups2$n_species[
            sub_groups2$group == "Amphibians"
          ]
          performance_summary$fishes_n <- sub_groups2$n_species[
            sub_groups2$group == "Fishes"
          ]
        }

        # Add statistical test for vertebrates vs invertebrates
        # Calculate actual p-value using bootstrap-based approach
        vert_accuracy <- performance_summary$vertebrates_accuracy
        invert_accuracy <- performance_summary$invertebrates_accuracy

        if (
          !is.null(vert_accuracy) &&
            !is.null(invert_accuracy) &&
            !is.null(df_taxonomic_accuracy_bootstrap)
        ) {
          # Find vertebrates and invertebrates in bootstrap results
          vert_boot <- df_taxonomic_accuracy_bootstrap |>
            dplyr::filter(group == "vertebrates")
          invert_boot <- df_taxonomic_accuracy_bootstrap |>
            dplyr::filter(group == "invertebrates")

          if (nrow(vert_boot) > 0 && nrow(invert_boot) > 0) {
            # Calculate p-value based on bootstrap confidence intervals
            # Using the normal approximation method for CI-based p-value estimation

            # Calculate the observed difference
            obs_diff <- vert_boot$empirical_mean[1] -
              invert_boot$empirical_mean[1]

            # Calculate standard error from bootstrap standard deviations
            se_diff <- sqrt(
              vert_boot$bootstrap_sd[1]^2 + invert_boot$bootstrap_sd[1]^2
            )

            # Calculate z-score
            z_score <- obs_diff / se_diff

            # Calculate two-tailed p-value
            performance_summary$vertebrates_invertebrates_p_value <-
              2 * stats::pnorm(-abs(z_score))

            # Store additional test statistics
            performance_summary$vertebrates_invertebrates_z_score <- z_score
            performance_summary$vertebrates_invertebrates_se <- se_diff
            performance_summary$vertebrates_invertebrates_test_method <- "Bootstrap-based z-test"
          } else {
            performance_summary$vertebrates_invertebrates_p_value <- NA_real_
            performance_summary$vertebrates_invertebrates_test_method <- "Insufficient data"
          }

          performance_summary$vertebrates_invertebrates_diff <-
            (vert_accuracy - invert_accuracy) * 100
        } else {
          performance_summary$vertebrates_invertebrates_p_value <- NA_real_
          performance_summary$vertebrates_invertebrates_diff <- NA_real_
          performance_summary$vertebrates_invertebrates_test_method <- "Data unavailable"
        }

        # Add metadata
        performance_summary$data_source <- "Evaluation results analysis (2022-2023)"
        performance_summary$n_models <- length(unique(
          combined_metrics$metadata$model
        ))
        performance_summary$n_tasks <- nrow(df_task)
        performance_summary$bootstrap_summary <- df_taxonomic_accuracy_bootstrap

        performance_summary
      },
      deployment = "main",
      description = "Taxonomic group performance metrics with proper data structure"
    ),
    tar_target(
      shared_error_patterns,
      combined_metrics$summary |>
        purrr::list_rbind(names_to = "task_type") |>
        dplyr::group_by(task_type) |>
        dplyr::summarise(
          mean_precision = mean(
            mean_precision,
            na.rm = TRUE
          ),
          mean_recall = mean(
            mean_recall,
            na.rm = TRUE
          ),
          mean_hallucination = mean(mean_hallucination_rate, na.rm = TRUE),
          mean_category_distance = mean(mean_category_distance, na.rm = TRUE),
          .groups = "drop"
        ),
      deployment = "main",
      description = "Error pattern metrics shared between sections"
    ),
    tar_target(
      shared_best_worst_tasks,
      {
        summary_metrics <-
          task_detailed_metrics |>
          dplyr::arrange(dplyr::desc(accuracy))

        list(
          best_task = summary_metrics$task_type[1],
          best_accuracy = summary_metrics$accuracy[1],
          best_accuracy_sd = summary_metrics$accuracy_sd[1],
          worst_task = summary_metrics$task_type[nrow(summary_metrics)],
          worst_accuracy = summary_metrics$accuracy[nrow(summary_metrics)],
          worst_accuracy_sd = summary_metrics$accuracy_sd[nrow(summary_metrics)]
        )
      },
      deployment = "main",
      description = "Best and worst performing tasks for inline references"
    ),
    tar_target(
      shared_taxonomy_metrics,
      {
        taxonomy_multiple <-
          task_detailed_metrics |>
          dplyr::filter(stringr::str_detect(task_type, "taxon_multiple")) |>
          pointblank::row_count_match(1L)
        taxonomy_random <-
          task_detailed_metrics |>
          dplyr::filter(stringr::str_detect(task_type, "taxon_random")) |>
          pointblank::row_count_match(1L)

        list(
          multiple_exact_match = taxonomy_multiple$exact_match[1],
          random_exact_match = taxonomy_random$exact_match[1],
          combined_exact_match = mean(
            c(taxonomy_multiple$exact_match, taxonomy_random$exact_match),
            na.rm = TRUE
          ),
          multiple_accuracy = taxonomy_multiple$accuracy[1],
          random_accuracy = taxonomy_random$accuracy[1],
          combined_accuracy = mean(
            c(taxonomy_multiple$accuracy, taxonomy_random$accuracy),
            na.rm = TRUE
          ),
          combined_accuracy_sd = mean(
            c(taxonomy_multiple$accuracy_sd[1], taxonomy_random$accuracy_sd[1]),
            na.rm = TRUE
          )
        )
      },
      deployment = "main",
      description = "Taxonomy task metrics for inline references"
    ),
    tar_target(
      shared_threat_metrics,
      {
        threat_data <-
          task_detailed_metrics |>
          dplyr::filter(task_type == "threat") |>
          pointblank::row_count_match(1L)

        list(
          exact_match = threat_data$exact_match[1],
          accuracy = threat_data$accuracy[1],
          accuracy_sd = threat_data$accuracy_sd[1],
          partial_pct = threat_data$partial_pct[1],
          precision = threat_data$precision_mean[1],
          recall = threat_data$recall_mean[1],
          hallucination = threat_data$hallucination_mean[1] # Already correct value (1.66)
        )
      },
      deployment = "main",
      description = "Threat identification metrics for inline references"
    ),
    tar_target(
      shared_geo_metrics,
      {
        geo_data <-
          task_detailed_metrics |>
          dplyr::filter(task_type == "location") |>
          pointblank::row_count_match(1L)

        list(
          exact_match = geo_data$exact_match[1],
          accuracy = geo_data$accuracy[1],
          accuracy_sd = geo_data$accuracy_sd[1],
          precision = geo_data$precision_mean[1],
          recall = geo_data$recall_mean[1],
          # Fix F1 calculation: use correct formula instead of erroneous value
          f1 = 2 *
            geo_data$precision_mean[1] *
            geo_data$recall_mean[1] /
            (geo_data$precision_mean[1] + geo_data$recall_mean[1]),
          hallucination = geo_data$hallucination_mean[1]
        )
      },
      deployment = "main",
      description = "Geographic distribution metrics for inline references"
    ),
    tar_target(
      shared_redlist_metrics,
      {
        redlist_data <-
          task_detailed_metrics |>
          dplyr::filter(task_type == "category") |>
          pointblank::row_count_match(1L)

        list(
          accuracy = redlist_data$accuracy[1],
          accuracy_sd = redlist_data$accuracy_sd[1],
          category_distance = redlist_data$category_distance_mean[1]
        )
      },
      deployment = "main",
      description = "Red List category metrics for inline references"
    ),
    tar_target(
      shared_model_accuracies,
      {
        model_perf <- shared_model_performance

        {
          # Calculate overall mean as conservative fallback for missing models
          overall_mean <- mean(model_perf$mean_accuracy, na.rm = TRUE)

          list(
            claude = model_perf |>
              dplyr::filter(stringr::str_detect(
                model_clean,
                "[Cc]laude|[Ss]onnet"
              )) |>
              dplyr::pull(mean_accuracy) |>
              dplyr::first() %||%
              overall_mean,
            gpt = model_perf |>
              dplyr::filter(stringr::str_detect(model_clean, "gpt|GPT")) |>
              dplyr::pull(mean_accuracy) |>
              dplyr::first() %||%
              overall_mean,
            grok = model_perf |>
              dplyr::filter(stringr::str_detect(model_clean, "[Gg]rok")) |>
              dplyr::pull(mean_accuracy) |>
              dplyr::first() %||%
              overall_mean,
            llama = model_perf |>
              dplyr::filter(stringr::str_detect(model_clean, "[Ll]lama")) |>
              dplyr::pull(mean_accuracy) |>
              dplyr::first() %||%
              overall_mean,
            gemma = model_perf |>
              dplyr::filter(stringr::str_detect(model_clean, "[Gg]emma")) |>
              dplyr::pull(mean_accuracy) |>
              dplyr::first() %||%
              overall_mean
          )
        }
      },
      deployment = "main",
      description = "Individual model accuracies for inline references"
    ),
    tar_target(
      cv_stats,
      list(
        taxonomy = {
          tax_mult_acc <- combined_metrics$summary$taxon_multiple$accuracy_rate *
            100
          tax_rand_acc <- combined_metrics$summary$taxon_random$accuracy_rate *
            100
          all_tax_acc <- c(tax_mult_acc, tax_rand_acc)
          sd(all_tax_acc, na.rm = TRUE) / mean(all_tax_acc, na.rm = TRUE) * 100
        },
        geographic = {
          geo_acc <- combined_metrics$summary$location$accuracy_rate * 100
          sd(geo_acc, na.rm = TRUE) / mean(geo_acc, na.rm = TRUE) * 100
        },
        threat = {
          threat_acc <- combined_metrics$summary$threat$accuracy_rate * 100
          sd(threat_acc, na.rm = TRUE) / mean(threat_acc, na.rm = TRUE) * 100
        },
        redlist = {
          cat_acc <- combined_metrics$summary$category$accuracy_rate * 100
          sd(cat_acc, na.rm = TRUE) / mean(cat_acc, na.rm = TRUE) * 100
        }
      ),
      deployment = "main",
      description = "Coefficient of Variation values (calculate from combined_metrics)"
    ),
    tar_target(
      model_cv_stats,
      {
        # Calculate CV for each model across all tasks
        models <- combined_metrics$summary$taxon_multiple$model
        model_cvs <- list()

        for (model in models) {
          model_accuracies <- c()
          # Collect accuracies across all tasks for this model
          for (task in names(combined_metrics$summary)) {
            task_data <- combined_metrics$summary[[task]]
            if (model %in% task_data$model) {
              acc <- task_data$accuracy_rate[task_data$model == model] * 100
              model_accuracies <- c(model_accuracies, acc)
            }
          }
          if (length(model_accuracies) > 1) {
            cv_value <- sd(model_accuracies, na.rm = TRUE) /
              mean(model_accuracies, na.rm = TRUE) *
              100
            # Extract model name from path
            model_short <- dplyr::case_when(
              grepl("gemma", model) ~ "gemma",
              grepl("claude", model) ~ "claude",
              grepl("llama", model) ~ "llama",
              grepl("gpt", model) ~ "gpt",
              grepl("grok", model) ~ "grok",
              TRUE ~ model
            )
            model_cvs[[model_short]] <- cv_value
          }
        }
        model_cvs
      },
      deployment = "main",
      description = "Model-specific CV values (calculate across tasks for each model)"
    ),
    tar_target(
      model_agreement_stats,
      {
        task_sds <- numeric()
        for (task in names(combined_metrics$summary)) {
          if (!is.null(combined_metrics$summary[[task]]$accuracy_rate)) {
            task_acc <- combined_metrics$summary[[task]]$accuracy_rate * 100
            if (length(task_acc) > 1) {
              task_sds <- c(task_sds, sd(task_acc, na.rm = TRUE))
            }
          }
        }

        if (length(task_sds) > 0) {
          high_consensus_pct <- round(
            sum(task_sds < 5, na.rm = TRUE) / length(task_sds) * 100,
            0
          )
          variable_performance_pct <- round(
            sum(task_sds >= 5, na.rm = TRUE) / length(task_sds) * 100,
            0
          )
        }
        list(
          high_consensus = high_consensus_pct,
          variable = variable_performance_pct
        )
      },
      deployment = "main",
      description = "Model agreement patterns (from model variance in combined_metrics)"
    )
  )

tgt_figures <-
  list(
    tar_target(
      alluvial_plot,
      df_task2_alluvial |>
        ggplot(aes(axis1 = target, axis2 = predicted)) +
        geom_alluvium(
          aes(fill = threat_level_from),
          alpha = 0.7,
          width = 1 / 4
        ) +
        geom_stratum(alpha = 0.4, width = 1 / 4, color = "grey50", size = 0.5) +
        geom_text(
          stat = "stratum",
          aes(label = after_stat(stratum)),
          size = 3.5,
          fontface = "bold"
        ) +
        scale_x_discrete(
          limits = c("Target Category", "Predicted Category"),
          expand = c(0.05, 0.05)
        ) +
        scale_fill_manual(
          values = c(
            "Extinct" = "#000000",
            "Threatened" = "#E53935",
            "Not Threatened" = "#43A047",
            "Insufficient Data" = "#9E9E9E"
          )
        ) +
        labs(
          title = "IUCN Red List Category Prediction Flows",
          subtitle = glue::glue("Adjacent category predictions (", "\u00b1", "1 position from target)"),
          caption = "Flow thickness represents number of prediction cases"
        ) +
        theme_minimal() +
        theme(
          axis.ticks = element_blank(),
          axis.text.y = element_blank(),
          panel.grid = element_blank(),
          plot.title = element_text(size = 14, face = "bold"),
          plot.subtitle = element_text(size = 11),
          legend.position = "bottom",
          legend.title = element_blank()
        ),
      deployment = "main",
      packages = c("ggplot2", "ggalluvial")
    )
  )

list(
  tgt_setup,
  tgt_iucn_redlist_sp,
  tgt_iucn_question,
  tgt_inspect,
  tgt_task2_partial_scoring,
  tgt_summary_stats,
  tgt_glmm_analysis,
  tgt_figures
)
# targets::tar_make()
