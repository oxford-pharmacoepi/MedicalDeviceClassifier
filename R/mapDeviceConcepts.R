#' Map free-text medical device names to standard OMOP concept IDs
#'
#' @description
#' Queries a \pkg{ragnar} vector store of standard OMOP Device concepts to map
#' each `device_name` in `data` to a single standard OMOP `concept_id`.
#'
#' * Any device name with a top retrieval hit within `maxCosineDistance` and
#'   separated from the second-best unique concept by at least
#'   `minCosineMargin` is mapped automatically.
#' * For all remaining device names without an automatic match:
#'   - When `chat` is `NULL`, they are mapped to `0L`.
#'   - When an \pkg{ellmer} `Chat` object is supplied and `expandQueries` is
#'     `TRUE`, the LLM first translates brand names or abbreviations into a
#'     generic clinical device description (flagging non-devices directly as
#'     `0L`), retrieves candidates using vector similarity search (plus top
#'     BM25 lexical hits) on that description—replacing noisy Pass 1 raw-term
#'     candidates—and selects the best branch `concept_id` (or `0L`) in Hop 1.
#'   - When `cdm` is also supplied and Hop 1 selects a non-zero concept that
#'     has standard OMOP Device descendants (1-2 hierarchy levels below), a
#'     coarse-to-fine Hop 2 zoom call lets the LLM either keep the Hop 1
#'     parent or refine to the single most accurate descendant.
#'
#' @param data A `data.frame` or `tibble` containing a `device_name` column
#'   which will be used to map devices.
#' @param store A `RagnarStore` object created by [buildDeviceConceptStore()]
#'   or opened via [ragnar::ragnar_store_connect()].
#' @param chat Optional \pkg{ellmer} `Chat` object (such as from
#'   `ellmer::chat_openai(model = "gpt-4o-mini")` or
#'   `ellmer::chat_ollama(model = "qwen2.5:7b", api_args = list(temperature = 0))`)
#'   used to review any device names not automatically matched within
#'   `maxCosineDistance`. Defaults to `NULL` (retrieval-only).
#' @param cdm Optional OMOP CDM reference (e.g. a `cdm_reference` object or
#'   named list containing `concept` and `concept_ancestor` tables). When
#'   supplied, enables coarse-to-fine Hop 2 hierarchical zoom into up to
#'   `maxDescendants` standard Device descendants of the Hop 1 selection.
#'   Defaults to `NULL`.
#' @param maxCosineDistance Numeric. Maximum `cosine_distance` required for an
#'   automatic match (lower is stricter). Defaults to `0.10`.
#' @param minCosineMargin Numeric. Minimum `cosine_distance` gap required
#'   between the top unique candidate and the runner-up for an automatic match.
#'   Close ties are routed to the LLM. Defaults to `0.03`.
#' @param topK Integer. Maximum number of unique candidate concepts to retrieve
#'   per search pass (raw term and, if enabled, expanded description) for LLM
#'   review. Defaults to `10L`.
#' @param maxDescendants Integer. Maximum number of relevance-ranked standard
#'   OMOP Device descendant concepts (1-2 hierarchy levels below the Hop 1
#'   selection) to evaluate during Hop 2 hierarchical zoom when `cdm` is
#'   provided. Set to `0L` to disable hierarchical zoom. Defaults to `15L`.
#' @param expandQueries Logical. If `TRUE` (default) and `chat` is provided,
#'   uses `chat` to generate a generic clinical description for unmatched terms
#'   and runs a second retrieval pass before final selection.
#' @param maxRetries Integer. Maximum number of LLM attempts per step before
#'   falling back. Defaults to `3L`.
#'
#' @return A `tibble` with the original rows and columns of `data`, plus:
#'   \itemize{
#'     \item `concept_id`: Integer standard OMOP `concept_id` (`0L` if unmapped
#'       or no confident match is found).
#'   }
#'
#' @examples
#' \dontrun{
#' library(dplyr)
#' library(ellmer)
#'
#' devices <- tibble(
#'   device_id = 1:3,
#'   device_name = c(
#'     "Medtronic Micra AV",
#'     "drug-eluting coronary stent",
#'     "Diprobase cream"
#'   )
#' )
#'
#' local_chat <- chat_ollama(
#'   model = "qwen2.5:7b",
#'   api_args = list(temperature = 0)
#' )
#'
#' res <- mapDeviceConcepts(
#'   data = devices,
#'   store = store,
#'   chat = local_chat,
#'   cdm = cdm,
#'   maxCosineDistance = 0.10,
#'   maxDescendants = 15L,
#'   expandQueries = TRUE
#' )
#' }
#' @importFrom rlang .data
#' @export
mapDeviceConcepts <- function(data,
                              store,
                              chat = NULL,
                              cdm = NULL,
                              maxCosineDistance = 0.10,
                              minCosineMargin = 0.03,
                              topK = 10L,
                              maxDescendants = 15L,
                              expandQueries = TRUE,
                              maxRetries = 3L) {
  if (!is.data.frame(data) || !"device_name" %in% names(data)) {
    cli::cli_abort(
      "{.arg data} must be a data.frame or tibble containing a {.col device_name} column."
    )
  }

  if ("concept_id" %in% names(data)) {
    cli::cli_abort(
      "{.arg data} already contains output column {.col concept_id}. Rename or remove it before mapping."
    )
  }

  if (!inherits(store, c("ragnar::RagnarStore", "RagnarStore"))) {
    cli::cli_abort(
      "{.arg store} must be a {.cls RagnarStore} object created by {.fn buildDeviceConceptStore} or {.fn ragnar::ragnar_store_connect}."
    )
  }

  if (!is.null(chat) && !inherits(chat, "Chat")) {
    cli::cli_abort(c(
      "{.arg chat} must be {.val NULL} or an {.pkg ellmer} {.cls Chat} object.",
      "i" = "Create one with e.g. {.code ellmer::chat_ollama(model = \"qwen2.5:7b\")}."
    ))
  }

  if (!is.null(cdm)) {
    has_tables <- all(c("concept", "concept_ancestor") %in% names(cdm))
    if (!has_tables) {
      cli::cli_abort(
        "{.arg cdm} must contain {.field concept} and {.field concept_ancestor} tables."
      )
    }
  }

  if (!is.numeric(maxCosineDistance) || length(maxCosineDistance) != 1L ||
      is.na(maxCosineDistance) || maxCosineDistance < 0) {
    cli::cli_abort("{.arg maxCosineDistance} must be a single non-negative number.")
  }

  if (!is.numeric(minCosineMargin) || length(minCosineMargin) != 1L ||
      is.na(minCosineMargin) || minCosineMargin < 0) {
    cli::cli_abort("{.arg minCosineMargin} must be a single non-negative number.")
  }

  topK <- as.integer(topK)
  if (length(topK) != 1L || is.na(topK) || topK < 1L) {
    cli::cli_abort("{.arg topK} must be a single positive integer.")
  }

  maxDescendants <- as.integer(maxDescendants)
  if (length(maxDescendants) != 1L || is.na(maxDescendants) || maxDescendants < 0L) {
    cli::cli_abort("{.arg maxDescendants} must be a single non-negative integer.")
  }

  if (!is.logical(expandQueries) || length(expandQueries) != 1L || is.na(expandQueries)) {
    cli::cli_abort("{.arg expandQueries} must be {.val TRUE} or {.val FALSE}.")
  }

  maxRetries <- as.integer(maxRetries)
  if (length(maxRetries) != 1L || is.na(maxRetries) || maxRetries < 1L) {
    cli::cli_abort("{.arg maxRetries} must be a single positive integer.")
  }

  normalize_dedup_key <- function(x) {
    base <- x |>
      stringr::str_remove_all("[\u00AE\u2122\u00A9]") |>
      stringr::str_squish() |>
      tolower()

    cleaned <- base |>
      # Labeled dimensions: "Dia. 15 mm", "L. 80 mm", "Diameter 28mm", "Size 13x16mm"
      stringr::str_remove_all(
        "\\b(?:diameter|dia\\.?|length|len\\.?|l\\.|size|width|height)\\s*[:=]?\\s*[\u00F8]?\\d+(?:\\.\\d+)?(?:\\s*[x\u00D7-]\\s*\\d+(?:\\.\\d+)?)?\\s*(?:mm|cm|m|in|fr|ch|ga)?\\b"
      ) |>
      # Multi-dimensional measurements: "4.5 x 45mm", "Ø3.5x18 mm", "2.3mm x 24mm", "8.0 x 90mm"
      stringr::str_remove_all(
        "(?:[\u00F8]|\\b)\\d+(?:\\.\\d+)?\\s*(?:mm|cm|m|in|fr|ch|ga)?\\s*[x\u00D7]\\s*\\d+(?:\\.\\d+)?\\s*(?:mm|cm|m|in|fr|ch|ga)?\\b"
      ) |>
      # Signed diopters & offsets: "+21.00D", "+6.00D", "+24.00", "-2.5D", "+5"
      stringr::str_remove_all(
        "(?<!\\w)[+-]\\d+(?:\\.\\d+)?\\s*d?(?!\\w)"
      ) |>
      # Angles & inch marks: "0°", "0-20°", "40°", '9"'
      stringr::str_remove_all(
        "\\b\\d+(?:\\.\\d+)?(?:\\s*-\\s*\\d+(?:\\.\\d+)?)?\\s*(?:\u00B0|\")"
      ) |>
      # Standalone measurements with units: "10.50mm", "150mm", "2.9 mm", "7 cm", "26-36mm"
      stringr::str_remove_all(
        "(?:[\u00F8]|\\b)\\d+(?:\\.\\d+)?(?:\\s*-\\s*\\d+(?:\\.\\d+)?)?\\s*(?:mm|cm|ml|cc|mg|kg|fr|ch|ga|deg)\\b"
      ) |>
      # Clean up empty parentheses and trailing separators left behind
      stringr::str_remove_all("\\(\\s*\\)") |>
      stringr::str_replace_all("\\s*[,;]\\s*(?=[,;]|$)", "") |>
      stringr::str_squish() |>
      stringr::str_remove_all("\\s*[,;:\\-]+$") |>
      stringr::str_squish()

    ifelse(nzchar(cleaned), cleaned, base)
  }

  strip_retrieval_noise <- function(x) {
    legal_suffixes <- paste0(
      "\\b(",
      "incorporated|corporation|limited|company|inc|llc|ltd|corp|co|gmbh|",
      "s\\.?p\\.?a\\.?|s[\u00E0a]rl|b\\.?v\\.?|a\\.?g\\.?|plc|s\\.?a\\.?",
      ")\\b\\.?"
    )
    cleaned <- x |>
      stringr::str_remove_all("[\u00AE\u2122\u00A9]") |>
      stringr::str_replace_all(stringr::regex(legal_suffixes, ignore_case = TRUE), " ") |>
      stringr::str_replace_all("[,;]+", " ") |>
      stringr::str_squish()
    ifelse(nzchar(cleaned), cleaned, x)
  }

  work_df <- dplyr::as_tibble(data) |>
    dplyr::mutate(
      ..clean_device_name.. = stringr::str_squish(as.character(.data$device_name)),
      ..dedup_key.. = normalize_dedup_key(.data$..clean_device_name..)
    )

  unique_terms <- work_df |>
    dplyr::filter(!is.na(.data$..dedup_key..), .data$..dedup_key.. != "") |>
    dplyr::distinct(.data$..dedup_key.., .keep_all = TRUE) |>
    dplyr::transmute(
      ..dedup_key.. = .data$..dedup_key..,
      ..clean_device_name.. = .data$..clean_device_name..,
      ..retrieval_query.. = strip_retrieval_noise(.data$..clean_device_name..)
    )

  n_total <- nrow(work_df)
  n_unique <- nrow(unique_terms)

  if (n_unique == 0L) {
    cli::cli_alert_warning(
      "No non-empty {.col device_name} values found in {.arg data}. Returning {.val 0L} for {.col concept_id}."
    )
    return(
      work_df |>
        dplyr::select(-"..clean_device_name..", -"..dedup_key..") |>
        dplyr::mutate(concept_id = 0L)
    )
  }

  empty_cands <- tibble::tibble(
    concept_id = integer(),
    cosine_distance = numeric(),
    bm25 = numeric(),
    text = character(),
    vocabulary_id = character()
  )

  standardize_cands <- function(res) {
    if (!is.data.frame(res) || nrow(res) == 0L || !"concept_id" %in% names(res)) {
      return(empty_cands)
    }
    if (!"cosine_distance" %in% names(res)) {
      res$cosine_distance <- NA_real_
    }
    if (!"bm25" %in% names(res)) {
      res$bm25 <- NA_real_
    }
    if (!"text" %in% names(res)) {
      res$text <- NA_character_
    }
    if (!"vocabulary_id" %in% names(res)) {
      res$vocabulary_id <- NA_character_
    }

    res <- res |>
      dplyr::filter(!is.na(.data$concept_id)) |>
      dplyr::mutate(
        concept_id = as.integer(.data$concept_id),
        cosine_distance = as.numeric(.data$cosine_distance),
        bm25 = as.numeric(.data$bm25),
        text = as.character(.data$text),
        vocabulary_id = as.character(.data$vocabulary_id)
      )

    if (nrow(res) == 0L) {
      return(empty_cands)
    }
    res
  }

  # Pass 1 retrieval: hybrid RRF (supports cosine_distance auto-accept + fallback)
  retrieve_candidates <- function(text, k) {
    res <- standardize_cands(
      ragnar::ragnar_retrieve(store, text = text, top_k = k * 3L)
    )
    if (nrow(res) == 0L) {
      return(empty_cands)
    }

    res |>
      dplyr::mutate(
        ..rank_vec.. = dplyr::if_else(
          is.na(.data$cosine_distance),
          Inf,
          as.numeric(dplyr::min_rank(.data$cosine_distance))
        ),
        ..rank_bm25.. = dplyr::if_else(
          is.na(.data$bm25),
          Inf,
          as.numeric(dplyr::min_rank(dplyr::desc(.data$bm25)))
        ),
        ..rrf.. = (1 / (60 + .data$..rank_vec..)) + (1 / (60 + .data$..rank_bm25..))
      ) |>
      dplyr::arrange(
        dplyr::desc(.data$..rrf..),
        .data$cosine_distance,
        dplyr::desc(.data$bm25)
      ) |>
      dplyr::distinct(.data$concept_id, .keep_all = TRUE) |>
      dplyr::slice_head(n = k) |>
      dplyr::select(-"..rank_vec..", -"..rank_bm25..", -"..rrf..")
  }

  # Pass 2 retrieval: VSS-first (topK) + top lexical BM25 hits without RRF dilution
  retrieve_expanded_candidates <- function(text, k, bm25_k = 3L) {
    vss_res <- tryCatch(
      ragnar::ragnar_retrieve_vss(store, text = text, top_k = k * 3L),
      error = function(e) empty_cands
    ) |>
      standardize_cands()

    if (nrow(vss_res) > 0L) {
      vss_res <- vss_res |>
        dplyr::arrange(.data$cosine_distance) |>
        dplyr::distinct(.data$concept_id, .keep_all = TRUE) |>
        dplyr::slice_head(n = k)
    }

    bm25_res <- empty_cands
    if (bm25_k > 0L) {
      bm25_res <- tryCatch(
        ragnar::ragnar_retrieve_bm25(store, text = text, top_k = bm25_k * 3L),
        error = function(e) empty_cands
      ) |>
        standardize_cands()

      if (nrow(bm25_res) > 0L) {
        bm25_res <- bm25_res |>
          dplyr::arrange(dplyr::desc(.data$bm25)) |>
          dplyr::distinct(.data$concept_id, .keep_all = TRUE) |>
          dplyr::filter(!(.data$concept_id %in% vss_res$concept_id)) |>
          dplyr::slice_head(n = bm25_k)
      }
    }

    dplyr::bind_rows(vss_res, bm25_res)
  }

  # Coarse-to-Fine Hop 2 helper: fetch 1-2 hop standard Device descendants of the
  # chosen Hop 1 concept and rank by lexical token overlap with query_text
  # (eliminating alphabetical truncation on high-fanout parents).
  descendant_cache <- new.env(parent = emptyenv())
  stop_tokens <- c("the", "and", "for", "with", "from", "system", "device", "use")

  tokenize_clinical <- function(txt) {
    toks <- unlist(stringr::str_extract_all(tolower(dplyr::coalesce(txt, "")), "[a-z0-9]{3,}"))
    unique(setdiff(toks, stop_tokens))
  }

  fetch_zoom_descendants <- function(parent_id, query_text, max_n = maxDescendants) {
    if (is.null(cdm) || max_n <= 0L || is.na(parent_id) || parent_id == 0L) {
      return(tibble::tibble())
    }

    parent_id <- as.integer(parent_id)
    parent_key <- as.character(parent_id)

    if (!exists(parent_key, envir = descendant_cache, inherits = FALSE)) {
      fetched <- cdm$concept_ancestor |>
        dplyr::filter(
          .data$ancestor_concept_id == !!parent_id,
          .data$min_levels_of_separation >= 1L,
          .data$min_levels_of_separation <= 2L
        ) |>
        dplyr::inner_join(
          cdm$concept |>
            dplyr::filter(
              .data$domain_id == "Device",
              .data$standard_concept == "S"
            ) |>
            dplyr::select(
              descendant_concept_id = "concept_id",
              standard_concept_name = "concept_name",
              "vocabulary_id"
            ),
          by = "descendant_concept_id"
        ) |>
        dplyr::inner_join(
          cdm$concept |>
            dplyr::select(
              ancestor_concept_id = "concept_id",
              parent_name = "concept_name"
            ),
          by = "ancestor_concept_id"
        ) |>
        dplyr::collect() |>
        dplyr::mutate(
          concept_id = as.integer(.data$descendant_concept_id),
          standard_concept_name = as.character(.data$standard_concept_name),
          vocabulary_id = as.character(.data$vocabulary_id),
          parent_name = as.character(.data$parent_name),
          min_levels_of_separation = as.integer(.data$min_levels_of_separation)
        ) |>
        dplyr::distinct(.data$concept_id, .keep_all = TRUE)

      assign(parent_key, fetched, envir = descendant_cache)
    }

    desc_tbl <- get(parent_key, envir = descendant_cache, inherits = FALSE)
    if (nrow(desc_tbl) == 0L) {
      return(tibble::tibble())
    }

    if (nrow(desc_tbl) <= max_n) {
      return(
        dplyr::arrange(
          desc_tbl,
          .data$min_levels_of_separation,
          .data$standard_concept_name
        )
      )
    }

    q_tokens <- tokenize_clinical(query_text)
    overlap_scores <- vapply(desc_tbl$standard_concept_name, \(nm) {
      if (length(q_tokens) == 0L) return(0)
      c_tokens <- tokenize_clinical(nm)
      if (length(c_tokens) == 0L) return(0)
      n_hit <- sum(q_tokens %in% c_tokens)
      n_hit + (n_hit / length(c_tokens))
    }, numeric(1L))

    desc_tbl |>
      dplyr::mutate(..rel_score.. = overlap_scores) |>
      dplyr::arrange(
        dplyr::desc(.data$..rel_score..),
        .data$min_levels_of_separation,
        .data$standard_concept_name
      ) |>
      dplyr::slice_head(n = max_n) |>
      dplyr::select(-"..rel_score..")
  }

  cli::cli_alert_info(
    "Retrieving candidates for {.val {n_unique}} unique concept{?s} across {.val {n_total}} row{?s}."
  )

  raw_candidates <- unique_terms |>
    dplyr::mutate(
      cands = purrr::map(.data$..retrieval_query.., \(x) retrieve_candidates(x, k = topK))
    )

  auto_accepted <- raw_candidates |>
    dplyr::select("..dedup_key..", "cands") |>
    tidyr::unnest("cands") |>
    dplyr::filter(!is.na(.data$cosine_distance)) |>
    dplyr::arrange(.data$..dedup_key.., .data$cosine_distance) |>
    dplyr::summarise(
      concept_id = as.integer(.data$concept_id[[1L]]),
      first_dist = .data$cosine_distance[[1L]],
      second_dist = if (dplyr::n() >= 2L) .data$cosine_distance[[2L]] else Inf,
      .by = "..dedup_key.."
    ) |>
    dplyr::filter(
      .data$first_dist <= maxCosineDistance,
      (.data$second_dist - .data$first_dist) >= minCosineMargin
    ) |>
    dplyr::select("..dedup_key..", "concept_id")

  if (is.null(chat)) {
    lookup <- auto_accepted
  } else {
    to_review <- raw_candidates |>
      dplyr::anti_join(auto_accepted, by = "..dedup_key..")

    n_review <- nrow(to_review)

    if (n_review == 0L) {
      cli::cli_alert_info(
        "All {.val {nrow(auto_accepted)}} concept{?s} matched within {.arg maxCosineDistance}; skipping LLM."
      )
      lookup <- auto_accepted
    } else {
      zoom_enabled <- !is.null(cdm) && maxDescendants > 0L
      zoom_msg <- if (zoom_enabled) {
        paste0(", hierarchicalZoom: TRUE (max ", maxDescendants, ")")
      } else {
        ""
      }

      cli::cli_alert_info(
        "Auto-accepted {.val {nrow(auto_accepted)}} concept{?s}; sending {.val {n_review}} unmatched concept{?s} to LLM (expandQueries: {.val {expandQueries}}{zoom_msg}, max retries: {.val {maxRetries}})."
      )

      describe_chat <- chat$clone()
      describe_chat$set_turns(list())
      describe_chat$set_system_prompt(.device_describer_system_prompt())

      describe_schema <- ellmer::type_object(
        "Generic clinical device description for vector search.",
        status = ellmer::type_enum(
          values = c("device", "not_a_device", "unknown"),
          description = "'device' if recognised as a medical device, 'not_a_device' if clearly a drug, cream, food, or non-device, or 'unknown' if unrecognisable."
        ),
        description = ellmer::type_string(
          description = "Concise generic clinical device name/description without brand names, preserving component type, anatomical site, and stated attributes (e.g., 'polyaxial spinal bone screw', 'metallic femoral head prosthesis'), or empty string if status is not 'device'."
        )
      )

      select_chat <- chat$clone()
      select_chat$set_turns(list())
      select_chat$set_system_prompt(.device_mapper_system_prompt())

      zoom_chat <- chat$clone()
      zoom_chat$set_turns(list())
      zoom_chat$set_system_prompt(.device_zoom_system_prompt())

      is_fatal_llm_error <- function(err) {
        msg <- tolower(conditionMessage(err))
        grepl(
          paste(
            "http 401", "http 403", "http 404",
            "unauthorized", "forbidden", "invalid.?api.?key",
            "authentication", "insufficient_quota", "billing",
            "model.*not found", "does not exist",
            sep = "|"
          ),
          msg
        )
      }

      extract_call_cost <- function(ch) {
        if (!is.function(ch$get_cost)) {
          return(NA_real_)
        }
        cost_val <- tryCatch(
          as.numeric(ch$get_cost(include = "all")),
          error = function(e) NA_real_
        )
        if (length(cost_val) == 1L && !is.na(cost_val)) cost_val else NA_real_
      }

      format_cost <- function(cost_num) {
        if (is.na(cost_num)) {
          return("N/A")
        }
        if (cost_num > 0 && cost_num < 0.01) {
          return(sprintf("$%.4f", cost_num))
        }
        sprintf("$%.2f", cost_num)
      }

      out_ids <- integer(n_review)
      n_errors <- 0L
      n_desc_errors <- 0L
      n_zoomed <- 0L
      last_err_msg <- NULL
      total_cost <- 0
      any_cost_available <- FALSE
      cost_str <- "$0.00"

      add_cost <- function(ch) {
        attempt_cost <- extract_call_cost(ch)
        if (!is.na(attempt_cost)) {
          total_cost <<- total_cost + attempt_cost
          any_cost_available <<- TRUE
          cost_str <<- format_cost(total_cost)
        } else if (!any_cost_available) {
          cost_str <<- "N/A"
        }
      }

      run_enum_selection <- function(chat_template, prompt_text, valid_ids, schema_obj, step_label) {
        picked <- NA_integer_
        for (attempt in seq_len(maxRetries)) {
          ch_sel <- chat_template$clone()
          res_sel <- tryCatch(
            ch_sel$chat_structured(prompt_text, type = schema_obj, echo = "none"),
            error = function(e) e
          )
          add_cost(ch_sel)

          if (inherits(res_sel, "error")) {
            if (is_fatal_llm_error(res_sel)) {
              cli::cli_abort(
                c(
                  paste0("Fatal LLM error during ", step_label, "."),
                  "x" = conditionMessage(res_sel)
                ),
                parent = res_sel
              )
            }
            last_err_msg <<- conditionMessage(res_sel)
          } else if (is.list(res_sel) && !is.null(res_sel$concept_id)) {
            val <- suppressWarnings(as.integer(res_sel$concept_id[[1]]))
            if (!is.na(val) && val %in% valid_ids) {
              picked <- val
              break
            }
          }

          if (attempt < maxRetries) {
            Sys.sleep(0.5 * attempt + stats::runif(1L, 0, 0.25))
          }
        }
        picked
      }

      pb_format <- paste0(
        "{cli::pb_bar} {cli::pb_percent} | ",
        "{cli::pb_current}/{cli::pb_total} | ",
        "{cli::pb_extra$cost} | ",
        "Err: {cli::pb_extra$errors} | ",
        "ETA: {cli::pb_eta}"
      )

      pb_id <- cli::cli_progress_bar(
        total = n_review,
        format = pb_format,
        extra = list(cost = cost_str, errors = n_errors),
        clear = TRUE,
        auto_terminate = TRUE
      )

      pb_done <- FALSE
      on.exit(
        if (!pb_done) cli::cli_progress_done(id = pb_id, result = "clear"),
        add = TRUE
      )

      for (i in seq_len(n_review)) {
        q <- to_review$..clean_device_name..[[i]]
        cands <- to_review$cands[[i]]
        generated_desc <- NA_character_
        skip_selection <- FALSE

        if (expandQueries) {
          desc_succeeded <- FALSE
          for (attempt in seq_len(maxRetries)) {
            ch_desc <- describe_chat$clone()
            res_desc <- tryCatch(
              ch_desc$chat_structured(
                paste0("Device term: ", q),
                type = describe_schema,
                echo = "none"
              ),
              error = function(e) e
            )
            add_cost(ch_desc)

            if (inherits(res_desc, "error")) {
              if (is_fatal_llm_error(res_desc)) {
                cli::cli_abort(
                  c(
                    "Fatal LLM error during query expansion.",
                    "x" = conditionMessage(res_desc)
                  ),
                  parent = res_desc
                )
              }
              last_err_msg <- conditionMessage(res_desc)
            } else if (is.list(res_desc) && !is.null(res_desc$status)) {
              desc_succeeded <- TRUE
              st <- tolower(as.character(res_desc$status[[1]]))
              if (st == "not_a_device") {
                out_ids[[i]] <- 0L
                skip_selection <- TRUE
                break
              }
              if (st == "device" && !is.null(res_desc$description)) {
                desc_txt <- stringr::str_squish(as.character(res_desc$description[[1]]))
                if (!is.na(desc_txt) && nzchar(desc_txt)) {
                  generated_desc <- desc_txt
                  expanded_cands <- retrieve_expanded_candidates(
                    generated_desc,
                    k = topK,
                    bm25_k = min(3L, topK)
                  )
                  if (nrow(expanded_cands) > 0L) {
                    cands <- expanded_cands
                  }
                }
                break
              }
              if (st == "unknown") {
                break
              }
            }

            if (attempt < maxRetries) {
              Sys.sleep(0.5 * attempt + stats::runif(1L, 0, 0.25))
            }
          }

          if (!desc_succeeded) {
            n_desc_errors <- n_desc_errors + 1L
          }
        }

        if (!skip_selection) {
          if (nrow(cands) == 0L) {
            out_ids[[i]] <- 0L
          } else {
            # Hop 1: Branch selection from retrieved candidates
            valid_ids <- c(0L, unique(as.integer(cands$concept_id)))

            select_schema <- ellmer::type_object(
              "Selected OMOP standard concept ID for a medical device name.",
              reasoning = ellmer::type_string(
                description = "One brief sentence identifying the device type/component and why the chosen candidate (or '0') fits best."
              ),
              concept_id = ellmer::type_enum(
                values = as.character(valid_ids),
                description = "The single best matching OMOP concept_id from the candidate list, or '0' if none accurately match."
              )
            )

            label_col <- if ("standard_concept_name" %in% names(cands)) {
              as.character(cands$standard_concept_name)
            } else {
              as.character(cands$text)
            }

            vocab_vec <- if ("vocabulary_id" %in% names(cands)) {
              dplyr::coalesce(as.character(cands$vocabulary_id), "")
            } else {
              rep("", nrow(cands))
            }

            text_vec <- dplyr::coalesce(as.character(cands$text), "")
            same_text <- nzchar(text_vec) &
              !is.na(label_col) &
              tolower(stringr::str_squish(text_vec)) == tolower(stringr::str_squish(label_col))

            matched_part <- ifelse(
              nzchar(text_vec) & !same_text,
              paste0("matched: ", text_vec),
              ""
            )

            meta_part <- purrr::map2_chr(vocab_vec, matched_part, \(v, m) {
              parts <- c(v, m)
              parts <- parts[nzchar(parts)]
              if (length(parts) == 0L) "" else paste0(" [", paste(parts, collapse = " | "), "]")
            })

            candidate_lines <- paste0("- ", cands$concept_id, ": ", label_col, meta_part)

            desc_line <- if (!is.na(generated_desc)) {
              paste0("Inferred generic description: ", generated_desc, "\n")
            } else {
              ""
            }

            prompt_text <- paste0(
              "Device term: ", q, "\n",
              desc_line,
              "\nCandidates:\n", paste(candidate_lines, collapse = "\n")
            )

            picked <- run_enum_selection(
              chat_template = select_chat,
              prompt_text = prompt_text,
              valid_ids = valid_ids,
              schema_obj = select_schema,
              step_label = "concept selection"
            )

            if (is.na(picked)) {
              n_errors <- n_errors + 1L
              out_ids[[i]] <- 0L
            } else {
              # Hop 2: Coarse-to-Fine Leaf Zoom when Hop 1 picked a non-leaf concept
              if (zoom_enabled && picked != 0L) {
                zoom_query <- if (!is.na(generated_desc)) {
                  paste(q, generated_desc)
                } else {
                  q
                }

                desc_cands <- fetch_zoom_descendants(
                  parent_id = picked,
                  query_text = zoom_query,
                  max_n = maxDescendants
                )

                if (nrow(desc_cands) > 0L) {
                  parent_label <- desc_cands$parent_name[[1L]]
                  zoom_valid_ids <- c(picked, unique(as.integer(desc_cands$concept_id)))

                  zoom_schema <- ellmer::type_object(
                    "Refined OMOP standard concept ID after hierarchical zoom.",
                    reasoning = ellmer::type_string(
                      description = "One brief sentence explaining whether to keep the current parent concept or refine to a specific descendant."
                    ),
                    concept_id = ellmer::type_enum(
                      values = as.character(zoom_valid_ids),
                      description = "Either the current parent concept_id or the single most accurate descendant concept_id."
                    )
                  )

                  child_lines <- paste0(
                    "- ", desc_cands$concept_id, ": ", desc_cands$standard_concept_name,
                    " [", desc_cands$vocabulary_id, " | ",
                    desc_cands$min_levels_of_separation, "-hop child]"
                  )

                  zoom_prompt <- paste0(
                    "Device term: ", q, "\n",
                    desc_line,
                    "\nCurrent selection (keep if no child is clearly better):\n",
                    "- ", picked, ": ", parent_label, " [CURRENT PARENT]\n",
                    "\nMore specific child concepts:\n",
                    paste(child_lines, collapse = "\n")
                  )

                  zoom_picked <- run_enum_selection(
                    chat_template = zoom_chat,
                    prompt_text = zoom_prompt,
                    valid_ids = zoom_valid_ids,
                    schema_obj = zoom_schema,
                    step_label = "hierarchical zoom"
                  )

                  if (!is.na(zoom_picked) && zoom_picked != picked) {
                    picked <- zoom_picked
                    n_zoomed <- n_zoomed + 1L
                  }
                }
              }

              out_ids[[i]] <- picked
            }
          }
        }

        cli::cli_progress_update(
          set = i,
          extra = list(cost = cost_str, errors = n_errors),
          id = pb_id,
          force = (i == n_review)
        )
      }

      cli::cli_progress_done(id = pb_id)
      pb_done <- TRUE

      final_cost_msg <- if (any_cost_available) {
        paste0(" | Total cost: ", format_cost(total_cost))
      } else {
        ""
      }

      zoom_summary_note <- if (zoom_enabled) {
        paste0(", ", n_zoomed, " refined via zoom")
      } else {
        ""
      }

      n_succeeded <- n_review - n_errors
      if (n_errors == 0L && n_desc_errors == 0L) {
        cli::cli_alert_success(
          "Reviewed {.val {n_review}}/{.val {n_review}} unmatched concept{?s} ({.val {n_succeeded}} succeeded{zoom_summary_note}, {.val 0} errors{final_cost_msg})."
        )
      } else {
        desc_note <- if (n_desc_errors > 0L) {
          paste0(", ", n_desc_errors, " expansion fallback(s)")
        } else {
          ""
        }
        cli::cli_alert_warning(
          "Reviewed {.val {n_review}}/{.val {n_review}} unmatched concept{?s} ({.val {n_succeeded}} succeeded{zoom_summary_note}, {.val {n_errors}} selection error{?s} set to {.val 0L}{desc_note}{final_cost_msg})."
        )
        if (!is.null(last_err_msg)) {
          cli::cli_alert_info("Last LLM error: {last_err_msg}")
        }
      }

      llm_resolved <- dplyr::tibble(
        ..dedup_key.. = to_review$..dedup_key..,
        concept_id = out_ids
      )

      lookup <- dplyr::bind_rows(auto_accepted, llm_resolved)
    }
  }

  work_df |>
    dplyr::left_join(lookup, by = "..dedup_key..") |>
    dplyr::mutate(concept_id = dplyr::coalesce(.data$concept_id, 0L)) |>
    dplyr::select(-"..clean_device_name..", -"..dedup_key..")
}


.device_zoom_system_prompt <- function() {
  paste(
    "You are an expert clinical terminology specialist refining a medical device mapping within the OMOP/SNOMED Device hierarchy.",
    "You previously selected a valid parent concept (marked [CURRENT PARENT]). You are now shown more specific standard child concepts under it.",
    "Decide whether to keep [CURRENT PARENT] or refine to a single more specific child concept.",
    "",
    "Rules:",
    "1. Refine ONLY when the device term clearly supports the added specificity: anatomical site, explicitly named component, material, or clear clinical design cue (e.g., finned/uncemented -> press-fit, aspheric IOL -> posterior-chamber pseudophakic, femoral head -> metallic femoral head prosthesis).",
    "2. Upgrade short legacy parents to formal GMDN-style concepts (e.g., 'Posterior chamber lens' -> 'Posterior-chamber intraocular lens, pseudophakic'; 'K-wire' -> 'Orthopedic bone pin, non-bioabsorbable') when the child matches without guessing unstated binary attributes.",
    "3. Keep [CURRENT PARENT] if stepping down requires guessing an unstated binary attribute (e.g., sterile vs. non-sterile, coated vs. uncoated, cemented vs. uncemented, anterior vs. posterior) or guessing a specific sub-component not named in the term (e.g., do NOT refine 'Knee tibia prosthesis' to 'Tibial insert' unless 'insert' or 'liner' is stated).",
    "4. Keep [CURRENT PARENT] if [CURRENT PARENT] is already a formal comma-qualified GMDN-style concept and no child matches an additional explicitly stated attribute.",
    "5. Output: You MUST return either the [CURRENT PARENT] `concept_id` or one of the exact child `concept_id` values listed.",
    sep = "\n"
  )
}
.device_describer_system_prompt <- function() {
  paste(
    "You are a clinical terminology specialist translating hospital procurement and EHR product names into generic medical device descriptions for OMOP/SNOMED vocabulary search.",
    "Given a device term:",
    "- If it is a recognised medical device (including brand names, model names, or clinical abbreviations), set status to 'device' and return a concise 3-10 word generic clinical description in formal SNOMED/GMDN-style terminology without brand names, manufacturer names, catalog numbers, or dimensions/diopters (e.g., ignore '+21.00D', '4.5 x 45mm', 'Dia. 15 mm').",
    "- Preserve the specific component if named (e.g., screw, plate, femoral head, tibial insert, shaver blade, bone pin) rather than generalizing to the overarching implant system.",
    "- Preserve anatomical site (e.g., spinal, knee, hip, shoulder, distal radius, intraocular), clinical design cues (e.g., finned/uncemented -> press-fit, aspheric IOL -> posterior-chamber pseudophakic intraocular lens), and explicitly stated qualifiers (e.g., metallic, bioabsorbable, sterile, coated, single-use, drug-eluting).",
    "- Expand procurement and clinical abbreviations into formal device terms (e.g., 'DistRad.Pl Vol L' -> 'distal radius orthopedic fixation plate, non-bioabsorbable'; 'K-Wire' -> 'orthopedic bone pin, non-bioabsorbable'; 'Medtronic Micra AV' -> 'leadless implantable cardiac pacemaker'; 'SofPort IOL' -> 'posterior-chamber intraocular lens, pseudophakic').",
    "- If it is clearly not a medical device (e.g., pharmaceutical, cream, nutritional supplement, or general non-medical item), set status to 'not_a_device' and description to ''.",
    "- If the term is an unrecognisable internal code or you are not confident what it is, set status to 'unknown' and description to ''. Do not guess.",
    sep = "\n"
  )
}


.device_mapper_system_prompt <- function() {
  paste(
    "You are an expert clinical terminology specialist mapping free-text medical device names to standard OMOP CDM Device concepts.",
    "You will receive an original device term, an optional inferred generic description, and a list of candidate OMOP concepts.",
    "Select the single `concept_id` from the candidate list that best represents the original device term, or '0' if no candidate is suitable.",
    "",
    "Rules (in priority order):",
    "1. Ground truth: Base your decision on the original device term. Treat the inferred description as a hint only; ignore it if it contradicts or oversimplifies the original term.",
    "2. Component over system: If the term names a specific component (e.g., polyaxial screw, set screw, plate, femoral head, tibial insert, blade, K-wire), you MUST map to that component rather than the overarching system (e.g., map 'XIA 3 Spinal System - POLYAXIAL SCREW' to a spinal bone screw, NOT 'Bone-screw internal spinal fixation system'). Map to a system concept only when the term refers to a whole system or names no component.",
    "3. Preserve anatomical site and subtype: NEVER drop a matching anatomical site or clinical subtype (e.g., spinal, orthopedic, knee, shoulder, arthroscopic, intervertebral, posterior-chamber) to pick a more generic parent (e.g., 'Bone screw', 'Intraocular lens implant', 'Rongeur') just because the specific candidate includes a standard qualifier.",
    "4. Prefer formal GMDN-style clinical concepts over short legacy terms: When both a short colloquial/legacy term (e.g., 'Posterior chamber lens', 'K-wire', 'Locking screw', 'Spinal cage') and a formal comma-qualified clinical device concept (e.g., 'Posterior-chamber intraocular lens, pseudophakic', 'Orthopedic bone pin, non-bioabsorbable', 'Orthopedic bone screw, non-bioabsorbable, non-sterile', 'Vertebral body prosthesis, sterile') accurately match the device, choose the formal clinical concept.",
    "5. Default clinical qualifiers: When a candidate matches the exact device type and anatomical site, prefer it over a broader parent even if it includes a standard, uncontradicted qualifier (e.g., 'non-bioabsorbable' or 'metallic' for standard metal/Ti/SS orthopedic screws, plates, and prostheses; 'sterile' or 'single-use' for standard surgical implants/blades; 'uncoated' or 'press-fit' when consistent with design cues such as finned/tapered stems). Use a broader parent only when the more specific candidates contradict the term or split into mutually exclusive subtypes you cannot distinguish.",
    "6. No contradictions: Never pick a candidate with a contradicting anatomical site, material, or mechanism (e.g., bioabsorbable for titanium/stainless steel, anterior-chamber for a posterior-chamber lens).",
    "7. When to return '0': Return '0' only if the term is not a medical device (e.g., drug, cream, food), is completely unrecognisable, or every candidate is a different device type or wrong anatomical site. Do NOT return '0' when a clinically valid match or accurate parent concept is present.",
    "8. Output: You MUST return either one of the exact `concept_id` values listed in the candidates, or '0'.",
    sep = "\n"
  )
}
