#' Evaluate concept mapping on a labelled medical device benchmark
#'
#' @description
#' Uses the \pkg{vitals} package to evaluate [mapDeviceConcepts()] against a
#' labelled benchmark dataset with ground-truth OMOP `concept_id` values.
#'
#' Runs [mapDeviceConcepts()] once and produces a \pkg{vitals} `Task` with
#' accuracy (`"C"` = Correct, `"I"` = Incorrect) comparing predicted
#' `concept_id` values against the benchmark `concept_id` (renamed to
#' `expected_concept_id` in the returned results). When `cdm` is provided,
#' predictions with a different `concept_id` that share the exact same
#' `concept_name` (case- and whitespace-insensitive) are also counted as
#' correct.
#'
#' Works with both LLM-assisted runs (`chat` supplied) and retrieval-only runs
#' (`chat = NULL`). When `cdm` is provided, it is passed to [mapDeviceConcepts()]
#' for descendant expansion and also used to enrich `results` with concept names
#' and hierarchical OMOP `concept_ancestor` match classifications.
#'
#' @param data A labelled benchmark `data.frame` or `tibble` containing
#'   `concept_id`, `device_brand_name`, `device_manufacturer_name`, and
#'   `device_description`.
#' @param store A `RagnarStore` object passed to [mapDeviceConcepts()].
#' @param chat Optional \pkg{ellmer} `Chat` object passed to
#'   [mapDeviceConcepts()]. Defaults to `NULL` (retrieval-only).
#' @param cdm Optional OMOP CDM reference (containing `concept` and
#'   `concept_ancestor` tables) passed to [mapDeviceConcepts()] and used to
#'   annotate concept names, treat identical `concept_name`s as exact matches,
#'   and compute hierarchical match types in the evaluation output. Defaults to
#'   `NULL`.
#' @param includeManufacturer Logical. If `TRUE` (default), includes
#'   `device_manufacturer_name` when constructing `device_name`.
#' @param maxCosineDistance Numeric passed to [mapDeviceConcepts()].
#'   Defaults to `0.10`.
#' @param minCosineMargin Numeric passed to [mapDeviceConcepts()].
#'   Defaults to `0.03`.
#' @param topK Integer passed to [mapDeviceConcepts()]. Defaults to `10L`.
#' @param maxDescendants Integer passed to [mapDeviceConcepts()].
#'   Defaults to `10L`.
#' @param expandQueries Logical passed to [mapDeviceConcepts()].
#'   Defaults to `TRUE`.
#' @param maxRetries Integer passed to [mapDeviceConcepts()]. Defaults to `3L`.
#'
#' @return A list (invisibly) with three elements:
#'   \itemize{
#'     \item `summary`: A `tibble` with `subset`, `n_evaluated`, `n_correct`,
#'       `n_unmapped` (predicted `0L`), `n_wrong_mapping` (predicted a non-zero
#'       `concept_id` that did not match `expected_concept_id` or its
#'       `concept_name`), and `accuracy` (exact-match percentage). When `cdm` is
#'       supplied, also includes `n_ancestor`, `n_descendant`, `n_sibling`,
#'       `n_unrelated`, and `hierarchical_accuracy` (exact + ancestor +
#'       descendant percentage). Includes `"overall"` and, when present,
#'       `"expected_mapped"` (`expected_concept_id != 0L`) and
#'       `"expected_unmapped"` (`expected_concept_id == 0L`).
#'     \item `task`: An evaluated \pkg{vitals} `Task` object. Use
#'       `res$task$view()` to inspect individual predictions or
#'       `vitals::vitals_bind()` to compare multiple models/configurations.
#'     \item `results`: A `tibble` combining `data` (with ground truth renamed
#'       to `expected_concept_id`), the constructed `device_name`, the predicted
#'       `concept_id`, and a logical `incorrect` flag. When `cdm` is supplied,
#'       also includes `expected_concept_name`, `predicted_concept_name`, and
#'       `match_type`.
#'   }
#'
#' @examples
#' \dontrun{
#' library(ellmer)
#' library(vitals)
#'
#' chat <- chat_google_gemini(model = "gemini-2.5-flash")
#' eval_res <- evaluateDeviceConceptMapper(
#'   data = benchmark_concepts,
#'   store = store,
#'   chat = chat,
#'   cdm = cdm
#' )
#' eval_res$summary
#' dplyr::filter(eval_res$results, incorrect)
#' }
#'
#' @importFrom rlang .data
#' @export
evaluateDeviceConceptMapper <- function(data,
                                        store,
                                        chat = NULL,
                                        cdm = NULL,
                                        includeManufacturer = TRUE,
                                        maxCosineDistance = 0.10,
                                        minCosineMargin = 0.03,
                                        topK = 10L,
                                        maxDescendants = 10L,
                                        expandQueries = TRUE,
                                        maxRetries = 3L) {
  rlang::check_installed(
    "vitals",
    reason = "to evaluate concept mapping with evaluateDeviceConceptMapper()."
  )
  vitals::vitals_log_dir_set(tempdir())

  if (!is.null(chat) && !inherits(chat, "Chat")) {
    cli::cli_abort(
      "{.arg chat} must be {.val NULL} or an {.pkg ellmer} {.cls Chat} object."
    )
  }

  if (!is.null(cdm) && !all(c("concept", "concept_ancestor") %in% names(cdm))) {
    cli::cli_abort(
      "{.arg cdm} must contain {.field concept} and {.field concept_ancestor} tables."
    )
  }

  if (!is.logical(includeManufacturer) || length(includeManufacturer) != 1L ||
      is.na(includeManufacturer)) {
    cli::cli_abort("{.arg includeManufacturer} must be {.val TRUE} or {.val FALSE}.")
  }

  req_cols <- c(
    "concept_id",
    "device_brand_name",
    "device_manufacturer_name",
    "device_description"
  )
  missing_cols <- setdiff(req_cols, names(data))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg data} is missing required benchmark column{?s}: {.col {missing_cols}}."
    )
  }

  name <- if (is.null(chat)) "retrieval_only" else chat$get_model()

  input_df <- dplyr::as_tibble(data) |>
    dplyr::rename(expected_concept_id = "concept_id") |>
    dplyr::mutate(
      expected_concept_id = as.integer(.data$expected_concept_id),
      device_name = purrr::pmap_chr(
        list(
          .data$device_brand_name,
          if (includeManufacturer) .data$device_manufacturer_name else rep(NA_character_, dplyr::n()),
          .data$device_description
        ),
        \(b, m, d) {
          vals <- stringr::str_squish(as.character(c(b, m, d)))
          vals <- vals[!is.na(vals) & nzchar(vals)]
          paste(unique(vals), collapse = " - ")
        }
      )
    )

  preds <- mapDeviceConcepts(
    data = input_df,
    store = store,
    chat = chat,
    cdm = cdm,
    maxCosineDistance = maxCosineDistance,
    minCosineMargin = minCosineMargin,
    topK = topK,
    maxDescendants = maxDescendants,
    expandQueries = expandQueries,
    maxRetries = maxRetries
  )

  # Join concept names up front when cdm is available so identical concept_names
  # count as a match in both vitals scoring and summary metrics.
  id_to_name <- character()
  if (!is.null(cdm)) {
    all_ids <- unique(as.integer(c(preds$expected_concept_id, preds$concept_id)))
    all_ids <- all_ids[!is.na(all_ids)]

    if (length(all_ids) > 0L) {
      concept_names <- cdm$concept |>
        dplyr::filter(.data$concept_id %in% !!all_ids) |>
        dplyr::select("concept_id", "concept_name") |>
        dplyr::collect() |>
        dplyr::mutate(concept_id = as.integer(.data$concept_id)) |>
        dplyr::distinct(.data$concept_id, .keep_all = TRUE)

      id_to_name <- stats::setNames(
        tolower(stringr::str_squish(as.character(concept_names$concept_name))),
        as.character(concept_names$concept_id)
      )

      preds <- preds |>
        dplyr::left_join(
          dplyr::rename(
            concept_names,
            expected_concept_id = "concept_id",
            expected_concept_name = "concept_name"
          ),
          by = "expected_concept_id"
        ) |>
        dplyr::left_join(
          dplyr::rename(
            concept_names,
            predicted_concept_name = "concept_name"
          ),
          by = "concept_id"
        )
    } else {
      preds <- dplyr::mutate(
        preds,
        expected_concept_name = NA_character_,
        predicted_concept_name = NA_character_
      )
    }
  }

  exact_scorer <- function(samples) {
    id_match <- !is.na(samples$result) &
      !is.na(samples$target) &
      samples$result == samples$target

    name_match <- rep(FALSE, nrow(samples))
    if (length(id_to_name) > 0L) {
      pred_nm <- unname(id_to_name[as.character(samples$result)])
      exp_nm <- unname(id_to_name[as.character(samples$target)])
      name_match <- !is.na(samples$result) &
        !is.na(samples$target) &
        samples$result != "0" &
        samples$target != "0" &
        !is.na(pred_nm) &
        !is.na(exp_nm) &
        nzchar(pred_nm) &
        nzchar(exp_nm) &
        pred_nm == exp_nm
    }

    match_vec <- id_match | name_match

    list(
      score = factor(
        ifelse(match_vec, "C", "I"),
        levels = c("I", "C"),
        ordered = TRUE
      )
    )
  }

  make_replay_solver <- function(cached_preds) {
    force(cached_preds)

    function(inputs, ..., solver_chat = NULL) {
      if (is.null(solver_chat)) {
        return(list(result = cached_preds))
      }

      chats <- Map(function(inp, pred) {
        ch <- solver_chat$clone()
        ch$set_turns(list(
          ellmer::Turn(
            role = "user",
            contents = list(ellmer::ContentText(as.character(inp)))
          ),
          ellmer::Turn(
            role = "assistant",
            contents = list(
              ellmer::ContentText(ifelse(is.na(pred), "NA", as.character(pred)))
            )
          )
        ))
        ch
      }, inputs, cached_preds)

      list(
        result = cached_preds,
        solver_chat = unname(chats)
      )
    }
  }

  eval_dataset <- preds |>
    dplyr::mutate(
      input = as.character(.data$device_name),
      target = as.character(.data$expected_concept_id)
    )

  tsk <- vitals::Task$new(
    dataset = eval_dataset,
    solver = make_replay_solver(as.character(preds$concept_id)),
    scorer = exact_scorer,
    name = paste0(name, "_concept_id")
  )

  if (is.null(chat)) {
    tsk$eval(dir = tempdir(), view = FALSE)
  } else {
    tsk$eval(solver_chat = chat, dir = tempdir(), view = FALSE)
  }

  is_id_match <- !is.na(preds$concept_id) &
    !is.na(preds$expected_concept_id) &
    preds$concept_id == preds$expected_concept_id

  is_name_match <- rep(FALSE, nrow(preds))
  if (!is.null(cdm) &&
      all(c("expected_concept_name", "predicted_concept_name") %in% names(preds))) {
    exp_nm <- tolower(stringr::str_squish(as.character(preds$expected_concept_name)))
    pred_nm <- tolower(stringr::str_squish(as.character(preds$predicted_concept_name)))
    is_name_match <- !is.na(preds$concept_id) &
      !is.na(preds$expected_concept_id) &
      preds$concept_id != 0L &
      preds$expected_concept_id != 0L &
      !is.na(exp_nm) &
      !is.na(pred_nm) &
      nzchar(exp_nm) &
      nzchar(pred_nm) &
      exp_nm == pred_nm
  }

  preds <- dplyr::mutate(preds, incorrect = !(is_id_match | is_name_match))

  # Compute hierarchical match types when cdm is available
  if (!is.null(cdm)) {
    nonzero_pairs <- preds |>
      dplyr::filter(
        .data$incorrect,
        !is.na(.data$expected_concept_id),
        !is.na(.data$concept_id),
        .data$expected_concept_id != 0L,
        .data$concept_id != 0L
      ) |>
      dplyr::distinct(.data$expected_concept_id, .data$concept_id)

    if (nrow(nonzero_pairs) > 0L) {
      pair_ids <- unique(as.integer(c(
        nonzero_pairs$expected_concept_id,
        nonzero_pairs$concept_id
      )))

      ca_sub <- cdm$concept_ancestor |>
        dplyr::filter(
          .data$ancestor_concept_id %in% !!pair_ids |
            .data$descendant_concept_id %in% !!pair_ids
        ) |>
        dplyr::select(
          "ancestor_concept_id",
          "descendant_concept_id",
          "min_levels_of_separation"
        ) |>
        dplyr::collect() |>
        dplyr::mutate(
          ancestor_concept_id = as.integer(.data$ancestor_concept_id),
          descendant_concept_id = as.integer(.data$descendant_concept_id)
        )

      pred_is_ancestor <- nonzero_pairs |>
        dplyr::inner_join(
          ca_sub |>
            dplyr::filter(.data$min_levels_of_separation >= 1L) |>
            dplyr::select(
              concept_id = "ancestor_concept_id",
              expected_concept_id = "descendant_concept_id"
            ),
          by = c("concept_id", "expected_concept_id")
        ) |>
        dplyr::distinct() |>
        dplyr::mutate(..is_ancestor.. = TRUE)

      pred_is_descendant <- nonzero_pairs |>
        dplyr::inner_join(
          ca_sub |>
            dplyr::filter(.data$min_levels_of_separation >= 1L) |>
            dplyr::select(
              expected_concept_id = "ancestor_concept_id",
              concept_id = "descendant_concept_id"
            ),
          by = c("concept_id", "expected_concept_id")
        ) |>
        dplyr::distinct() |>
        dplyr::mutate(..is_descendant.. = TRUE)

      direct_parents <- ca_sub |>
        dplyr::filter(.data$min_levels_of_separation == 1L) |>
        dplyr::select(
          concept_id = "descendant_concept_id",
          parent_id = "ancestor_concept_id"
        )

      is_sibling <- nonzero_pairs |>
        dplyr::inner_join(direct_parents, by = "concept_id", relationship = "many-to-many") |>
        dplyr::inner_join(
          dplyr::rename(direct_parents, expected_concept_id = "concept_id"),
          by = c("expected_concept_id", "parent_id"),
          relationship = "many-to-many"
        ) |>
        dplyr::distinct(.data$expected_concept_id, .data$concept_id) |>
        dplyr::mutate(..is_sibling.. = TRUE)

      preds <- preds |>
        dplyr::left_join(pred_is_ancestor, by = c("expected_concept_id", "concept_id")) |>
        dplyr::left_join(pred_is_descendant, by = c("expected_concept_id", "concept_id")) |>
        dplyr::left_join(is_sibling, by = c("expected_concept_id", "concept_id")) |>
        dplyr::mutate(
          match_type = dplyr::case_when(
            !.data$incorrect ~ "exact",
            !is.na(.data$concept_id) & .data$concept_id == 0L ~ "unmapped",
            !is.na(.data$..is_ancestor..) ~ "ancestor",
            !is.na(.data$..is_descendant..) ~ "descendant",
            !is.na(.data$..is_sibling..) ~ "sibling",
            .default = "unrelated"
          )
        ) |>
        dplyr::select(-"..is_ancestor..", -"..is_descendant..", -"..is_sibling..")
    } else {
      preds <- preds |>
        dplyr::mutate(
          match_type = dplyr::case_when(
            !.data$incorrect ~ "exact",
            !is.na(.data$concept_id) & .data$concept_id == 0L ~ "unmapped",
            .default = "unrelated"
          )
        )
    }
  }

  summarise_subset <- function(df, label) {
    n_eval <- nrow(df)
    n_corr <- sum(!df$incorrect, na.rm = TRUE)
    n_unmapped <- sum(!is.na(df$concept_id) & df$concept_id == 0L)
    n_wrong <- sum(df$incorrect & !is.na(df$concept_id) & df$concept_id != 0L)

    out <- dplyr::tibble(
      subset = label,
      n_evaluated = n_eval,
      n_correct = n_corr,
      n_unmapped = n_unmapped,
      n_wrong_mapping = n_wrong,
      accuracy = if (n_eval > 0L) round(100 * n_corr / n_eval, 1) else NA_real_
    )

    if ("match_type" %in% names(df)) {
      n_anc <- sum(df$match_type == "ancestor", na.rm = TRUE)
      n_desc <- sum(df$match_type == "descendant", na.rm = TRUE)
      n_sib <- sum(df$match_type == "sibling", na.rm = TRUE)
      n_unrel <- sum(df$match_type == "unrelated", na.rm = TRUE)
      n_hier <- n_corr + n_anc + n_desc

      out <- dplyr::mutate(
        out,
        n_ancestor = n_anc,
        n_descendant = n_desc,
        n_sibling = n_sib,
        n_unrelated = n_unrel,
        hierarchical_accuracy = if (n_eval > 0L) round(100 * n_hier / n_eval, 1) else NA_real_
      )
    }

    out
  }

  summary_rows <- list(summarise_subset(preds, "overall"))

  has_mapped <- any(!is.na(preds$expected_concept_id) & preds$expected_concept_id != 0L)
  has_unmapped <- any(!is.na(preds$expected_concept_id) & preds$expected_concept_id == 0L)

  if (has_mapped && has_unmapped) {
    summary_rows <- c(
      summary_rows,
      list(
        summarise_subset(
          dplyr::filter(preds, .data$expected_concept_id != 0L),
          "expected_mapped"
        ),
        summarise_subset(
          dplyr::filter(preds, .data$expected_concept_id == 0L),
          "expected_unmapped"
        )
      )
    )
  }

  summary_tbl <- purrr::list_rbind(summary_rows)

  cli::cli_h2("Concept mapping evaluation summary ({name})")
  for (r in seq_len(nrow(summary_tbl))) {
    hier_note <- if ("hierarchical_accuracy" %in% names(summary_tbl)) {
      paste0(
        " | hierarchical: ", summary_tbl$hierarchical_accuracy[[r]], "%",
        " (anc: ", summary_tbl$n_ancestor[[r]],
        ", desc: ", summary_tbl$n_descendant[[r]],
        ", sib: ", summary_tbl$n_sibling[[r]],
        ", unrel: ", summary_tbl$n_unrelated[[r]], ")"
      )
    } else {
      ""
    }

    cli::cli_alert_info(
      paste0(
        "{.field {summary_tbl$subset[[r]]}}: ",
        "{.val {summary_tbl$n_correct[[r]]}}/{.val {summary_tbl$n_evaluated[[r]]}} ",
        "({.val {summary_tbl$accuracy[[r]]}}%) | ",
        "unmapped: {.val {summary_tbl$n_unmapped[[r]]}}, ",
        "wrong mapping: {.val {summary_tbl$n_wrong_mapping[[r]]}}",
        hier_note
      )
    )
  }

  invisible(list(
    summary = summary_tbl,
    task = tsk,
    results = preds
  ))
}
