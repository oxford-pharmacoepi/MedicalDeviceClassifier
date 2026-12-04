#' Evaluate an LLM on the medical device classification benchmark
#'
#' @description
#' Uses the \pkg{vitals} package to evaluate an \pkg{ellmer} `Chat` model's
#' accuracy with [classifyMedicalDevices()] against a labelled benchmark
#' dataset.
#'
#' Runs [classifyMedicalDevices()] once and produces a separate \pkg{vitals}
#' `Task` and accuracy score (`"C"` = Correct, `"I"` = Incorrect) for each
#' `expected_*` benchmark column present in `data`:
#' * `is_medical_device`: Scored across all rows in `data` (when
#'   `expected_is_medical_device` is present).
#' * `device_class`, `fda_medical_speciality`, `mhra_medical_speciality`,
#'   `ema_medical_speciality`, `emdn_category`, `is_implantable`, `is_active`,
#'   `is_software`: Scored across true medical devices
#'   (`expected_is_medical_device == "yes"`) when `expected_is_medical_device`
#'   is present, or across all rows with non-`NA` expected values otherwise.
#'
#' @param chat An \pkg{ellmer} `Chat` object to evaluate.
#' @param data A labelled benchmark `data.frame` or `tibble` containing
#'   `device_name` and one or more of: `expected_is_medical_device`,
#'   `expected_device_class`, `expected_fda_medical_speciality`,
#'   `expected_mhra_medical_speciality`, `expected_ema_medical_speciality`,
#'   `expected_emdn_category`, `expected_is_implantable`,
#'   `expected_is_active`, `expected_is_software`.
#' @param batchSize Integer passed to [classifyMedicalDevices()].
#' @param maxRetries Integer passed to [classifyMedicalDevices()].
#'
#' @return A list (invisibly) with three elements:
#'   \itemize{
#'     \item `summary`: A `tibble` with `column`, `n_evaluated`, `n_correct`,
#'       and `accuracy` (percentage) for each evaluated column.
#'     \item `tasks`: A named list of evaluated \pkg{vitals} `Task` objects
#'       for the evaluated columns. Use `vitals::vitals_bind()` to combine
#'       them or `res$tasks$fda_medical_speciality$view()` to inspect a specific
#'       column.
#'     \item `results`: A `tibble` combining `data` with the model's predictions
#'       and a logical `any_incorrect` flag (`TRUE` if any evaluated column
#'       for that row did not match the expected value).
#'   }
#'
#' @examples
#' \dontrun{
#' library(ellmer)
#' library(vitals)
#'
#' chat <- chat_google_gemini(model = "gemini-2.5-flash")
#' eval_res <- evaluateDeviceClassifier(chat, benchmark_data, batchSize = 20L)
#' eval_res$summary
#' dplyr::filter(eval_res$results, any_incorrect)
#' }
#'
#' @importFrom rlang .data
#' @export
evaluateDeviceClassifier <- function(chat,
                                     data,
                                     batchSize = 1L,
                                     maxRetries = 3L) {

  rlang::check_installed(
    "vitals",
    reason = "to evaluate models with evaluateDeviceClassifier()."
  )
  vitals::vitals_log_dir_set(tempdir())

  if (!inherits(chat, "Chat")) {
    cli::cli_abort("{.arg chat} must be an {.pkg ellmer} {.cls Chat} object.")
  }
  if (!is.data.frame(data) || !"device_name" %in% names(data)) {
    cli::cli_abort(
      "{.arg data} must be a data.frame or tibble containing a {.col device_name} column."
    )
  }

  name <- chat$get_model()

  full_col_map <- c(
    is_medical_device       = "expected_is_medical_device",
    device_class            = "expected_device_class",
    fda_medical_speciality  = "expected_fda_medical_speciality",
    mhra_medical_speciality = "expected_mhra_medical_speciality",
    ema_medical_speciality  = "expected_ema_medical_speciality",
    emdn_category           = "expected_emdn_category",
    is_implantable          = "expected_is_implantable",
    is_active               = "expected_is_active",
    is_software             = "expected_is_software"
  )

  # Filter down to whichever expected_* columns exist in `data`
  col_map <- full_col_map[unname(full_col_map) %in% names(data)]

  if (length(col_map) == 0L) {
    cli::cli_abort(c(
      "{.arg data} must contain at least one expected benchmark column.",
      "i" = "Supported columns: {.col {unname(full_col_map)}}."
    ))
  }

  skipped_cols <- setdiff(unname(full_col_map), unname(col_map))
  if (length(skipped_cols) > 0L) {
    cli::cli_inform(
      "Evaluating {.val {length(col_map)}} available benchmark column{?s} (skipping absent: {.col {skipped_cols}})."
    )
  }

  preds <- classifyMedicalDevices(
    chat = chat,
    data = dplyr::as_tibble(data),
    maxRetries = maxRetries,
    batchSize = batchSize
  )

  exact_scorer <- function(samples) {
    match_vec <- !is.na(samples$result) &
      !is.na(samples$target) &
      samples$result == samples$target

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

    function(inputs, ..., solver_chat) {
      chats <- Map(function(inp, pred) {
        ch <- solver_chat$clone()
        ch$set_turns(list(
          ellmer::Turn(
            role = "user",
            contents = list(ellmer::ContentText(as.character(inp)))
          ),
          ellmer::Turn(
            role = "assistant",
            contents = list(ellmer::ContentText(ifelse(is.na(pred), "NA", as.character(pred))))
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

  has_is_device_col <- "expected_is_medical_device" %in% names(preds)

  tasks <- vector("list", length(col_map))
  names(tasks) <- names(col_map)
  summary_rows <- vector("list", length(col_map))

  for (i in seq_along(col_map)) {
    pred_col <- names(col_map)[[i]]
    exp_col <- col_map[[i]]

    eval_df <- if (pred_col == "is_medical_device") {
      preds
    } else if (has_is_device_col) {
      dplyr::filter(
        preds,
        !is.na(.data$expected_is_medical_device) &
          .data$expected_is_medical_device == "yes"
      )
    } else {
      dplyr::filter(preds, !is.na(.data[[exp_col]]))
    }

    eval_dataset <- eval_df |>
      dplyr::mutate(
        input = as.character(.data$device_name),
        target = as.character(.data[[exp_col]])
      )

    tsk <- vitals::Task$new(
      dataset = eval_dataset,
      solver = make_replay_solver(as.character(eval_df[[pred_col]])),
      scorer = exact_scorer,
      name = paste0(name, "_", pred_col)
    )

    tsk$eval(
      solver_chat = chat,
      dir = tempdir(),
      view = FALSE
    )

    tasks[[pred_col]] <- tsk

    scored <- tsk$get_samples()
    n_eval <- nrow(scored)
    n_corr <- sum(scored$score == "C", na.rm = TRUE)

    summary_rows[[i]] <- dplyr::tibble(
      column = pred_col,
      n_evaluated = n_eval,
      n_correct = n_corr,
      accuracy = if (n_eval > 0L) round(100 * n_corr / n_eval, 1) else NA_real_
    )
  }

  is_expected_device <- if (has_is_device_col) {
    !is.na(preds$expected_is_medical_device) &
      preds$expected_is_medical_device == "yes"
  } else {
    rep(TRUE, nrow(preds))
  }

  any_incorrect <- rep(FALSE, nrow(preds))
  for (i in seq_along(col_map)) {
    pred_col <- names(col_map)[[i]]
    exp_col <- col_map[[i]]

    pred_vals <- as.character(preds[[pred_col]])
    exp_vals <- as.character(preds[[exp_col]])

    col_match <- !is.na(pred_vals) & !is.na(exp_vals) & pred_vals == exp_vals
    in_scope <- if (pred_col == "is_medical_device") {
      rep(TRUE, nrow(preds))
    } else if (has_is_device_col) {
      is_expected_device
    } else {
      !is.na(exp_vals)
    }

    any_incorrect <- any_incorrect | (in_scope & !col_match)
  }

  preds <- dplyr::mutate(preds, any_incorrect = any_incorrect)
  summary_tbl <- purrr::list_rbind(summary_rows)

  cli::cli_h2("Evaluation summary ({name})")
  for (r in seq_len(nrow(summary_tbl))) {
    cli::cli_alert_info(
      "{.col {summary_tbl$column[[r]]}}: {.val {summary_tbl$n_correct[[r]]}}/{.val {summary_tbl$n_evaluated[[r]]}} ({.val {summary_tbl$accuracy[[r]]}}%)"
    )
  }

  invisible(list(
    summary = summary_tbl,
    tasks = tasks,
    results = preds
  ))
}
