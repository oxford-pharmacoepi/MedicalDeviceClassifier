#' Classify medical devices
#'
#' @description
#' Uses an \pkg{ellmer} `Chat` object (e.g., `ellmer::chat_google_gemini()` or
#' `ellmer::chat_ollama()`), a \pkg{decisions} decider object, or both in
#' combination to classify device data on the following:
#'
#' * **Is a device:** Flags whether each item is truly a medical device
#'   (`"yes"` or `"no"`), excluding non-device products such as creams,
#'   pharmaceuticals, integral drug-device medicines, and nutritional feeds.
#' * **Class:** Assigns medical devices to an EU/UK MDR risk class
#'   (`Class I`, `Class IIa`, `Class IIb`, `Class III`) or EU/UK IVDR risk class
#'   (`IVD (Class A)`, `IVD (Class B)`, `IVD (Class C)`, `IVD (Class D)`).
#' * **FDA medical speciality:** Assigns true medical devices to an FDA clinical
#'   speciality (18 clinical specialities plus `Other`).
#' * **MHRA medical speciality:** Assigns true medical devices to an MHRA
#'   speciality (10 clinical specialities plus `Other`).
#' * **EMA medical speciality:** Assigns true medical devices to an EMA Medical
#'   Device Expert Panel (12 thematic panels plus `Other`).
#' * **EMDN category:** Assigns true medical devices to a top-level European
#'   Medical Device Nomenclature (EMDN) category (23 lettered categories, A-Z
#'   including Annex XVI Category X, plus `Other`).
#' * **Implantable:** Flags whether medical devices are implantable (`"yes"`
#'   or `"no"`).
#' * **Active status:** Flags whether medical devices are active/powered
#'   (`"yes"` or `"no"`).
#' * **Software status:** Flags whether medical devices are standalone Software
#'   as a Medical Device / SaMD (`"yes"` or `"no"`).
#'
#' @param chat Optional \pkg{ellmer} `Chat` object (such as from
#'   `ellmer::chat_openai(model = "gpt-4o-mini")` or
#'   `ellmer::chat_ollama(model = "qwen2.5:7b", api_args = list(temperature = 0))`).
#'   When `NULL` (default), `decider` must be supplied and classification is
#'   performed using the decision model only.
#' @param data A `data.frame` or `tibble` containing a `device_name` column
#'   which will be used to classify devices.
#' @param decider Optional \pkg{decisions} decider object (e.g.,
#'   `decisions::decider_typesafe()` or `decisions::decider_systemone()`). When
#'   supplied alongside `chat`, `decider` runs first and only uncertain,
#'   errored, or logically inconsistent items are sent to `chat`. When `chat` is
#'   `NULL`, `decider` is used alone to classify all items. When `decider` is
#'   `NULL`, all items are classified directly with `chat`.
#' @param deciderThreshold A named list of confidence thresholds (each a single
#'   numeric value between `0` and `1`) required for `decider` predictions to
#'   bypass `chat`. Must contain the exact four names:
#'   `is_medical_device` (eligibility gate), `device_class` (MDR/IVDR class),
#'   `attributes` (`is_implantable`, `is_active`, `is_software`), and
#'   `taxonomies` (`fda_medical_speciality`, `mhra_medical_speciality`,
#'   `ema_medical_speciality`, `emdn_category`). Defaults to `0.9` for all
#'   groups. Ignored when `chat` is `NULL`.
#' @param maxRetries Maximum number of attempts for any concept in the LLM step
#'   before returning `NA_character_`. Ignored when `chat` is `NULL`.
#' @param batchSize Number of unique device names to classify per LLM request.
#'   Ignored when `chat` is `NULL`.
#'
#' @return A `tibble` with the original rows and columns of `data`, plus the 9
#'   classification columns.
#' @importFrom rlang .data
#' @export
classifyMedicalDevices <- function(chat = NULL,
                                   data,
                                   decider = NULL,
                                   deciderThreshold = list(
                                     is_medical_device = 0.9,
                                     device_class = 0.9,
                                     attributes = 0.9,
                                     taxonomies = 0.9
                                   ),
                                   maxRetries = 3L,
                                   batchSize = 15L) {

  if (is.null(chat) && is.null(decider)) {
    cli::cli_abort(c(
      "At least one of {.arg chat} or {.arg decider} must be provided.",
      "i" = "Supply an {.pkg ellmer} {.cls Chat} object, a {.pkg decisions} decider object, or both."
    ))
  }

  if (!is.null(chat) && !inherits(chat, "Chat")) {
    cli::cli_abort(c(
      "{.arg chat} must be an {.pkg ellmer} {.cls Chat} object or {.val NULL}.",
      "i" = "Create one with e.g. {.code ellmer::chat_ollama(model = \"qwen2.5:7b\")}."
    ))
  }

  if (!is.null(decider)) {
    rlang::check_installed("decisions", reason = "to use {.arg decider}")
    is_valid_decider <- any(grepl("decider|setup", class(decider), ignore.case = TRUE))
    if (!is_valid_decider) {
      cli::cli_abort(c(
        "{.arg decider} must be a {.pkg decisions} decider object or {.val NULL}.",
        "i" = "Create one with e.g. {.code decisions::decider_typesafe()} or {.code decisions::decider_systemone()}."
      ))
    }
  }

  required_threshold_groups <- c(
    "is_medical_device",
    "device_class",
    "attributes",
    "taxonomies"
  )
  if (!is.list(deciderThreshold) ||
      is.null(names(deciderThreshold)) ||
      length(deciderThreshold) != length(required_threshold_groups) ||
      !setequal(names(deciderThreshold), required_threshold_groups)) {
    cli::cli_abort(c(
      "{.arg deciderThreshold} must be a named list with exact names: {.val {required_threshold_groups}}.",
      "i" = "Example: {.code list(is_medical_device = 0.9, device_class = 0.9, attributes = 0.9, taxonomies = 0.9)}."
    ))
  }

  bad_thresholds <- vapply(
    deciderThreshold,
    function(x) !is.numeric(x) || length(x) != 1L || is.na(x) || x < 0 || x > 1,
    logical(1L)
  )
  if (any(bad_thresholds)) {
    cli::cli_abort(
      "All values in {.arg deciderThreshold} must be single numeric probabilities between 0 and 1 (invalid: {.val {names(deciderThreshold)[bad_thresholds]}})."
    )
  }

  if (!is.data.frame(data) || !"device_name" %in% names(data)) {
    cli::cli_abort(
      "{.arg data} must be a data.frame or tibble containing a {.col device_name} column."
    )
  }

  output_cols <- c(
    "is_medical_device",
    "device_class",
    "fda_medical_speciality",
    "mhra_medical_speciality",
    "ema_medical_speciality",
    "emdn_category",
    "is_implantable",
    "is_active",
    "is_software"
  )
  existing_cols <- intersect(output_cols, names(data))
  if (length(existing_cols) > 0L) {
    cli::cli_abort(
      "{.arg data} already contains output column{?s}: {.col {existing_cols}}. Rename or remove {?it/them} before classifying."
    )
  }

  maxRetries <- as.integer(maxRetries)
  if (length(maxRetries) != 1L || is.na(maxRetries) || maxRetries < 1L) {
    cli::cli_abort("{.arg maxRetries} must be a single positive integer.")
  }

  batchSize <- as.integer(batchSize)
  if (length(batchSize) != 1L || is.na(batchSize) || batchSize < 1L) {
    cli::cli_abort("{.arg batchSize} must be a single positive integer.")
  }

  # Short-code -> full-label lookup maps
  yes_no_map <- c("Y" = "yes", "N" = "no")

  class_map <- c(
    "I"     = "Class I",
    "IIa"   = "Class IIa",
    "IIb"   = "Class IIb",
    "III"   = "Class III",
    "IVD_A" = "IVD (Class A)",
    "IVD_B" = "IVD (Class B)",
    "IVD_C" = "IVD (Class C)",
    "IVD_D" = "IVD (Class D)"
  )

  fda_map <- c(
    "AN" = "Anesthesiology",
    "CV" = "Cardiovascular",
    "CH" = "Chemistry",
    "DE" = "Dental",
    "EN" = "Ear, Nose, and Throat (ENT)",
    "GU" = "Gastroenterology and Urology",
    "SU" = "General and Plastic Surgery",
    "GH" = "General Hospital",
    "HE" = "Hematology",
    "IM" = "Immunology",
    "NE" = "Neurology",
    "OB" = "Obstetrical and Gynecological",
    "OP" = "Ophthalmic",
    "OR" = "Orthopedic",
    "PA" = "Pathology",
    "PM" = "Physical Medicine",
    "RA" = "Radiology",
    "TX" = "Toxicology",
    "OT" = "Other"
  )

  mhra_map <- c(
    "ONC" = "Oncology, Haematology & Thrombotic Disease",
    "IMM" = "Immunology, Biocompatibility & Non-Clinical",
    "VID" = "Vaccines, Infectious Diseases & Diagnostics",
    "SMP" = "Senses, Movement & Pain",
    "NEU" = "Neuropsychiatric Disorders, Cognition & Mental Health",
    "MSK" = "Musculoskeletal, Trauma & Cosmetic",
    "RIC" = "Respiratory, Imaging & Critical Care",
    "CVF" = "Cardiovascular & Fluid Management",
    "MET" = "Metabolic & Renal Systems",
    "GNE" = "Gastrointestinal, Nutrition, Endocrine & Fertility",
    "OTH" = "Other"
  )

  ema_map <- c(
    "ORT" = "Orthopaedics, traumatology, rehabilitation, rheumatology",
    "CIR" = "Circulatory system",
    "NEU" = "Neurology",
    "RES" = "Respiratory system, anaesthesiology, intensive care",
    "END" = "Endocrinology and diabetes",
    "SUR" = "General and plastic surgery and dentistry",
    "OBG" = "Obstetrics and gynaecology, including reproductive medicine",
    "GAS" = "Gastroenterology and hepatology",
    "NEP" = "Nephrology and urology",
    "OPH" = "Ophthalmology",
    "IVD" = "In vitro diagnostic medical devices",
    "PAE" = "Paediatrics and rare diseases",
    "OTH" = "Other"
  )

  emdn_map <- c(
    "A"   = "A - Devices for Administration, Withdrawal and Collection",
    "B"   = "B - Haematology and Haemotransfusion Devices",
    "C"   = "C - Cardiocirculatory System Devices",
    "D"   = "D - Disinfectants, Antiseptics, Sterilising Agents and Detergents",
    "F"   = "F - Dialysis Devices",
    "G"   = "G - Gastrointestinal Devices",
    "H"   = "H - Suture Devices",
    "J"   = "J - Active-Implantable Devices",
    "K"   = "K - Endotherapy and Electrosurgical Devices",
    "L"   = "L - Reusable Surgical Instruments",
    "M"   = "M - Devices for General and Specialist Dressings",
    "N"   = "N - Nervous and Medullary Systems Devices",
    "P"   = "P - Implantable Prosthetic and Osteosynthesis Devices",
    "Q"   = "Q - Dental, Ophthalmologic and ENT Devices",
    "R"   = "R - Respiratory and Anaesthesia Devices",
    "S"   = "S - Sterilisation Devices",
    "T"   = "T - Patient Protective Equipment and Incontinence Aids",
    "U"   = "U - Devices for Urogenital System",
    "V"   = "V - Various Medical Devices",
    "W"   = "W - In Vitro Diagnostic Medical Devices",
    "X"   = "X - Products Without an Intended Medical Purpose (Annex XVI)",
    "Y"   = "Y - Devices for Persons with Disabilities",
    "Z"   = "Z - Medical Equipment and Related Accessories, Software and Consumables",
    "OTH" = "Other"
  )

  work_df <- dplyr::as_tibble(data) |>
    dplyr::mutate(..clean_device_name.. = stringr::str_squish(as.character(.data$device_name)))

  unique_concepts <- work_df |>
    dplyr::filter(!is.na(.data$..clean_device_name..), .data$..clean_device_name.. != "") |>
    dplyr::distinct(.data$..clean_device_name..) |>
    dplyr::pull(.data$..clean_device_name..)

  n_total <- nrow(work_df)
  n_unique <- length(unique_concepts)

  if (n_unique == 0L) {
    cli::cli_alert_warning(
      "No non-empty {.col device_name} values found in {.arg data}. Returning {.val NA} columns."
    )
    return(
      work_df |>
        dplyr::select(-"..clean_device_name..") |>
        dplyr::mutate(
          is_medical_device = NA_character_,
          device_class = NA_character_,
          fda_medical_speciality = NA_character_,
          mhra_medical_speciality = NA_character_,
          ema_medical_speciality = NA_character_,
          emdn_category = NA_character_,
          is_implantable = NA_character_,
          is_active = NA_character_,
          is_software = NA_character_
        )
    )
  }

  format_cost <- function(cost_num) {
    if (is.na(cost_num)) return("N/A")
    if (cost_num > 0 && cost_num < 0.01) return(sprintf("$%.4f", cost_num))
    sprintf("$%.2f", cost_num)
  }

  lookup <- dplyr::tibble(
    ..clean_device_name.. = unique_concepts,
    is_medical_device = NA_character_,
    device_class = NA_character_,
    fda_medical_speciality = NA_character_,
    mhra_medical_speciality = NA_character_,
    ema_medical_speciality = NA_character_,
    emdn_category = NA_character_,
    is_implantable = NA_character_,
    is_active = NA_character_,
    is_software = NA_character_
  )

  total_cost <- 0
  any_cost_available <- FALSE
  needs_llm_idx <- if (is.null(chat)) integer(0L) else seq_len(n_unique)

  # ---------------------------------------------------------------------------
  # STAGE 1: Optional decision model first pass (or sole classifier if chat = NULL)
  # ---------------------------------------------------------------------------
  if (!is.null(decider)) {
    cli::cli_alert_info(
      "Classifying {.val {n_unique}} unique concept{?s} across {.val {n_total}} row{?s} with {.arg decider}..."
    )

    q_defs <- .device_classifier_questions()
    decider_text <- paste("Clinical product name:", unique_concepts)

    # 1a. Eligibility gate (`dev`)
    dev_res <- decisions::decide(decider, q_defs$dev, text = decider_text)
    if (".cost" %in% names(dev_res) && any(!is.na(dev_res$.cost))) {
      total_cost <- total_cost + sum(dev_res$.cost, na.rm = TRUE)
      any_cost_available <- TRUE
    }

    dev_err <- if (".error" %in% names(dev_res)) !is.na(dev_res$.error) else rep(FALSE, n_unique)
    dev_class <- tolower(as.character(dev_res$.pred_class))
    dev_conf <- .decider_max_prob(dev_res, prefix = "")

    dev_yes <- !dev_err & !is.na(dev_class) & dev_class == "true"
    dev_no  <- !dev_err & !is.na(dev_class) & dev_class == "false"

    lookup$is_medical_device[dev_yes] <- "yes"
    lookup$is_medical_device[dev_no]  <- "no"

    # Non-devices keep NA for all downstream columns; only query details for devices
    detail_idx <- which(dev_yes)
    detail_conf_ok <- rep(TRUE, n_unique)
    detail_err <- rep(FALSE, n_unique)

    if (length(detail_idx) > 0L) {
      det_res <- decisions::decide(
        decider,
        q_defs$details,
        text = decider_text[detail_idx]
      )
      if (".cost" %in% names(det_res) && any(!is.na(det_res$.cost))) {
        total_cost <- total_cost + sum(det_res$.cost, na.rm = TRUE)
        any_cost_available <- TRUE
      }

      d_err <- if (".error" %in% names(det_res)) !is.na(det_res$.error) else rep(FALSE, length(detail_idx))
      detail_err[detail_idx] <- d_err

      map_choice <- function(col_name, lut) {
        raw <- as.character(det_res[[col_name]])
        out <- rep(NA_character_, length(raw))
        ok <- !is.na(raw) & raw %in% names(lut)
        out[ok] <- unname(lut[raw[ok]])
        out
      }

      map_noul <- function(col_name) {
        raw <- tolower(as.character(det_res[[col_name]]))
        dplyr::case_when(
          raw == "true"  ~ "yes",
          raw == "false" ~ "no",
          .default = NA_character_
        )
      }

      ok_rows <- !d_err
      if (any(ok_rows)) {
        idx_ok <- detail_idx[ok_rows]
        lookup$device_class[idx_ok]            <- map_choice("cls_.pred_class", class_map)[ok_rows]
        lookup$fda_medical_speciality[idx_ok]  <- map_choice("fda_.pred_class", fda_map)[ok_rows]
        lookup$mhra_medical_speciality[idx_ok] <- map_choice("mhra_.pred_class", mhra_map)[ok_rows]
        lookup$ema_medical_speciality[idx_ok]  <- map_choice("ema_.pred_class", ema_map)[ok_rows]
        lookup$emdn_category[idx_ok]           <- map_choice("emdn_.pred_class", emdn_map)[ok_rows]
        lookup$is_implantable[idx_ok]          <- map_noul("imp_.pred_class")[ok_rows]
        lookup$is_active[idx_ok]               <- map_noul("act_.pred_class")[ok_rows]
        lookup$is_software[idx_ok]             <- map_noul("sw_.pred_class")[ok_rows]
      }

      if (!is.null(chat)) {
        q_thresholds <- c(
          cls  = deciderThreshold$device_class,
          fda  = deciderThreshold$taxonomies,
          mhra = deciderThreshold$taxonomies,
          ema  = deciderThreshold$taxonomies,
          emdn = deciderThreshold$taxonomies,
          imp  = deciderThreshold$attributes,
          act  = deciderThreshold$attributes,
          sw   = deciderThreshold$attributes
        )

        per_q_ok <- lapply(names(q_defs$details), function(q) {
          p_q <- .decider_max_prob(det_res, prefix = paste0(q, "_"))
          !is.na(p_q) & p_q >= q_thresholds[[q]]
        })
        detail_conf_ok[detail_idx] <- Reduce("&", per_q_ok)
      }
    }

    if (!is.null(chat)) {
      logic_ok <- .check_device_logic(lookup)
      dev_conf_ok <- !is.na(dev_conf) & dev_conf >= deciderThreshold$is_medical_device

      needs_review <- dev_err |
        !dev_conf_ok |
        (dev_yes & (detail_err | !detail_conf_ok)) |
        !logic_ok

      needs_llm_idx <- which(needs_review)
      n_llm_routed <- length(needs_llm_idx)
      n_resolved <- n_unique - n_llm_routed
      pct_llm <- sprintf("%.1f%%", 100 * n_llm_routed / n_unique)
      pct_resolved <- sprintf("%.1f%%", 100 * n_resolved / n_unique)

      cli::cli_alert_info(
        "Decider resolved {.val {n_resolved}}/{.val {n_unique}} ({.val {pct_resolved}}) unique concept{?s}; passing {.val {n_llm_routed}}/{.val {n_unique}} ({.val {pct_llm}}) to {.arg chat} for review."
      )
    }
  }

  # ---------------------------------------------------------------------------
  # STAGE 2: LLM via ellmer (all items if decider is NULL, or flagged items only)
  # ---------------------------------------------------------------------------
  if (!is.null(chat) && length(needs_llm_idx) > 0L) {
    llm_concepts <- unique_concepts[needs_llm_idx]
    n_llm <- length(llm_concepts)

    batch_schema <- ellmer::type_object(
      "Batch classification results for a numbered list of candidate medical device items.",
      items = ellmer::type_array(
        description = "One classification object for each numbered item in the prompt.",
        items = ellmer::type_object(
          id = ellmer::type_integer(
            description = "Exact integer ID (1, 2, ...) matching the input list."
          ),
          dev = ellmer::type_enum(
            values = names(yes_no_map),
            description = "'Y' if regulated medical device (incl. IVD, Annex XVI, ancillary medicinal substance); 'N' otherwise."
          ),
          type = ellmer::type_string(
            description = "3 to 6 word summary of what the item is."
          ),
          fda = ellmer::type_enum(
            values = c(names(fda_map), "NA"),
            description = "FDA speciality code, or 'NA' if dev is 'N'."
          ),
          mhra = ellmer::type_enum(
            values = c(names(mhra_map), "NA"),
            description = "MHRA speciality code, or 'NA' if dev is 'N'."
          ),
          ema = ellmer::type_enum(
            values = c(names(ema_map), "NA"),
            description = "EMA Expert Panel code, or 'NA' if dev is 'N'."
          ),
          emdn = ellmer::type_enum(
            values = c(names(emdn_map), "NA"),
            description = "Top-level EMDN code (A-Z or OTH), or 'NA' if dev is 'N'."
          ),
          cls = ellmer::type_enum(
            values = c(names(class_map), "NA"),
            description = "EU/UK MDR or IVDR risk class code, or 'NA' if dev is 'N'."
          ),
          imp = ellmer::type_enum(
            values = c(names(yes_no_map), "NA"),
            description = "'Y' if implantable, 'N' otherwise, or 'NA' if dev is 'N'."
          ),
          act = ellmer::type_enum(
            values = c(names(yes_no_map), "NA"),
            description = "'Y' if active/powered or SaMD, 'N' if passive, or 'NA' if dev is 'N'."
          ),
          sw = ellmer::type_enum(
            values = c(names(yes_no_map), "NA"),
            description = "'Y' if standalone SaMD, 'N' otherwise, or 'NA' if dev is 'N'."
          )
        )
      )
    )

    base_chat <- chat$clone()
    base_chat$set_turns(list())
    base_chat$set_system_prompt(.device_classifier_system_prompt())

    batches <- split(llm_concepts, ceiling(seq_along(llm_concepts) / batchSize))

    if (is.null(decider)) {
      cli::cli_alert_info(
        "Found {.val {n_unique}} unique concept{?s} across {.val {n_total}} row{?s} ({.val {length(batches)}} batch{?es} of up to {.val {batchSize}}; max retries: {.val {maxRetries}})."
      )
    }

    extract_call_cost <- function(ch) {
      if (!is.function(ch$get_cost)) return(NA_real_)
      cost_val <- tryCatch(
        as.numeric(ch$get_cost(include = "all")),
        error = function(e) NA_real_
      )
      if (length(cost_val) == 1L && !is.na(cost_val)) cost_val else NA_real_
    }

    classify_batch <- function(concepts_vec) {
      n_b <- length(concepts_vec)
      out_is_device <- rep(NA_character_, n_b)
      out_class <- rep(NA_character_, n_b)
      out_fda_spec <- rep(NA_character_, n_b)
      out_mhra_spec <- rep(NA_character_, n_b)
      out_ema_spec <- rep(NA_character_, n_b)
      out_emdn_cat <- rep(NA_character_, n_b)
      out_implantable <- rep(NA_character_, n_b)
      out_active <- rep(NA_character_, n_b)
      out_software <- rep(NA_character_, n_b)
      pending_idx <- seq_len(n_b)
      batch_cost <- 0
      has_cost_data <- FALSE

      required_fields <- c(
        "id", "dev", "cls", "fda", "mhra", "ema", "emdn", "imp", "act", "sw"
      )

      for (attempt in seq_len(maxRetries)) {
        if (length(pending_idx) == 0L) break

        curr_concepts <- concepts_vec[pending_idx]
        prompt_lines <- paste0(seq_along(curr_concepts), ": ", curr_concepts)
        prompt_text <- paste(
          "Classify each numbered item using the defined short codes and return the matching id for every item:",
          paste(prompt_lines, collapse = "\n"),
          sep = "\n"
        )

        ch <- base_chat$clone()
        res <- tryCatch(
          ch$chat_structured(prompt_text, type = batch_schema, echo = "none"),
          error = function(e) {
            if (attempt == 1L) cli::cli_alert_warning("API error: {conditionMessage(e)}")
            NULL
          }
        )

        attempt_cost <- extract_call_cost(ch)
        if (!is.na(attempt_cost)) {
          batch_cost <- batch_cost + attempt_cost
          has_cost_data <- TRUE
        }

        items_df <- if (is.list(res) && !is.null(res$items)) res$items else NULL

        if (is.data.frame(items_df) && all(required_fields %in% names(items_df))) {
          for (r in seq_len(nrow(items_df))) {
            item_id  <- suppressWarnings(as.integer(items_df$id[[r]]))
            is_dev   <- toupper(trimws(as.character(items_df$dev[[r]])))
            d_cls    <- trimws(as.character(items_df$cls[[r]]))
            fda_spc  <- toupper(trimws(as.character(items_df$fda[[r]])))
            mhra_spc <- toupper(trimws(as.character(items_df$mhra[[r]])))
            ema_spc  <- toupper(trimws(as.character(items_df$ema[[r]])))
            emdn_cat <- toupper(trimws(as.character(items_df$emdn[[r]])))
            is_imp   <- toupper(trimws(as.character(items_df$imp[[r]])))
            is_act   <- toupper(trimws(as.character(items_df$act[[r]])))
            is_sw    <- toupper(trimws(as.character(items_df$sw[[r]])))

            if (!is.na(item_id) &&
                item_id >= 1L &&
                item_id <= length(curr_concepts) &&
                !is.na(is_dev) && is_dev %in% names(yes_no_map)) {
              orig_pos <- pending_idx[[item_id]]

              if (is_dev == "N") {
                out_is_device[[orig_pos]]   <- "no"
                out_class[[orig_pos]]       <- NA_character_
                out_fda_spec[[orig_pos]]    <- NA_character_
                out_mhra_spec[[orig_pos]]   <- NA_character_
                out_ema_spec[[orig_pos]]    <- NA_character_
                out_emdn_cat[[orig_pos]]    <- NA_character_
                out_implantable[[orig_pos]] <- NA_character_
                out_active[[orig_pos]]      <- NA_character_
                out_software[[orig_pos]]    <- NA_character_
              } else if (!is.na(d_cls) && d_cls %in% names(class_map) &&
                         !is.na(fda_spc) && fda_spc %in% names(fda_map) &&
                         !is.na(mhra_spc) && mhra_spc %in% names(mhra_map) &&
                         !is.na(ema_spc) && ema_spc %in% names(ema_map) &&
                         !is.na(emdn_cat) && emdn_cat %in% names(emdn_map) &&
                         !is.na(is_imp) && is_imp %in% names(yes_no_map) &&
                         !is.na(is_act) && is_act %in% names(yes_no_map) &&
                         !is.na(is_sw) && is_sw %in% names(yes_no_map)) {
                cand <- dplyr::tibble(
                  is_medical_device       = "yes",
                  device_class            = unname(class_map[[d_cls]]),
                  fda_medical_speciality  = unname(fda_map[[fda_spc]]),
                  mhra_medical_speciality = unname(mhra_map[[mhra_spc]]),
                  ema_medical_speciality  = unname(ema_map[[ema_spc]]),
                  emdn_category           = unname(emdn_map[[emdn_cat]]),
                  is_implantable          = unname(yes_no_map[[is_imp]]),
                  is_active               = unname(yes_no_map[[is_act]]),
                  is_software             = unname(yes_no_map[[is_sw]])
                )

                if (.check_device_logic(cand) || attempt == maxRetries) {
                  out_is_device[[orig_pos]]   <- cand$is_medical_device
                  out_class[[orig_pos]]       <- cand$device_class
                  out_fda_spec[[orig_pos]]    <- cand$fda_medical_speciality
                  out_mhra_spec[[orig_pos]]   <- cand$mhra_medical_speciality
                  out_ema_spec[[orig_pos]]    <- cand$ema_medical_speciality
                  out_emdn_cat[[orig_pos]]    <- cand$emdn_category
                  out_implantable[[orig_pos]] <- cand$is_implantable
                  out_active[[orig_pos]]      <- cand$is_active
                  out_software[[orig_pos]]    <- cand$is_software
                }
              }
            }
          }
        }

        pending_idx <- which(
          is.na(out_is_device) |
            (out_is_device == "yes" &
               (is.na(out_class) |
                  is.na(out_fda_spec) |
                  is.na(out_mhra_spec) |
                  is.na(out_ema_spec) |
                  is.na(out_emdn_cat) |
                  is.na(out_implantable) |
                  is.na(out_active) |
                  is.na(out_software)))
        )

        if (length(pending_idx) > 0L && attempt < maxRetries) {
          Sys.sleep(0.5 * attempt)
        }
      }

      list(
        df = dplyr::tibble(
          ..clean_device_name..   = concepts_vec,
          is_medical_device       = out_is_device,
          device_class            = out_class,
          fda_medical_speciality  = out_fda_spec,
          mhra_medical_speciality = out_mhra_spec,
          ema_medical_speciality  = out_ema_spec,
          emdn_category           = out_emdn_cat,
          is_implantable          = out_implantable,
          is_active               = out_active,
          is_software             = out_software
        ),
        cost = if (has_cost_data) batch_cost else NA_real_
      )
    }

    n_processed <- 0L
    n_llm_errors <- 0L
    cost_str <- if (any_cost_available) format_cost(total_cost) else "$0.00"
    results_list <- vector("list", length(batches))

    pb_format <- paste0(
      "{cli::pb_bar} {cli::pb_percent} | ",
      "{cli::pb_current}/{cli::pb_total} | ",
      "{cli::pb_extra$cost} | ",
      "Err: {cli::pb_extra$errors} | ",
      "ETA: {cli::pb_eta}"
    )

    pb_id <- cli::cli_progress_bar(
      total = n_llm,
      format = pb_format,
      extra = list(cost = cost_str, errors = n_llm_errors),
      clear = TRUE,
      auto_terminate = TRUE
    )

    on.exit(cli::cli_progress_done(id = pb_id, result = "clear"), add = TRUE)

    for (b_idx in seq_along(batches)) {
      batch_out <- classify_batch(batches[[b_idx]])
      batch_res <- batch_out$df
      results_list[[b_idx]] <- batch_res

      if (!is.na(batch_out$cost)) {
        total_cost <- total_cost + batch_out$cost
        any_cost_available <- TRUE
        cost_str <- format_cost(total_cost)
      } else if (!any_cost_available) {
        cost_str <- "N/A"
      }

      n_processed <- n_processed + nrow(batch_res)
      batch_errors <- sum(
        is.na(batch_res$is_medical_device) |
          (batch_res$is_medical_device == "yes" &
             (is.na(batch_res$device_class) |
                is.na(batch_res$fda_medical_speciality) |
                is.na(batch_res$mhra_medical_speciality) |
                is.na(batch_res$ema_medical_speciality) |
                is.na(batch_res$emdn_category) |
                is.na(batch_res$is_implantable) |
                is.na(batch_res$is_active) |
                is.na(batch_res$is_software)))
      )
      n_llm_errors <- n_llm_errors + batch_errors

      cli::cli_progress_update(
        set = n_processed,
        extra = list(cost = cost_str, errors = n_llm_errors),
        id = pb_id,
        force = (n_processed == n_llm)
      )
    }

    cli::cli_progress_done(id = pb_id)
    on.exit(NULL)

    llm_lookup <- purrr::list_rbind(results_list)
    lookup[needs_llm_idx, output_cols] <- llm_lookup[, output_cols]
  }

  # ---------------------------------------------------------------------------
  # FINAL VALIDATION & SUMMARY
  # ---------------------------------------------------------------------------
  non_dev <- !is.na(lookup$is_medical_device) & lookup$is_medical_device == "no"
  if (any(non_dev)) {
    lookup[non_dev, setdiff(output_cols, "is_medical_device")] <- NA_character_
  }

  n_errors <- sum(
    is.na(lookup$is_medical_device) |
      (lookup$is_medical_device == "yes" &
         (is.na(lookup$device_class) |
            is.na(lookup$fda_medical_speciality) |
            is.na(lookup$mhra_medical_speciality) |
            is.na(lookup$ema_medical_speciality) |
            is.na(lookup$emdn_category) |
            is.na(lookup$is_implantable) |
            is.na(lookup$is_active) |
            is.na(lookup$is_software)))
  )
  n_logic_issues <- sum(!.check_device_logic(lookup) & !is.na(lookup$is_medical_device))
  n_succeeded <- n_unique - n_errors

  final_cost_msg <- if (any_cost_available) {
    paste0(" | Total cost: ", format_cost(total_cost))
  } else {
    ""
  }

  if (n_errors == 0L && n_logic_issues == 0L) {
    cli::cli_alert_success(
      "Processed {.val {n_unique}}/{.val {n_unique}} unique concept{?s} ({.val {n_succeeded}} succeeded, {.val 0} errors{final_cost_msg})."
    )
  } else {
    cli::cli_alert_warning(
      "Processed {.val {n_unique}}/{.val {n_unique}} unique concept{?s} ({.val {n_succeeded}} succeeded, {.val {n_errors}} error{?s}, {.val {n_logic_issues}} logical-check warning{?s}{final_cost_msg})."
    )
  }

  work_df |>
    dplyr::left_join(lookup, by = "..clean_device_name..") |>
    dplyr::select(-"..clean_device_name..")
}
.device_classifier_system_prompt <- function() {
  paste(
    "You are an EU/UK MDR, IVDR, EMA, EMDN, MHRA, and FDA medical device regulatory specialist.",
    "Classify EVERY numbered clinical product name independently (ignore adjacent items) using the exact short codes below.",
    "Fields: `id` (input integer), `dev` (Y/N), `type` (3-6 word description), `fda` (1A), `mhra` (1B), `ema` (1C), `emdn` (1D), `cls` (2A/2B), `imp`/`act`/`sw` (Y/N, 2C). If `dev`='N', set `fda`..`sw` to 'NA'.",
    "",
    "### 0. ELIGIBILITY (`dev`)",
    "- `N`: topical creams/ointments/emollients/lotions/gels/bath additives/shampoos/barrier creams/sunscreens; pharmaceuticals/medicines (tablets, injections, IV drugs, vaccines, API eye/ear/nasal drops); integral single-use drug-device medicines (pre-filled drug syringes/insulin/GLP-1 pens, adrenaline auto-injectors, drug inhalers/nebules); nutritional/enteral feeds, thickeners, vitamins; cosmetics/toiletries/soaps/toothpastes; staff uniforms/scrubs, paper towels, consumer fitness trackers.",
    "- `Y`: physical/mechanical/diagnostic regulated devices (implants, instruments, catheters, empty syringes/needles, dressings, ostomy/incontinence, compression hosiery, IVD assays/strips/meters/analysers, ventilators, imaging, SaMD, internal surgical haemostats/sealants); physical-action lubricating eye drops (e.g. sodium hyaluronate/carbomer), saline nasal sprays, earwax drops; Rule 14 ancillary-medicinal devices (drug-eluting stents, antibiotic bone cement, heparin catheters, silver/iodine/honey dressings); EU MDR Annex XVI (dermal fillers, non-corrective cosmetic contact lenses).",
    "",
    "### 1A. FDA (`fda`; by regulatory anatomy/function, not surgeon type)",
    "- AN (Anesthesiology): ventilators, anaesthesia workstations/vaporisers, ET tubes, epidural needles, pulse oximeters/capnographs (NOT tracheostomy/LMA -> EN).",
    "- CV (Cardiovascular): pacemakers/ICDs/CRT, heart valves, stents, balloons, cardiac guidewires/ablation, vascular grafts, dedicated ECG/haemodynamic monitors (NOT multi-parameter bedside/ICU monitors -> GH).",
    "- CH (Chemistry): clinical chemistry/blood gas/HbA1c/lipid/electrolyte analysers, glucose/ketone meters & strips, urine chemistry dipsticks (NOT empty urine specimen pots -> PA).",
    "- DE (Dental): dental implants, handpieces, orthodontics, amalgam/composites, synthetic dental bone grafts, endodontic files.",
    "- EN (ENT): hearing aids, cochlear implants, tympanostomy tubes, nasal packing/dilators, saline nasal sprays, earwax drops, LMAs, tracheostomy tubes, ENT endoscopes, otoscopes.",
    "- GU (GI & Urology): GI endoscopes, ERCP, lithotripters, haemodialysis/CRRT machines & dialysers, Foley/urinary catheters, ureteral stents, nephrostomy, PEG/NG feeding tubes, ostomy.",
    "- SU (General/Plastic Surgery): breast implants/expanders, dermal fillers, hernia/soft-tissue mesh, sutures, staplers, wound dressings/NPWT, electrosurgical, trocars, scalpels, sterile surgical gloves, internal absorbable haemostats/sealants (NOT dural grafts -> NE).",
    "- GH (General Hospital): beds, multi-parameter bedside/ICU monitors, infusion/syringe pumps, IV sets/cannulas, thermometers, hypodermic syringes/needles, non-sterile exam gloves, patient lifts, sharps containers, neonatal incubators/phototherapy.",
    "- HE (Hematology): coagulation/INR analysers & strips, CBC counters, haemoglobinometers, blood grouping, blood collection/transfusion bags, blood bank centrifuges (NOT general lab centrifuges -> PA).",
    "- IM (Immunology): viral/bacterial serology, PCR/NAT infectious assays (HIV/Hep/SARS-CoV-2/flu), blood culture media, micro susceptibility, autoimmune/allergy kits.",
    "- NE (Neurology): brain/spinal cord/dura/nerves/CSF + psychiatric SaMD: DBS, SCS/VNS, CSF shunts, dural grafts, ICP monitors, aneurysm coils/flow diverters, EEG, IONM, CBT/mental-health SaMD (NEVER structural spinal bone screws/rods/fusion cages -> OR).",
    "- OB (OB/GYN): foetal CTG monitors, IUDs, pessaries, colposcopes, speculums, obstetrical forceps/vacuums, hysteroscopes, endometrial ablation, home pregnancy/ovulation tests.",
    "- OP (Ophthalmic): contact lenses & care/disinfecting solutions, lubricating eye drops, IOLs, phaco, ophthalmic lasers/tonometers/viscoelastics/knives.",
    "- OR (Orthopedic): STRICTLY internal/surgical bone, joint & structural spine hardware (incl. neurosurgeon-placed spine implants): joint replacements, plates/screws/nails, pedicle screws/rods, interbody cages/disc prostheses, bone cement, arthroscopy (NEVER external braces/orthoses -> PM).",
    "- PA (Pathology): histopathology processors/microtomes/cryostats/stainers, IHC, cytology, general lab centrifuges, evacuated blood tubes, specimen containers/pots.",
    "- PM (Physical Medicine): wheelchairs, TENS, NMES, therapeutic ultrasound/diathermy, traction, external limb prostheses/orthoses/braces, crutches/walkers.",
    "- RA (Radiology): CT/MRI/X-ray/C-arms/diagnostic ultrasound/mammography/PET/linacs/radiology AI (NOT imaging-guided catheters/stents; NOT physical therapy ultrasound -> PM).",
    "- TX (Toxicology): drug-of-abuse screens, TDM, blood alcohol/ethanol, heavy metal/poisoning assays.",
    "- OT (Other): CSSD autoclaves, instrument disinfectants, facility equipment, cross-speciality software/consumables.",
    "",
    "### 1B. MHRA (`mhra`)",
    "- ONC (Oncology/Haematology/Thrombosis): tumour ablation, radiotherapy, apheresis, organ perfusion, coagulation/INR, blood bags, automated haematology analysers.",
    "- IMM (Immunology/Biocompatibility): biocompatibility materials, wound dressings, absorbable haemostats/sealants, combination-device materials, surgical sutures.",
    "- VID (Vaccines/ID/Diagnostics): IVD analysers (NOT haematology/coagulation or glucose/ketone), lateral-flow/rapid tests (incl. pregnancy/ID), PCR/micro, specimen collection (blood tubes/swabs/pots), pathology/histology.",
    "- SMP (Senses/Movement/Pain): SCS/peripheral neurostimulators (NOT DBS/VNS -> NEU), TENS, cochlear implants, hearing aids, ENT airways (tracheostomy/LMA) & sprays/instruments, ophthalmic/contact lenses & solutions/lubricating eye drops/IOLs.",
    "- NEU (Neuropsychiatric/Cognition): DBS, VNS, EEG/ICP/IONM, CSF shunts, dural grafts, neurovascular coils, digital mental-health/neuro SaMD.",
    "- MSK (MSK/Trauma/Cosmetic): joint replacements, nails/plates/screws, spinal screws/cages, maxillofacial/dental implants & instruments, external orthoses/braces, breast implants/expanders, dermal fillers/cosmetic implants.",
    "- RIC (Respiratory/Imaging/Critical Care): ventilators, CPAP/BiPAP, anaesthesia, ET tubes, pulse oximeters/capnographs, multi-parameter ICU monitors (NOT foetal CTG -> GNE), neonatal incubators/phototherapy, diagnostic imaging & imaging AI.",
    "- CVF (Cardiovascular & Fluid): pacemakers/ICDs, stents, heart valves/TAVI, balloons, vascular grafts, IV infusion/syringe pumps, IV sets/cannulas, hypodermic syringes.",
    "- MET (Metabolic & Renal): CGMs, blood glucose/ketone meters & strips, insulin pumps, haemodialysis/CRRT, urinary/Foley/renal catheters, ureteral stents, nephrostomy.",
    "- GNE (GI/Nutrition/Endocrine/Fertility): hernia/pelvic mesh, non-hormonal IUDs, OB/GYN (incl. foetal CTG, pessaries, speculums, contraception apps), GI endoscopes, PEG/NG feeding tubes, ostomy.",
    "- OTH (Other): autoclaves, disinfectants, electrosurgical generators, trocars, reusable hand instruments (scalpels), gloves, beds, wheelchairs, facility/cross-speciality.",
    "",
    "### 1C. EMA (`ema`)",
    "- ORT (Orthopaedics/Rehab): joint replacements, plates/screws/nails, spinal screws/cages, wheelchairs, external orthoses/braces, TENS/rehab.",
    "- CIR (Circulatory): pacemakers/ICDs, valves/TAVI, stents, balloons, grafts, cardiac ablation, ECG/haemodynamic monitors, cardiac SaMD.",
    "- NEU (Neurology): DBS, SCS/VNS, CSF shunts, dural grafts, aneurysm coils, EEG/ICP/IONM, stroke/neuro AI, psychiatric CBT SaMD.",
    "- RES (Respiratory/Anaesthesia/ICU): ventilators, CPAP/BiPAP, anaesthesia, ET/tracheostomy tubes, LMAs, pulse oximeters/capnographs, ICU monitors, ICU infusion pumps (NOT general hypodermic syringes/needles/peripheral IV cannulas -> OTH).",
    "- END (Endocrinology/Diabetes): CGMs, insulin pumps, empty insulin pens/needles, non-IVD endocrine (glucose/ketone meters & strips -> IVD).",
    "- SUR (Surgery & Dentistry): breast implants/expanders, dermal fillers, hernia/soft-tissue mesh, sutures, staplers, dressings/NPWT, internal haemostats/sealants, electrosurgical, trocars, reusable scalpels, sterile surgical gloves, ALL dental.",
    "- OBG (OB/GYN): IUDs, foetal CTG, pessaries/speculums, hysteroscopes, endometrial ablation, fertility/ART.",
    "- GAS (GI/Hepatology): GI endoscopes, ERCP, PEG/NG feeding tubes, ostomy, biliary stents.",
    "- NEP (Nephrology/Urology): haemodialysis/CRRT, Foley/urinary catheters, ureteral stents, nephrostomy, lithotripters.",
    "- OPH (Ophthalmology): contact lenses & care solutions, lubricating eye drops, IOLs, phaco, ophthalmic lasers/tonometers/instruments.",
    "- IVD: STRICTLY `IVD_A`-`IVD_D` (glucose/ketone meters & strips, INR strips, pregnancy tests, lab analysers, PCR, IVD specimen tubes/pots; NEVER MDR blood transfusion bags -> OTH).",
    "- PAE (Paediatrics/Rare): neonatal/paediatric-specific (incubators, phototherapy, paediatric implants/catheters) or orphan/rare-disease.",
    "- OTH (Other): general hospital/facility, hypodermic syringes/needles, peripheral IV cannulas, non-sterile exam gloves, blood transfusion bags, radiology/imaging (CT/MRI/X-ray/US), ENT/hearing (hearing aids, cochlear implants, otoscopes), autoclaves/disinfectants.",
    "",
    "### 1D. EMDN (`emdn`; single letter A-Z or `OTH`)",
    "- A (Admin/Withdrawal): needles, syringes, IV cannulas/infusion sets, ostomy bags, drains, enteral feeding sets.",
    "- B (Haematology): blood collection/transfusion bags, apheresis/autotransfusion consumables, blood warmers.",
    "- C (Cardiocirculatory): non-active vascular catheters, balloons, guidewires, ablation, extracorporeal consumables (NOT active implants [J] or valves/stents/grafts [P]).",
    "- D (Disinfectants/Sterilising Agents): chemical disinfectants, instrument detergents, cold-sterilising solutions (NOT contact lens solutions -> Q).",
    "- F (Dialysis): dialysis filters/dialysers/tubing/catheters/CRRT consumables (NOT machines -> Z).",
    "- G (GI): PEG/NG feeding tubes, GI catheters/probes/endoscopic consumables, biliary/oesophageal stents.",
    "- H (Sutures): absorbable/non-absorbable sutures, staplers, clips.",
    "- J (Active-Implantable): pacemakers, ICDs, CRT, DBS, SCS/VNS, cochlear implants, implantable drug pumps.",
    "- K (Endotherapy/Electrosurgical): trocars, electrosurgical pencils/electrodes, ultrasonic scalpels, endoscopic forceps/snares.",
    "- L (Reusable Surgical Instruments): reusable scalpels, forceps, clamps, retractors, scissors, ortho/dental hand instruments.",
    "- M (Dressings): bandages, gauzes, transparent film/NPWT dressings, compression hosiery, internal absorbable haemostats/sealants.",
    "- N (Nervous): non-active neurosurgical consumables, CSF shunts, dural grafts, ICP probes, aneurysm coils.",
    "- P (Implantable Prosthetic/Osteosynthesis): non-active medical implants: joint replacements, plates/screws/nails, spinal cages/pedicle screws, heart valves, stents/grafts, reconstructive breast implants/expanders, mesh, IOLs, dental implants.",
    "- Q (Dental/Ophthalmic/ENT): corrective contact lenses & care solutions, lubricating eye drops, dental handpieces/fillings/composites/orthodontics, ophthalmic viscoelastics/knives, tympanostomy, nasal packing/saline sprays, ENT consumables (NOT IOLs [P], cochlear [J], cosmetic lenses [X], powered otoscopes/intraoral scanners [Z]).",
    "- R (Respiratory/Anaesthesia): ET/tracheostomy tubes, LMAs, breathing circuits, O2 masks, humidifiers, epidural/spinal kits (NOT ventilators/anaesthesia machines -> Z).",
    "- S (Sterilisation): wraps, pouches, indicators, containers (NOT autoclaves -> Z).",
    "- T (PPE/Incontinence): surgical/exam gloves, drapes/gowns, masks, incontinence pads.",
    "- U (Urogenital): Foley/urinary catheters, ureteral stents, nephrostomy, IUDs, pessaries/speculums, obstetric consumables.",
    "- V (Various): general consumables not A-U (thermometers, stethoscopes, sharps containers, ultrasound/lubricating gel).",
    "- W (IVD): ALL IVD assays, strips/meters, reagents, analysers, IVD specimen tubes/pots.",
    "- X (Annex XVI Non-Medical/Aesthetic): non-corrective cosmetic contact lenses, aesthetic-only dermal fillers/implants, aesthetic liposuction/IPL/laser hair-or-tattoo removal, non-medical brain stimulation.",
    "- Y (Disability): wheelchairs, walkers, crutches, external prostheses/orthoses/braces, hearing aids.",
    "- Z (Equipment/Software): powered capital equipment, powered/battery handheld diagnostics (otoscopes, intraoral scanners), standalone SaMD (CT/MRI/X-ray/US, ventilators, anaesthesia, dialysis machines, infusion pumps, monitors, defibrillators, electrosurgical generators, beds, autoclaves, TENS, AI SaMD).",
    "- OTH: fallback only.",
    "",
    "### 2A. EU/UK MDR RISK CLASS (`cls`)",
    "- I: non-invasive intact-skin devices, simple reusable hand instruments, visible-spectrum diagnostic illuminators, and Class I optical scanners (Rules 1/5/6/10/13: beds, wheelchairs, manual scalpels, forceps, reusable metal mouth mirrors, stethoscopes, non-sterile intact-skin bandages, speculums, LED otoscopes, original optical intraoral scanners). NEVER implantable, absorbable, sterile invasive, wound micro-environment film dressings, or biological/animal-derived.",
    "- IIa: transient/short-term invasive (<30d) body-orifice devices (Rule 5: LMAs, tracheostomy); sterile transparent film dressings (Rule 4); lubricating eye drops (Rule 5/21); dental fillings; general autoclaves/sterilisers (Rule 16; NOT high-level disinfectants/final sterilisers for invasive devices -> IIb); standard active diagnostics/monitors & non-critical SaMD (Rules 10/11: ALL non-ionising diagnostic imaging incl. MRI scanners & diagnostic ultrasound, IONM, ECG/foetal CTG, TENS, radiology/stroke triage AI, ECG screening, CBT SaMD); hypodermic syringes, IV cannulas, Foley catheters, hearing aids, contact lenses.",
    "- IIb: long-term osteosynthesis/soft-tissue/ophthalmic implants (IOLs = IIb NOT III; plates/screws, pedicle screws/rods, nails, ureteral stents; NOT surgical hernia mesh -> III); critical vital-signs monitors (Rule 10: ICU multi-parameter monitors, pulse oximeters); contraception/serious-deterioration SaMD (Rule 11); high-energy active therapeutic/life-support (Rule 9: therapeutic ultrasound, ICU ventilators, infusion pumps, electrosurgical, defibrillators); high-level chemical disinfectants & invasive-device final sterilisers (Rule 16: OPA, invasive autoclaves); contact lens disinfecting solutions (Rule 16); ionising radiology (X-ray/CT; NOT MRI -> IIa); blood bags.",
    "- III: Rules 8/14/18: all active implants (pacemakers, ICDs, DBS, SCS/VNS, cochlear); CV implants (valves, stents, aneurysm coils); ancillary-medicinal devices (DES, antibiotic bone cement, silver/iodine dressings); CNS implants (CSF shunts, dural grafts); total/partial joint replacements; spinal interbody cages & disc replacements; breast implants/expanders; surgical hernia/pelvic mesh; contraceptive IUDs; absorbable sutures; internal absorbable haemostats/sealants/collagen/gelatin/thrombin.",
    "",
    "### 2B. EU/UK IVDR RISK CLASS (`cls`; human specimens outside body; always `ema=IVD`, `emdn=W`, `imp=N`)",
    "- IVD_A: Rule 5(b) ALL lab instruments & automated IVD analysers themselves, blood collection tubes, specimen pots, buffers, standard culture media.",
    "- IVD_B: Rule 6 home pregnancy/ovulation, urine dipsticks, drug-of-abuse screens, ethanol assays, routine chemistry/thyroid/vitamin.",
    "- IVD_C: blood glucose meters & glucose/ketone strips, coagulation/INR self-test, companion diagnostics, cancer markers (PSA, FOBT/FIT), prenatal/congenital, non-D infectious (SARS-CoV-2, flu, STI).",
    "- IVD_D: blood/transplant screening & high-consequence pathogens (HIV, HBV, HCV, HTLV, Syphilis, Ebola), high-risk ABO/Rh/Kell blood grouping & tissue typing.",
    "",
    "### 2C. ATTRIBUTES (`imp`, `act`, `sw`)",
    "- `imp`: 'Y' if surgically/clinically introduced & remains post-procedure or >=30d (incl. IOLs, IUDs, pessaries, PEG, internal absorbable haemostats/sealants, jawbone dental implants). 'N' for external, IVD, syringes, dressings, drops, short-term <30d catheters (Foley/NG), equipment, SaMD, tooth-surface dental restoratives (fillings/composites/crowns/brackets).",
    "- `act`: 'Y' if powered (mains/battery/non-body/non-gravity, incl. digital battery home test readers) OR SaMD. 'N' for passive mechanical/implants/strips alone/syringes/catheters/drops/dressings.",
    "- `sw`: 'Y' ONLY for standalone SaMD/medical apps/DTx/AI CDS (always `act=Y, imp=N`). 'N' for physical hardware even with embedded firmware.",
    "",
    "### 3. CALIBRATION EXAMPLES",
    "Item | dev | type | fda | mhra | ema | emdn | cls | imp | act | sw",
    "Topical emollient cream 500g | N | Topical emollient cream (non-device) | NA | NA | NA | NA | NA | NA | NA | NA",
    "Oral nutritional supplement milkshake 220ml | N | Oral nutritional supplement drink (non-device) | NA | NA | NA | NA | NA | NA | NA | NA",
    "Pre-filled adrenaline 300mcg auto-injector | N | Pre-filled adrenaline auto-injector (non-device) | NA | NA | NA | NA | NA | NA | NA | NA",
    "Sodium hyaluronate 0.2% lubricating eye drops | Y | Sodium hyaluronate lubricating eye drops | OP | SMP | OPH | Q | IIa | N | N | N",
    "Self-testing capillary blood glucose test strips | Y | Self-testing blood glucose diagnostic strips | CH | MET | IVD | W | IVD_C | N | N | N",
    "Point-of-care prothrombin time INR test strips | Y | Point-of-care coagulation INR test strips | HE | ONC | IVD | W | IVD_C | N | N | N",
    "Rapid urine hCG pregnancy test cassette | Y | Home urine hCG pregnancy test | OB | VID | IVD | W | IVD_B | N | N | N",
    "Silicone breast reconstruction tissue expander | Y | Breast reconstruction tissue expander implant | SU | MSK | SUR | P | III | Y | N | N",
    "Posterior spinal pedicle screw and rod system | Y | Posterior spinal pedicle screw fixation system | OR | MSK | ORT | P | IIb | Y | N | N",
    "Absorbable bovine gelatin thrombin haemostatic matrix | Y | Absorbable gelatin thrombin surgical haemostat | SU | IMM | SUR | M | III | Y | N | N",
    "Cruciate-retaining total knee femoral component | Y | Total knee replacement femoral implant | OR | MSK | ORT | P | III | Y | N | N",
    "Volumetric intravenous fluid infusion pump | Y | Intravenous fluid infusion pump | GH | CVF | RES | Z | IIb | N | Y | N",
    "Leadless transcatheter cardiac pacemaker | Y | Leadless implantable cardiac pacemaker | CV | CVF | CIR | J | III | Y | Y | N",
    "Standalone AI stroke CT imaging triage software | Y | Standalone AI stroke CT imaging software | RA | RIC | NEU | Z | IIa | N | Y | Y",
    sep = "\n"
  )
}




# Row-wise max predicted probability for a decisions::decide() question
.decider_max_prob <- function(res_df, prefix = "") {
  prob_cols <- grep(paste0("^", prefix, "\\.pred_"), names(res_df), value = TRUE)
  prob_cols <- setdiff(prob_cols, paste0(prefix, ".pred_class"))
  if (length(prob_cols) == 0L) return(rep(NA_real_, nrow(res_df)))
  mat <- as.matrix(res_df[, prob_cols, drop = FALSE])
  apply(mat, 1L, function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE))
}

# Logical consistency check across the 9 classification columns
.check_device_logic <- function(df) {
  dev  <- df$is_medical_device
  cls  <- df$device_class
  fda  <- df$fda_medical_speciality
  mhra <- df$mhra_medical_speciality
  ema  <- df$ema_medical_speciality
  emdn <- df$emdn_category
  imp  <- df$is_implantable
  act  <- df$is_active
  sw   <- df$is_software

  # Non-device rows: all downstream columns must be NA
  is_no <- !is.na(dev) & dev == "no"
  no_ok <- is.na(cls) & is.na(fda) & is.na(mhra) & is.na(ema) &
    is.na(emdn) & is.na(imp) & is.na(act) & is.na(sw)

  # Device rows: all downstream columns must be present
  is_yes <- !is.na(dev) & dev == "yes"
  yes_complete <- !is.na(cls) & !is.na(fda) & !is.na(mhra) & !is.na(ema) &
    !is.na(emdn) & !is.na(imp) & !is.na(act) & !is.na(sw)

  # 1. IVD consistency: IVD class <-> EMA IVD <-> EMDN W, and never implantable
  is_ivd_cls  <- !is.na(cls)  & grepl("^IVD \\(", cls)
  is_ivd_ema  <- !is.na(ema)  & ema == "In vitro diagnostic medical devices"
  is_ivd_emdn <- !is.na(emdn) & emdn == "W - In Vitro Diagnostic Medical Devices"
  ivd_ok <- (is_ivd_cls == is_ivd_ema) &
    (is_ivd_cls == is_ivd_emdn) &
    (!is_ivd_cls | imp == "no")

  # 2. SaMD consistency: standalone software must be active, non-implantable, and EMDN Z/W/Other
  is_sw <- !is.na(sw) & sw == "yes"
  sw_emdn_ok <- emdn %in% c(
    "Z - Medical Equipment and Related Accessories, Software and Consumables",
    "W - In Vitro Diagnostic Medical Devices",
    "Other"
  )
  sw_ok <- !is_sw | (act == "yes" & imp == "no" & sw_emdn_ok)

  # 3. EMDN J (Active-Implantable): implantable, active, not SaMD, Class III
  is_emdn_j <- !is.na(emdn) & emdn == "J - Active-Implantable Devices"
  emdn_j_ok <- !is_emdn_j | (imp == "yes" & act == "yes" & sw == "no" & cls == "Class III")

  # 4. EMDN P (Non-active Implantable Prosthetic/Osteosynthesis): implantable, passive, not SaMD, Class IIa/IIb/III
  is_emdn_p <- !is.na(emdn) & emdn == "P - Implantable Prosthetic and Osteosynthesis Devices"
  emdn_p_ok <- !is_emdn_p | (imp == "yes" & act == "no" & sw == "no" & cls %in% c("Class IIa", "Class IIb", "Class III"))

  # 5. Class I: never implantable and never standalone software
  is_cls_i <- !is.na(cls) & cls == "Class I"
  cls_i_ok <- !is_cls_i | (imp == "no" & sw == "no")

  (is_no & no_ok) |
    (is_yes & yes_complete & ivd_ok & sw_ok & emdn_j_ok & emdn_p_ok & cls_i_ok)
}

# decisions::question_* definitions mirroring .device_classifier_system_prompt()
.device_classifier_questions <- function() {
  list(
    dev = decisions::question_noul(paste(
      "Is this clinical product a regulated medical device (including IVDs, EU MDR Annex XVI products, physical-action lubricating eye drops/saline nasal sprays/earwax drops, and Rule 14 ancillary-medicinal devices like drug-eluting stents or silver dressings)?",
      "Answer false for topical creams/ointments/emollients/lotions/gels/barrier creams, pharmaceuticals/medicines, integral single-use drug-device medicines (pre-filled drug syringes, insulin/GLP-1 pens, adrenaline auto-injectors, drug inhalers), nutritional feeds/thickeners/vitamins, cosmetics/toiletries, staff uniforms, and consumer fitness trackers."
    )),
    details = list(
      cls = decisions::question_choice(
        "Assign the EU/UK MDR or IVDR risk class for this medical device.",
        c(
          I     = "Non-invasive intact-skin devices, simple reusable hand instruments, visible-spectrum diagnostic illuminators, and Class I optical scanners (Rules 1/5/6/10/13: beds, wheelchairs, manual scalpels, forceps, stethoscopes, speculums, LED otoscopes, original optical intraoral scanners; NEVER implantable, absorbable, sterile invasive, or film dressings)",
          IIa   = "Transient/short-term invasive (<30d) body-orifice devices (LMAs, tracheostomy), sterile film dressings, lubricating eye drops, dental fillings, general autoclaves, standard active diagnostics/non-critical SaMD (non-ionising imaging incl. MRI & diagnostic ultrasound, ECG, foetal CTG, TENS, radiology/triage AI, CBT SaMD), hypodermic syringes, IV cannulas, Foley catheters, hearing aids, contact lenses",
          IIb   = "Long-term osteosynthesis/soft-tissue/ophthalmic implants (IOLs, plates/screws, pedicle screws/rods, nails, ureteral stents; NOT surgical hernia mesh), critical vital-signs monitors (ICU monitors, pulse oximeters), contraception/serious-deterioration SaMD, high-energy therapeutic/life-support (ventilators, infusion pumps, electrosurgical, defibrillators), high-level disinfectants/invasive sterilisers, contact lens disinfecting solutions, ionising radiology (X-ray/CT; NOT MRI), blood bags",
          III   = "All active implants (pacemakers, ICDs, DBS, SCS/VNS, cochlear), CV implants (valves, stents, aneurysm coils), ancillary-medicinal devices (DES, antibiotic bone cement, silver/iodine dressings), CNS implants (CSF shunts, dural grafts), joint replacements, spinal interbody cages/disc replacements, breast implants/expanders, surgical hernia/pelvic mesh, contraceptive IUDs, absorbable sutures, internal absorbable haemostats/sealants",
          IVD_A = "IVD Rule 5(b): lab instruments & automated IVD analysers, blood collection tubes, specimen pots, buffers, standard culture media",
          IVD_B = "IVD Rule 6: home pregnancy/ovulation, urine dipsticks, drug-of-abuse screens, ethanol assays, routine chemistry/thyroid/vitamin",
          IVD_C = "IVD: blood glucose meters & glucose/ketone strips, coagulation/INR self-test, companion diagnostics, cancer markers (PSA, FIT), prenatal, non-D infectious (SARS-CoV-2, flu, STI)",
          IVD_D = "IVD: blood/transplant screening & high-consequence pathogens (HIV, HBV, HCV, HTLV, Syphilis, Ebola), high-risk ABO/Rh/Kell blood grouping & tissue typing"
        )
      ),
      fda = decisions::question_choice(
        "Assign the FDA clinical speciality by regulatory anatomy/function (not surgeon type).",
        c(
          AN = "Anesthesiology: ventilators, anaesthesia workstations, ET tubes, epidural needles, pulse oximeters/capnographs (NOT tracheostomy/LMA)",
          CV = "Cardiovascular: pacemakers/ICDs, heart valves, stents, balloons, cardiac guidewires/ablation, vascular grafts, dedicated ECG/haemodynamic monitors",
          CH = "Chemistry: clinical chemistry/blood gas/HbA1c/lipid analysers, glucose/ketone meters & strips, urine chemistry dipsticks",
          DE = "Dental: dental implants, handpieces, orthodontics, amalgam/composites, dental bone grafts, endodontic files",
          EN = "ENT: hearing aids, cochlear implants, tympanostomy tubes, nasal packing/saline sprays, earwax drops, LMAs, tracheostomy tubes, ENT endoscopes, otoscopes",
          GU = "GI & Urology: GI endoscopes, ERCP, lithotripters, haemodialysis/CRRT, Foley/urinary catheters, ureteral stents, nephrostomy, PEG/NG feeding tubes, ostomy",
          SU = "General/Plastic Surgery: breast implants/expanders, dermal fillers, hernia/soft-tissue mesh, sutures, staplers, wound dressings/NPWT, electrosurgical, trocars, scalpels, sterile surgical gloves, internal absorbable haemostats/sealants",
          GH = "General Hospital: beds, multi-parameter bedside/ICU monitors, infusion/syringe pumps, IV sets/cannulas, thermometers, hypodermic syringes/needles, non-sterile exam gloves, patient lifts, sharps containers, neonatal incubators",
          HE = "Hematology: coagulation/INR analysers & strips, CBC counters, haemoglobinometers, blood grouping, blood collection/transfusion bags, blood bank centrifuges",
          IM = "Immunology: viral/bacterial serology, PCR/NAT infectious assays, blood culture media, micro susceptibility, autoimmune/allergy kits",
          NE = "Neurology: brain/spinal cord/dura/nerves/CSF & psychiatric SaMD (DBS, SCS/VNS, CSF shunts, dural grafts, ICP monitors, aneurysm coils, EEG, IONM, CBT SaMD; NEVER structural spinal screws/rods/cages)",
          OB = "OB/GYN: foetal CTG monitors, IUDs, pessaries, colposcopes, speculums, obstetrical forceps/vacuums, hysteroscopes, endometrial ablation, home pregnancy/ovulation tests",
          OP = "Ophthalmic: contact lenses & care solutions, lubricating eye drops, IOLs, phaco, ophthalmic lasers/tonometers/viscoelastics/knives",
          OR = "Orthopedic: internal/surgical bone, joint & structural spine hardware (joint replacements, plates/screws/nails, pedicle screws/rods, interbody cages/disc prostheses, bone cement, arthroscopy; NEVER external braces)",
          PA = "Pathology: histopathology processors/microtomes/cryostats/stainers, IHC, cytology, general lab centrifuges, evacuated blood tubes, specimen containers/pots",
          PM = "Physical Medicine: wheelchairs, TENS, NMES, therapeutic ultrasound/diathermy, traction, external limb prostheses/orthoses/braces, crutches/walkers",
          RA = "Radiology: CT/MRI/X-ray/C-arms/diagnostic ultrasound/mammography/PET/linacs/radiology AI",
          TX = "Toxicology: drug-of-abuse screens, TDM, blood alcohol/ethanol, heavy metal/poisoning assays",
          OT = "Other: CSSD autoclaves, instrument disinfectants, facility equipment, cross-speciality software/consumables"
        )
      ),
      mhra = decisions::question_choice(
        "Assign the MHRA clinical speciality.",
        c(
          ONC = "Oncology/Haematology/Thrombosis: tumour ablation, radiotherapy, apheresis, organ perfusion, coagulation/INR, blood bags, automated haematology analysers",
          IMM = "Immunology/Biocompatibility: biocompatibility materials, wound dressings, absorbable haemostats/sealants, combination-device materials, surgical sutures",
          VID = "Vaccines/ID/Diagnostics: IVD analysers (not haematology/coag or glucose/ketone), lateral-flow/rapid tests (incl. pregnancy/ID), PCR/micro, specimen collection (blood tubes/swabs/pots), pathology/histology",
          SMP = "Senses/Movement/Pain: SCS/peripheral neurostimulators (not DBS/VNS), TENS, cochlear implants, hearing aids, ENT airways/sprays/instruments, ophthalmic/contact lenses & solutions/lubricating eye drops/IOLs",
          NEU = "Neuropsychiatric/Cognition: DBS, VNS, EEG/ICP/IONM, CSF shunts, dural grafts, neurovascular coils, digital mental-health/neuro SaMD",
          MSK = "MSK/Trauma/Cosmetic: joint replacements, nails/plates/screws, spinal screws/cages, maxillofacial/dental implants & instruments, external orthoses/braces, breast implants/expanders, dermal fillers",
          RIC = "Respiratory/Imaging/Critical Care: ventilators, CPAP/BiPAP, anaesthesia, ET tubes, pulse oximeters/capnographs, multi-parameter ICU monitors, neonatal incubators/phototherapy, diagnostic imaging & imaging AI",
          CVF = "Cardiovascular & Fluid: pacemakers/ICDs, stents, heart valves/TAVI, balloons, vascular grafts, IV infusion/syringe pumps, IV sets/cannulas, hypodermic syringes",
          MET = "Metabolic & Renal: CGMs, blood glucose/ketone meters & strips, insulin pumps, haemodialysis/CRRT, urinary/Foley/renal catheters, ureteral stents, nephrostomy",
          GNE = "GI/Nutrition/Endocrine/Fertility: hernia/pelvic mesh, non-hormonal IUDs, OB/GYN (incl. foetal CTG, pessaries, speculums), GI endoscopes, PEG/NG feeding tubes, ostomy",
          OTH = "Other: autoclaves, disinfectants, electrosurgical generators, trocars, reusable hand instruments (scalpels), gloves, beds, wheelchairs, facility/cross-speciality"
        )
      ),
      ema = decisions::question_choice(
        "Assign the EMA Medical Device Expert Panel.",
        c(
          ORT = "Orthopaedics/Rehab: joint replacements, plates/screws/nails, spinal screws/cages, wheelchairs, external orthoses/braces, TENS/rehab",
          CIR = "Circulatory: pacemakers/ICDs, valves/TAVI, stents, balloons, grafts, cardiac ablation, ECG/haemodynamic monitors, cardiac SaMD",
          NEU = "Neurology: DBS, SCS/VNS, CSF shunts, dural grafts, aneurysm coils, EEG/ICP/IONM, stroke/neuro AI, psychiatric CBT SaMD",
          RES = "Respiratory/Anaesthesia/ICU: ventilators, CPAP/BiPAP, anaesthesia, ET/tracheostomy tubes, LMAs, pulse oximeters/capnographs, ICU monitors, ICU infusion pumps",
          END = "Endocrinology/Diabetes: CGMs, insulin pumps, empty insulin pens/needles, non-IVD endocrine",
          SUR = "Surgery & Dentistry: breast implants/expanders, dermal fillers, hernia/soft-tissue mesh, sutures, staplers, dressings/NPWT, internal haemostats/sealants, electrosurgical, trocars, reusable scalpels, sterile surgical gloves, all dental",
          OBG = "OB/GYN: IUDs, foetal CTG, pessaries/speculums, hysteroscopes, endometrial ablation, fertility/ART",
          GAS = "GI/Hepatology: GI endoscopes, ERCP, PEG/NG feeding tubes, ostomy, biliary stents",
          NEP = "Nephrology/Urology: haemodialysis/CRRT, Foley/urinary catheters, ureteral stents, nephrostomy, lithotripters",
          OPH = "Ophthalmology: contact lenses & care solutions, lubricating eye drops, IOLs, phaco, ophthalmic lasers/tonometers/instruments",
          IVD = "In vitro diagnostic medical devices: strictly IVD_A to IVD_D (glucose/ketone meters & strips, INR strips, pregnancy tests, lab analysers, PCR, IVD specimen tubes/pots; NEVER blood transfusion bags)",
          PAE = "Paediatrics/Rare: neonatal/paediatric-specific (incubators, phototherapy, paediatric implants/catheters) or orphan/rare-disease",
          OTH = "Other: general hospital/facility, hypodermic syringes/needles, peripheral IV cannulas, non-sterile exam gloves, blood transfusion bags, radiology/imaging, ENT/hearing, autoclaves/disinfectants"
        )
      ),
      emdn = decisions::question_choice(
        "Assign the top-level European Medical Device Nomenclature (EMDN) category.",
        c(
          A   = "Admin/Withdrawal: needles, syringes, IV cannulas/infusion sets, ostomy bags, drains, enteral feeding sets",
          B   = "Haematology: blood collection/transfusion bags, apheresis/autotransfusion consumables, blood warmers",
          C   = "Cardiocirculatory: non-active vascular catheters, balloons, guidewires, ablation, extracorporeal consumables (NOT active implants [J] or valves/stents/grafts [P])",
          D   = "Disinfectants/Sterilising Agents: chemical disinfectants, instrument detergents, cold-sterilising solutions (NOT contact lens solutions)",
          F   = "Dialysis: dialysis filters/dialysers/tubing/catheters/CRRT consumables (NOT machines)",
          G   = "GI: PEG/NG feeding tubes, GI catheters/probes/endoscopic consumables, biliary/oesophageal stents",
          H   = "Sutures: absorbable/non-absorbable sutures, staplers, clips",
          J   = "Active-Implantable: pacemakers, ICDs, CRT, DBS, SCS/VNS, cochlear implants, implantable drug pumps",
          K   = "Endotherapy/Electrosurgical: trocars, electrosurgical pencils/electrodes, ultrasonic scalpels, endoscopic forceps/snares",
          L   = "Reusable Surgical Instruments: reusable scalpels, forceps, clamps, retractors, scissors, ortho/dental hand instruments",
          M   = "Dressings: bandages, gauzes, transparent film/NPWT dressings, compression hosiery, internal absorbable haemostats/sealants",
          N   = "Nervous: non-active neurosurgical consumables, CSF shunts, dural grafts, ICP probes, aneurysm coils",
          P   = "Implantable Prosthetic/Osteosynthesis: non-active medical implants (joint replacements, plates/screws/nails, spinal cages/pedicle screws, heart valves, stents/grafts, breast implants/expanders, mesh, IOLs, dental implants)",
          Q   = "Dental/Ophthalmic/ENT: corrective contact lenses & care solutions, lubricating eye drops, dental handpieces/fillings/composites/orthodontics, ophthalmic viscoelastics/knives, tympanostomy, nasal packing/saline sprays, ENT consumables",
          R   = "Respiratory/Anaesthesia: ET/tracheostomy tubes, LMAs, breathing circuits, O2 masks, humidifiers, epidural/spinal kits",
          S   = "Sterilisation: wraps, pouches, indicators, containers (NOT autoclaves)",
          T   = "PPE/Incontinence: surgical/exam gloves, drapes/gowns, masks, incontinence pads",
          U   = "Urogenital: Foley/urinary catheters, ureteral stents, nephrostomy, IUDs, pessaries/speculums, obstetric consumables",
          V   = "Various: general consumables not A-U (thermometers, stethoscopes, sharps containers, ultrasound/lubricating gel)",
          W   = "IVD: all IVD assays, strips/meters, reagents, analysers, IVD specimen tubes/pots",
          X   = "Annex XVI Non-Medical/Aesthetic: non-corrective cosmetic contact lenses, aesthetic-only dermal fillers/implants, aesthetic IPL/laser hair-or-tattoo removal",
          Y   = "Disability: wheelchairs, walkers, crutches, external prostheses/orthoses/braces, hearing aids",
          Z   = "Equipment/Software: powered capital equipment, powered handheld diagnostics (otoscopes, intraoral scanners), standalone SaMD (CT/MRI/X-ray/US, ventilators, anaesthesia, dialysis machines, infusion pumps, monitors, defibrillators, electrosurgical generators, beds, autoclaves, TENS, AI SaMD)",
          OTH = "Other (fallback only)"
        )
      ),
      imp = decisions::question_noul(
        "Is this medical device implantable (surgically/clinically introduced and remains post-procedure or >=30 days, including IOLs, IUDs, pessaries, PEG, internal absorbable haemostats/sealants, jawbone dental implants; NOT external, IVD, syringes, dressings, drops, short-term <30d catheters, equipment, SaMD, or tooth-surface dental restoratives)?"
      ),
      act = decisions::question_noul(
        "Is this medical device active/powered (uses mains, battery, or non-body/non-gravity energy, including digital battery home test readers) OR standalone Software as a Medical Device (SaMD)?"
      ),
      sw = decisions::question_noul(
        "Is this medical device standalone Software as a Medical Device (SaMD), medical app, DTx, or AI clinical decision support software (NOT physical hardware with embedded firmware)?"
      )
    )
  )
}
