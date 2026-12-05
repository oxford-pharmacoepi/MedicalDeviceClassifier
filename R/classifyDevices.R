#' Classify medical devices
#'
#' @description
#' Uses an \pkg{ellmer} `Chat` object (e.g., `ellmer::chat_google_gemini()` or
#' `ellmer::chat_ollama()`) to classify device data on the following:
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
#' @param chat An \pkg{ellmer} `Chat` object (such as from
#'   `ellmer::chat_openai(model = "gpt-4o-mini")` or
#'   `ellmer::chat_ollama(model = "qwen2.5:7b", api_args = list(temperature = 0))`).
#' @param data A `data.frame` or `tibble` containing a `device_name` column
#'   which will be used to classify devices.
#' @param maxRetries Maximum number of attempts for any concept before returning
#'   `NA_character_`.
#' @param batchSize Number of unique device names to classify
#'   per LLM request. Keep this low (e.g., `1L`-`5L`) for smaller local models
#'   to maintain structured-output reliability, and higher (e.g., `20L`-`50L`)
#'   for larger frontier models to reduce request overhead and latency.
#'
#' @return A `tibble` with the original rows and columns of `data`, plus:
#'   \itemize{
#'     \item `is_medical_device`: Character (`"yes"`, `"no"`, or `NA_character_`).
#'     \item `device_class`: Character (`"Class I"`, `"Class IIa"`,
#'       `"Class IIb"`, `"Class III"`, `"IVD (Class A)"`, `"IVD (Class B)"`,
#'       `"IVD (Class C)"`, `"IVD (Class D)"`, or `NA_character_` if not a device
#'       or failed).
#'     \item `fda_medical_speciality`: Character (one of the 19 FDA medical
#'       specialities, or `NA_character_` if not a device or failed).
#'     \item `mhra_medical_speciality`: Character (one of the 11 MHRA medical
#'       specialities, or `NA_character_` if not a device or failed).
#'     \item `ema_medical_speciality`: Character (one of the 13 EMA medical
#'       specialities, or `NA_character_` if not a device or failed).
#'     \item `emdn_category`: Character (one of the 23 EMDN top-level categories
#'       or `"Other"`, or `NA_character_` if not a device or failed).
#'     \item `is_implantable`: Character (`"yes"`, `"no"`, or `NA_character_`
#'       if not a device or failed).
#'     \item `is_active`: Character (`"yes"`, `"no"`, or `NA_character_` if not
#'       a device or failed).
#'     \item `is_software`: Character (`"yes"`, `"no"`, or `NA_character_` if
#'       not a device or failed).
#'   }
#'
#' @examples
#' \dontrun{
#' library(dplyr)
#' library(ellmer)
#'
#' devices <- tibble(
#'   device_id = 1:5,
#'   device_name = c(
#'     "Medtronic Micra AV",
#'     "Stryker Triathlon CR Femoral Component",
#'     "FreeStyle Optium blood glucose test strips",
#'     "BD Alaris GP Volumetric Pump",
#'     "Diprobase cream"
#'   )
#' )
#'
#' # Using a cloud model (e.g., Google Gemini or OpenAI)
#' chat <- chat_google_gemini(model = "gemini-2.5-flash")
#' res <- classifyMedicalDevices(chat, devices)
#'
#' # Or using a local model via Ollama
#' local_chat <- chat_ollama(
#'   model = "qwen2.5:7b",
#'   api_args = list(temperature = 0)
#' )
#' res_local <- classifyMedicalDevices(
#'   local_chat,
#'   devices,
#'   batchSize = 1L
#' )
#' }
#' @importFrom rlang .data
#' @export
classifyMedicalDevices <- function(chat,
                                   data,
                                   maxRetries = 3L,
                                   batchSize = 15L) {

  if (!inherits(chat, "Chat")) {
    cli::cli_abort(c(
      "{.arg chat} must be an {.pkg ellmer} {.cls Chat} object.",
      "i" = "Create one with e.g. {.code ellmer::chat_ollama(model = \"qwen2.5:7b\")}."
    ))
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
  yes_no_map <- c(
    "Y" = "yes",
    "N" = "no"
  )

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

  batches <- split(
    unique_concepts,
    ceiling(seq_along(unique_concepts) / batchSize)
  )

  cli::cli_alert_info(
    "Found {.val {n_unique}} unique concept{?s} across {.val {n_total}} row{?s} ({.val {length(batches)}} batch{?es} of up to {.val {batchSize}}; max retries: {.val {maxRetries}})."
  )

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
        {
          ch$chat_structured(
            prompt_text,
            type = batch_schema,
            echo = "none"
          )
        },
        error = function(e) {
          if (attempt == 1L) cli::cli_alert_warning("API error: {conditionMessage(e)}")
          NULL
        }
      )

      tok <- ch$get_tokens()
      cli::cli_inform(
        "in: {tok$input} | cached: {tok$cached_input} | out: {tok$output} | cost: {tok$cost}"
      )

      attempt_cost <- extract_call_cost(ch)
      if (!is.na(attempt_cost)) {
        batch_cost <- batch_cost + attempt_cost
        has_cost_data <- TRUE
      }

      items_df <- if (is.list(res) && !is.null(res$items)) res$items else NULL

      if (is.data.frame(items_df) && all(required_fields %in% names(items_df))) {
        for (r in seq_len(nrow(items_df))) {
          item_id <- suppressWarnings(as.integer(items_df$id[[r]]))
          is_dev  <- toupper(trimws(as.character(items_df$dev[[r]])))
          d_cls   <- trimws(as.character(items_df$cls[[r]]))
          fda_spc <- toupper(trimws(as.character(items_df$fda[[r]])))
          mhra_spc <- toupper(trimws(as.character(items_df$mhra[[r]])))
          ema_spc <- toupper(trimws(as.character(items_df$ema[[r]])))
          emdn_cat <- toupper(trimws(as.character(items_df$emdn[[r]])))
          is_imp  <- toupper(trimws(as.character(items_df$imp[[r]])))
          is_act  <- toupper(trimws(as.character(items_df$act[[r]])))
          is_sw   <- toupper(trimws(as.character(items_df$sw[[r]])))

          if (!is.na(item_id) &&
              item_id >= 1L &&
              item_id <= length(curr_concepts) &&
              !is.na(is_dev) && is_dev %in% names(yes_no_map)) {
            orig_pos <- pending_idx[[item_id]]

            if (is_dev == "N") {
              out_is_device[[orig_pos]] <- "no"
              out_class[[orig_pos]] <- NA_character_
              out_fda_spec[[orig_pos]] <- NA_character_
              out_mhra_spec[[orig_pos]] <- NA_character_
              out_ema_spec[[orig_pos]] <- NA_character_
              out_emdn_cat[[orig_pos]] <- NA_character_
              out_implantable[[orig_pos]] <- NA_character_
              out_active[[orig_pos]] <- NA_character_
              out_software[[orig_pos]] <- NA_character_
            } else if (!is.na(d_cls) && d_cls %in% names(class_map) &&
                       !is.na(fda_spc) && fda_spc %in% names(fda_map) &&
                       !is.na(mhra_spc) && mhra_spc %in% names(mhra_map) &&
                       !is.na(ema_spc) && ema_spc %in% names(ema_map) &&
                       !is.na(emdn_cat) && emdn_cat %in% names(emdn_map) &&
                       !is.na(is_imp) && is_imp %in% names(yes_no_map) &&
                       !is.na(is_act) && is_act %in% names(yes_no_map) &&
                       !is.na(is_sw) && is_sw %in% names(yes_no_map)) {
              out_is_device[[orig_pos]]   <- "yes"
              out_class[[orig_pos]]       <- unname(class_map[[d_cls]])
              out_fda_spec[[orig_pos]]    <- unname(fda_map[[fda_spc]])
              out_mhra_spec[[orig_pos]]   <- unname(mhra_map[[mhra_spc]])
              out_ema_spec[[orig_pos]]    <- unname(ema_map[[ema_spc]])
              out_emdn_cat[[orig_pos]]    <- unname(emdn_map[[emdn_cat]])
              out_implantable[[orig_pos]] <- unname(yes_no_map[[is_imp]])
              out_active[[orig_pos]]      <- unname(yes_no_map[[is_act]])
              out_software[[orig_pos]]    <- unname(yes_no_map[[is_sw]])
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
        ..clean_device_name.. = concepts_vec,
        is_medical_device = out_is_device,
        device_class = out_class,
        fda_medical_speciality = out_fda_spec,
        mhra_medical_speciality = out_mhra_spec,
        ema_medical_speciality = out_ema_spec,
        emdn_category = out_emdn_cat,
        is_implantable = out_implantable,
        is_active = out_active,
        is_software = out_software
      ),
      cost = if (has_cost_data) batch_cost else NA_real_
    )
  }

  n_processed <- 0L
  n_errors <- 0L
  total_cost <- 0
  any_cost_available <- FALSE
  cost_str <- "$0.00"
  results_list <- vector("list", length(batches))

  # Compact format so cost stays visible even in narrow RStudio/Positron panes
  pb_format <- paste0(
    "{cli::pb_bar} {cli::pb_percent} | ",
    "{cli::pb_current}/{cli::pb_total} | ",
    "{cli::pb_extra$cost} | ",
    "Err: {cli::pb_extra$errors} | ",
    "ETA: {cli::pb_eta}"
  )

  pb_id <- cli::cli_progress_bar(
    total = n_unique,
    format = pb_format,
    extra = list(cost = cost_str, errors = n_errors),
    clear = TRUE,
    auto_terminate = TRUE
  )

  on.exit(
    cli::cli_progress_done(id = pb_id, result = "clear"),
    add = TRUE
  )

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
    n_errors <- n_errors + batch_errors

    cli::cli_progress_update(
      set = n_processed,
      extra = list(cost = cost_str, errors = n_errors),
      id = pb_id,
      force = (n_processed == n_unique)
    )
  }

  cli::cli_progress_done(id = pb_id)
  on.exit(NULL)

  lookup <- purrr::list_rbind(results_list)
  n_succeeded <- n_unique - n_errors

  final_cost_msg <- if (any_cost_available) {
    paste0(" | Total cost: ", format_cost(total_cost))
  } else {
    ""
  }

  if (n_errors == 0L) {
    cli::cli_alert_success(
      "Processed {.val {n_unique}}/{.val {n_unique}} unique concept{?s} ({.val {n_succeeded}} succeeded, {.val 0} errors{final_cost_msg})."
    )
  } else {
    cli::cli_alert_warning(
      "Processed {.val {n_unique}}/{.val {n_unique}} unique concept{?s} ({.val {n_succeeded}} succeeded, {.val {n_errors}} error{?s} set to {.val NA}{final_cost_msg})."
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
    "- I: ONLY non-invasive intact-skin devices or simple reusable hand instruments (Rules 1/6: beds, wheelchairs, manual scalpels, forceps, reusable metal mouth mirrors, stethoscopes, non-sterile intact-skin bandages, speculums). NEVER implantable, absorbable, sterile invasive, wound micro-environment film dressings, biological/animal-derived, or active orifice diagnostics (intraoral scanners, otoscopes).",
    "- IIa: transient/short-term invasive (<30d) incl. active/disposable orifice devices (Rule 5: intraoral scanners, otoscopes, LMAs, tracheostomy); sterile transparent film dressings (Rule 4); lubricating eye drops (Rule 5/21); dental fillings; general autoclaves/sterilisers (Rule 16; NOT high-level disinfectants/final sterilisers for invasive devices -> IIb); standard active diagnostics/monitors & non-critical SaMD (Rules 10/11: ALL non-ionising diagnostic ultrasound, IONM, ECG/foetal CTG, TENS, radiology/stroke triage AI, ECG screening, CBT SaMD); hypodermic syringes, IV cannulas, Foley catheters, hearing aids, contact lenses.",
    "- IIb: long-term osteosynthesis/soft-tissue/ophthalmic implants (IOLs = IIb NOT III; plates/screws, pedicle screws/rods, nails, synthetic mesh, ureteral stents); critical vital-signs monitors (Rule 10: ICU multi-parameter monitors, pulse oximeters); contraception/serious-deterioration SaMD (Rule 11); high-energy active therapeutic/life-support (Rule 9: therapeutic ultrasound, ICU ventilators, infusion pumps, electrosurgical, defibrillators); high-level chemical disinfectants & invasive-device final sterilisers (Rule 16: OPA, invasive autoclaves); contact lens disinfecting solutions (Rule 16); ionising/high-field radiology (X-ray/CT/MRI); blood bags.",
    "- III: Rules 8/14/18: all active implants (pacemakers, ICDs, DBS, SCS/VNS, cochlear); CV implants (valves, stents, aneurysm coils); ancillary-medicinal devices (DES, antibiotic bone cement, silver/iodine dressings); CNS implants (CSF shunts, dural grafts); total/partial joint replacements; spinal interbody cages & disc replacements; breast implants/expanders; contraceptive IUDs; absorbable sutures; internal absorbable haemostats/sealants/collagen/gelatin/thrombin.",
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
