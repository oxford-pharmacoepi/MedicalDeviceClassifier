#' Create a benchmark dataset from an AccessGUDID database
#'
#' Extracts all eligible devices—or a random subset of size `n`—from a
#' `"gudid_ref"` connection and maps the complete ground-truth attributes
#' available in AccessGUDID (`device_name`, `expected_is_medical_device`,
#' `expected_fda_medical_speciality`, and `expected_is_implantable`) for use
#' with [evaluateDeviceClassifier()].
#'
#' Only devices with complete values across all output columns are included.
#' `device_name` is constructed by pasting together non-missing, non-empty
#' values of `brand_name`, `version_model_number`, and `device_description`
#' (omitting duplicate substrings).
#'
#' @param gudid A `"gudid_ref"` object created by [gudidFromCon()].
#' @param n Optional single positive integer specifying the number of devices to
#'   sample. If `NULL` (default), includes all eligible devices in `gudid`.
#' @param seed Optional single integer seed for reproducible sampling when `n`
#'   is specified.
#' @param includeDescription Whether to include device description
#'
#' @return A [tibble::tibble()] containing `primary_di`, `device_name`,
#'   `expected_is_medical_device`, `expected_fda_medical_speciality`, and
#'   `expected_is_implantable` with no missing values.
#'
#' @importFrom dplyr tbl filter select mutate distinct inner_join left_join
#'   group_by summarise case_when slice_sample collect
#' @importFrom purrr pmap_chr
#' @importFrom stringr str_squish
#' @importFrom tibble tibble
#' @importFrom cli cli_abort cli_inform cli_alert_success
#' @export
createGudidBenchmark <- function(gudid,
                                 n = 50,
                                 seed = NULL,
                                 includeDescription = FALSE) {
  validateGudidRef(gudid)

  if (!is.null(n)) {
    n <- as.integer(n)
    if (length(n) != 1L || is.na(n) || n < 1L) {
      cli::cli_abort("{.arg n} must be {.val NULL} or a single positive integer.")
    }
  }
  if (!is.null(seed)) {
    set.seed(as.integer(seed))
  }
  if (!is.logical(includeDescription) || length(includeDescription) != 1L || is.na(includeDescription)) {
    cli::cli_abort("{.arg includeDescription} must be {.val TRUE} or {.val FALSE}.")
  }

  # 1. Restrict to devices with non-empty text, implantable status, and product codes
  valid_imp_dis <- gudid$gmdn_terms |>
    dplyr::filter(tolower(trimws(.data$implantable)) %in% c("true", "false")) |>
    dplyr::select("primary_di") |>
    dplyr::distinct()

  valid_pc_dis <- gudid$product_codes |>
    dplyr::filter(!is.na(.data$product_code) & trimws(.data$product_code) != "") |>
    dplyr::select("primary_di") |>
    dplyr::distinct()

  if (includeDescription) {
    candidates <- gudid$device |>
      dplyr::filter(
        (!is.na(.data$brand_name) & trimws(.data$brand_name) != "") |
          (!is.na(.data$version_model_number) & trimws(.data$version_model_number) != "") |
          (!is.na(.data$device_description) & trimws(.data$device_description) != "")
      ) |>
      dplyr::select(
        "primary_di",
        "brand_name",
        "version_model_number",
        "device_description"
      )
  } else {
    candidates <- gudid$device |>
      dplyr::filter(
        (!is.na(.data$brand_name) & trimws(.data$brand_name) != "") |
          (!is.na(.data$version_model_number) & trimws(.data$version_model_number) != "")
      ) |>
      dplyr::select(
        "primary_di",
        "brand_name",
        "version_model_number"
      )
  }

  candidates <- candidates |>
    dplyr::inner_join(valid_imp_dis, by = "primary_di") |>
    dplyr::inner_join(valid_pc_dis, by = "primary_di")

  if (!is.null(n)) {
    cli::cli_inform("Sampling up to {.val {n}} complete devices from AccessGUDID...")
    candidates <- dplyr::slice_sample(candidates, n = n)
  } else {
    cli::cli_inform("Extracting all complete devices from AccessGUDID...")
  }

  sampled_dev <- dplyr::collect(candidates)

  if (nrow(sampled_dev) == 0L) {
    cli::cli_abort("No eligible devices with complete metadata found in {.arg gudid}.")
  }

  sampled_dis <- sampled_dev$primary_di

  # 2. Derive expected_is_implantable from gmdn_terms
  imp_tbl <- gudid$gmdn_terms |>
    dplyr::filter(.data$primary_di %in% !!sampled_dis) |>
    dplyr::select("primary_di", "implantable") |>
    dplyr::collect() |>
    dplyr::mutate(imp_chr = tolower(trimws(as.character(.data$implantable)))) |>
    dplyr::group_by(.data$primary_di) |>
    dplyr::summarise(
      expected_is_implantable = dplyr::case_when(
        any(imp_chr == "true", na.rm = TRUE)  ~ "yes",
        any(imp_chr == "false", na.rm = TRUE) ~ "no",
        TRUE                                  ~ NA_character_
      ),
      .groups = "drop"
    )

  # 3. Derive expected_fda_medical_speciality via product_codes -> device_classification
  pc_col <- pickCol(gudid$device_classification, c("product_code", "productcode"))
  spec_col <- pickCol(
    gudid$device_classification,
    c("medicalspecialty", "review_panel", "medical_specialty_description", "medical_specialty")
  )

  pc_map <- gudid$product_codes |>
    dplyr::filter(.data$primary_di %in% !!sampled_dis) |>
    dplyr::select("primary_di", "product_code") |>
    dplyr::distinct() |>
    dplyr::collect()

  prod_codes <- unique(stats::na.omit(pc_map$product_code))

  class_spec_map <- gudid$device_classification |>
    dplyr::select(
      product_code = dplyr::all_of(pc_col),
      raw_spec     = dplyr::all_of(spec_col)
    ) |>
    dplyr::filter(.data$product_code %in% !!prod_codes) |>
    dplyr::distinct() |>
    dplyr::collect()

  fda_spec_tbl <- pc_map |>
    dplyr::left_join(class_spec_map, by = "product_code", relationship = "many-to-many") |>
    dplyr::mutate(mapped_spec = mapFdaSpeciality(.data$raw_spec)) |>
    dplyr::filter(!is.na(.data$mapped_spec)) |>
    dplyr::group_by(.data$primary_di) |>
    dplyr::summarise(
      expected_fda_medical_speciality = {
        non_other <- mapped_spec[mapped_spec != "Other"]
        if (length(non_other) > 0L) non_other[[1L]] else "Other"
      },
      .groups = "drop"
    )

  # 4. Paste together brand_name, version_model_number, and (optionally) device_description
  paste_device_parts <- function(...) {
    parts <- stringr::str_squish(as.character(c(...)))
    parts <- parts[!is.na(parts) & nzchar(parts)]
    parts <- unique(parts)
    if (length(parts) == 0L) return(NA_character_)
    paste(parts, collapse = " - ")
  }

  name_cols <- if (includeDescription) {
    c("brand_name", "version_model_number", "device_description")
  } else {
    c("brand_name", "version_model_number")
  }

  out <- sampled_dev |>
    dplyr::left_join(imp_tbl, by = "primary_di") |>
    dplyr::left_join(fda_spec_tbl, by = "primary_di") |>
    dplyr::mutate(
      device_name = purrr::pmap_chr(
        dplyr::pick(dplyr::all_of(name_cols)),
        paste_device_parts
      ),
      expected_is_medical_device = "yes"
    ) |>
    dplyr::select(
      "primary_di",
      "device_name",
      "expected_is_medical_device",
      "expected_fda_medical_speciality",
      "expected_is_implantable"
    ) |>
    dplyr::filter(
      !is.na(.data$device_name),
      !is.na(.data$expected_fda_medical_speciality),
      !is.na(.data$expected_is_implantable)
    )

  cli::cli_alert_success(
    "Created benchmark dataset with {.val {nrow(out)}} complete device{?s}."
  )

  out
}

#' Map FDA foiclass medicalspecialty codes/descriptions to classifier enum values
#' @noRd
mapFdaSpeciality <- function(x) {
  clean <- tolower(trimws(as.character(x)))

  dplyr::case_when(
    is.na(clean) | !nzchar(clean)                                          ~ NA_character_,
    clean == "an" | grepl("anesthesiology", clean)                         ~ "Anesthesiology",
    clean == "cv" | grepl("cardiovascular", clean)                         ~ "Cardiovascular",
    clean == "ch" | grepl("chemistry", clean)                              ~ "Chemistry",
    clean == "de" | grepl("dental", clean)                                 ~ "Dental",
    clean == "en" | grepl("ear, nose|ent", clean)                          ~ "Ear, Nose, and Throat (ENT)",
    clean == "gu" | grepl("gastroenterology|urology", clean)               ~ "Gastroenterology and Urology",
    clean == "su" | grepl("general and plastic|plastic surgery", clean)    ~ "General and Plastic Surgery",
    clean == "ho" | grepl("general hospital", clean)                       ~ "General Hospital",
    clean == "he" | grepl("hematology|haematology", clean)                 ~ "Hematology",
    clean == "im" | grepl("immunology|microbiology", clean)                ~ "Immunology",
    clean == "ne" | grepl("neurology", clean)                              ~ "Neurology",
    clean == "ob" | grepl("obstetrical|gynecological", clean)              ~ "Obstetrical and Gynecological",
    clean == "op" | grepl("ophthalmic", clean)                             ~ "Ophthalmic",
    clean == "or" | grepl("orthopedic", clean)                             ~ "Orthopedic",
    clean == "pa" | grepl("pathology", clean)                              ~ "Pathology",
    clean == "pm" | grepl("physical medicine", clean)                      ~ "Physical Medicine",
    clean == "ra" | grepl("radiology", clean)                              ~ "Radiology",
    clean == "tx" | grepl("toxicology", clean)                             ~ "Toxicology",
    TRUE                                                                   ~ "Other"
  )
}
