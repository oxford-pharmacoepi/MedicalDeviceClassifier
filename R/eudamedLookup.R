#' Look up device metadata from a local EUDAMED database
#'
#' Queries a local EUDAMED DuckDB database offline for one or more UDI, Device
#' Identifier (`primary_di`), or Basic UDI-DI (`basic_udi`) strings. When an
#' identifier matches multiple EUDAMED records (for example, both a legacy MDD
#' entry and a current EU MDR entry), current MDR/IVDR registrations are
#' preferred over legacy directives.
#'
#' @param ids A character vector of UDI, Device Identifier (`primary_di`), or
#'   Basic UDI-DI (`basic_udi`) strings.
#' @param eudamed A `"eudamed_ref"` object created by [eudamedFromCon()].
#'
#' @return A [tibble::tibble()] with **one row per element in `ids`**,
#'   preserving input order and duplicates, containing: `ids`, `basic_udi`,
#'   `manufacturer_name`, `trade_name`, `device_name`, `legislation`,
#'   `risk_class`, `device_class`, `emdn_code`, `emdn_category`,
#'   `is_implantable`, `is_active`, `is_software`, `sterile`, `reusable`, and
#'   `medicinal`.
#'
#' @importFrom dplyr arrange bind_rows case_when collect desc distinct filter
#'   if_else left_join mutate select
#' @importFrom tibble tibble
#' @importFrom stats na.omit
#' @importFrom rlang .data
#' @export
#'
#' @examples
#' \dontrun{
#' lookupEudamedDevice(
#'   c("(01)00884521062852", "00884521062852"),
#'   eudamed = eudamed
#' )
#' }
lookupEudamedDevice <- function(ids, eudamed) {
  validateEudamedRef(eudamed)

  inputTbl <- tibble::tibble(
    query_id = as.character(ids)
  )

  uniqueResults <- fetchEudamedDeviceLocal(unique(inputTbl$query_id), eudamed)

  inputTbl |>
    dplyr::left_join(uniqueResults, by = "query_id", na_matches = "never") |>
    dplyr::select(
      "ids" = "query_id",
      "basic_udi",
      "manufacturer_name",
      "trade_name",
      "device_name",
      "legislation",
      "risk_class",
      "device_class",
      "emdn_code",
      "emdn_category",
      "is_implantable",
      "is_active",
      "is_software",
      "sterile",
      "reusable",
      "medicinal"
    )
}

#' @noRd
fetchEudamedDeviceLocal <- function(uniqueQueryIds, eudamed) {
  emptyResult <- tibble::tibble(
    query_id       = character(0L),
    basic_udi         = character(0L),
    manufacturer_name = character(0L),
    trade_name        = character(0L),
    device_name    = character(0L),
    legislation    = character(0L),
    risk_class     = character(0L),
    device_class   = character(0L),
    emdn_code      = character(0L),
    emdn_category  = character(0L),
    is_implantable = logical(0L),
    is_active      = logical(0L),
    is_software    = logical(0L),
    sterile        = logical(0L),
    reusable       = logical(0L),
    medicinal      = logical(0L)
  )

  if (length(uniqueQueryIds) == 0L) {
    return(emptyResult)
  }

  uniqueIds <- tibble::tibble(
    query_id      = uniqueQueryIds,
    clean_id      = trimws(uniqueQueryIds),
    detected_type = detectIdType(uniqueQueryIds)
  ) |>
    dplyr::mutate(
      clean_id     = dplyr::if_else(!is.na(.data$clean_id) & nzchar(.data$clean_id), .data$clean_id, NA_character_),
      extracted_di = extractDi(.data$query_id, .data$detected_type)
    )

  validDis <- unique(stats::na.omit(uniqueIds$extracted_di))
  validClean <- unique(stats::na.omit(uniqueIds$clean_id))

  if (length(validDis) == 0L && length(validClean) == 0L) {
    return(emptyResult)
  }

  # 1. Exact lookup on primary_di (extracted from UDI or bare DI)
  diMatches <- if (length(validDis) > 0L) {
    eudamed$identifiers |>
      dplyr::filter(.data$primary_di %in% !!validDis) |>
      dplyr::select("family_id", extracted_di = "primary_di") |>
      dplyr::distinct() |>
      dplyr::collect()
  } else {
    tibble::tibble(family_id = integer(0L), extracted_di = character(0L))
  }

  diLinked <- uniqueIds |>
    dplyr::filter(!is.na(.data$extracted_di)) |>
    dplyr::left_join(diMatches, by = "extracted_di", relationship = "many-to-many") |>
    dplyr::filter(!is.na(.data$family_id)) |>
    dplyr::select("query_id", "family_id") |>
    dplyr::mutate(match_priority = 1L)

  # 2. Fallback exact lookup on basic_udi for unmatched IDs
  matchedQueries <- unique(diLinked$query_id)
  remainingClean <- unique(stats::na.omit(
    uniqueIds$clean_id[!(uniqueIds$query_id %in% matchedQueries)]
  ))

  basicMatches <- if (length(remainingClean) > 0L) {
    eudamed$identifiers |>
      dplyr::filter(.data$basic_udi %in% !!remainingClean) |>
      dplyr::select("family_id", clean_id = "basic_udi") |>
      dplyr::distinct() |>
      dplyr::collect()
  } else {
    tibble::tibble(family_id = integer(0L), clean_id = character(0L))
  }

  basicLinked <- uniqueIds |>
    dplyr::filter(!(.data$query_id %in% matchedQueries), !is.na(.data$clean_id)) |>
    dplyr::left_join(basicMatches, by = "clean_id", relationship = "many-to-many") |>
    dplyr::filter(!is.na(.data$family_id)) |>
    dplyr::select("query_id", "family_id") |>
    dplyr::mutate(match_priority = 2L)

  allLinks <- dplyr::bind_rows(diLinked, basicLinked) |>
    dplyr::distinct(.data$query_id, .data$family_id, .keep_all = TRUE)

  if (nrow(allLinks) == 0L) {
    return(emptyResult)
  }

  matchedFamilyIds <- unique(allLinks$family_id)

  famTbl <- eudamed$device_families |>
    dplyr::filter(.data$family_id %in% !!matchedFamilyIds) |>
    dplyr::select(
      "family_id",
      "basic_udi",
      "manufacturer_name",
      "trade_name",
      "device_name",
      "legislation",
      "risk_class",
      "device_class",
      "emdn_code",
      "emdn_category",
      "is_implantable",
      "is_active",
      "is_software",
      "sterile",
      "reusable",
      "medicinal",
      "sku_count"
    ) |>
    dplyr::collect()

  allLinks |>
    dplyr::left_join(famTbl, by = "family_id") |>
    dplyr::mutate(
      ..leg_rank.. = dplyr::case_when(
        grepl("2017/745|2017/746|^mdr\\b|^ivdr\\b", tolower(dplyr::coalesce(.data$legislation, ""))) ~ 1L,
        grepl("93/42|98/79|90/385|^mdd\\b|^ivdd\\b|^aimdd\\b", tolower(dplyr::coalesce(.data$legislation, ""))) ~ 2L,
        TRUE ~ 3L
      )
    ) |>
    dplyr::arrange(
      .data$query_id,
      .data$match_priority,
      .data$..leg_rank..,
      dplyr::desc(.data$sku_count),
      .data$family_id
    ) |>
    dplyr::distinct(.data$query_id, .keep_all = TRUE) |>
    dplyr::select(
      "query_id",
      "basic_udi",
      "manufacturer_name",
      "trade_name",
      "device_name",
      "legislation",
      "risk_class",
      "device_class",
      "emdn_code",
      "emdn_category",
      "is_implantable",
      "is_active",
      "is_software",
      "sterile",
      "reusable",
      "medicinal"
    )
}

#' @noRd
validateEudamedRef <- function(eudamed) {
  if (!inherits(eudamed, "eudamed_ref")) {
    cli::cli_abort(c(
      "{.arg eudamed} must be a {.cls eudamed_ref} object.",
      "i" = "Create one from a DuckDB connection with {.fn eudamedFromCon}."
    ))
  }
}
