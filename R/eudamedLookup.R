#' Look up device metadata from a local EUDAMED database
#'
#' Queries a local EUDAMED DuckDB database offline for one or more UDI, Device
#' Identifier (`primary_di`), or Basic UDI-DI (`basic_udi`) strings.
#'
#' @details
#' Identifiers are matched in three stages:
#' 1. Exact literal match of the trimmed input against `identifiers$primary_di`
#'    (covering bare GTINs as well as short or hyphenated DIs).
#' 2. Parsed DI extracted from full UDI barcode strings (GS1, HIBCC, ICCBBA)
#'    matched against `identifiers$primary_di`.
#' 3. Fallback exact match of the trimmed input against `identifiers$basic_udi`.
#'
#' For literal and parsed-DI matches (stages 1 and 2), SKU-level flags
#' (`sterile`, `reusable`, `medicinal`) are returned directly from the matched
#' DI's own source record in `identifiers`. When the caller supplies only a
#' Basic UDI-DI (stage 3), those flags come from the matched `device_families`
#' row, where they are aggregated across all SKUs in the family using logical
#' OR (`TRUE` if any SKU in the family is `TRUE`, `FALSE` if all non-missing
#' SKUs are `FALSE`, `NA` if missing across all SKUs).
#'
#' When an identifier matches multiple EUDAMED records (for example, both a
#' legacy MDD entry and a current EU MDR entry), matches are ranked by match
#' stage (literal DI > parsed UDI > Basic UDI-DI), current EU MDR/IVDR over
#' legacy directives (MDD/IVDD/AIMDD), larger `sku_count`, and `family_id`.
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
      clean_id = dplyr::if_else(
        !is.na(.data$clean_id) & nzchar(.data$clean_id),
        .data$clean_id,
        NA_character_
      ),
      extracted_di = dplyr::if_else(
        .data$detected_type == "udi",
        extractDi(.data$query_id, .data$detected_type),
        NA_character_
      ),
      extracted_di = dplyr::if_else(
        !is.na(.data$extracted_di) & .data$extracted_di != .data$clean_id,
        .data$extracted_di,
        NA_character_
      )
    )

  validClean <- unique(stats::na.omit(uniqueIds$clean_id))
  validExtracted <- unique(stats::na.omit(uniqueIds$extracted_di))

  if (length(validClean) == 0L && length(validExtracted) == 0L) {
    return(emptyResult)
  }

  emptyLink <- tibble::tibble(
    query_id       = character(0L),
    family_id      = integer(0L),
    di_sterile     = logical(0L),
    di_reusable    = logical(0L),
    di_medicinal   = logical(0L),
    match_priority = integer(0L)
  )

  # 1. Exact literal lookup on primary_di before UDI parsing
  literalMatches <- if (length(validClean) > 0L) {
    eudamed$identifiers |>
      dplyr::filter(.data$primary_di %in% !!validClean) |>
      dplyr::select(
        "family_id",
        clean_id = "primary_di",
        di_sterile = "sterile",
        di_reusable = "reusable",
        di_medicinal = "medicinal"
      ) |>
      dplyr::distinct() |>
      dplyr::collect()
  } else {
    tibble::tibble(
      family_id = integer(0L),
      clean_id = character(0L),
      di_sterile = logical(0L),
      di_reusable = logical(0L),
      di_medicinal = logical(0L)
    )
  }

  literalLinked <- if (nrow(literalMatches) > 0L) {
    uniqueIds |>
      dplyr::filter(!is.na(.data$clean_id)) |>
      dplyr::left_join(literalMatches, by = "clean_id", relationship = "many-to-many") |>
      dplyr::filter(!is.na(.data$family_id)) |>
      dplyr::select("query_id", "family_id", "di_sterile", "di_reusable", "di_medicinal") |>
      dplyr::mutate(match_priority = 1L)
  } else {
    emptyLink
  }

  # 2. Parsed UDI -> primary_di lookup for inputs not matched literally
  matchedLiteral <- unique(literalLinked$query_id)
  remainingExtracted <- unique(stats::na.omit(
    uniqueIds$extracted_di[!(uniqueIds$query_id %in% matchedLiteral)]
  ))

  parsedMatches <- if (length(remainingExtracted) > 0L) {
    eudamed$identifiers |>
      dplyr::filter(.data$primary_di %in% !!remainingExtracted) |>
      dplyr::select(
        "family_id",
        extracted_di = "primary_di",
        di_sterile = "sterile",
        di_reusable = "reusable",
        di_medicinal = "medicinal"
      ) |>
      dplyr::distinct() |>
      dplyr::collect()
  } else {
    tibble::tibble(
      family_id = integer(0L),
      extracted_di = character(0L),
      di_sterile = logical(0L),
      di_reusable = logical(0L),
      di_medicinal = logical(0L)
    )
  }

  parsedLinked <- if (nrow(parsedMatches) > 0L) {
    uniqueIds |>
      dplyr::filter(!(.data$query_id %in% matchedLiteral), !is.na(.data$extracted_di)) |>
      dplyr::left_join(parsedMatches, by = "extracted_di", relationship = "many-to-many") |>
      dplyr::filter(!is.na(.data$family_id)) |>
      dplyr::select("query_id", "family_id", "di_sterile", "di_reusable", "di_medicinal") |>
      dplyr::mutate(match_priority = 2L)
  } else {
    emptyLink
  }

  # 3. Fallback exact lookup on basic_udi for unmatched IDs
  matchedDi <- unique(c(matchedLiteral, parsedLinked$query_id))
  remainingClean <- unique(stats::na.omit(
    uniqueIds$clean_id[!(uniqueIds$query_id %in% matchedDi)]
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

  basicLinked <- if (nrow(basicMatches) > 0L) {
    uniqueIds |>
      dplyr::filter(!(.data$query_id %in% matchedDi), !is.na(.data$clean_id)) |>
      dplyr::left_join(basicMatches, by = "clean_id", relationship = "many-to-many") |>
      dplyr::filter(!is.na(.data$family_id)) |>
      dplyr::select("query_id", "family_id") |>
      dplyr::mutate(
        di_sterile = NA,
        di_reusable = NA,
        di_medicinal = NA,
        match_priority = 3L
      )
  } else {
    emptyLink
  }

  allLinks <- dplyr::bind_rows(literalLinked, parsedLinked, basicLinked) |>
    dplyr::distinct(
      .data$query_id,
      .data$family_id,
      .data$match_priority,
      .data$di_sterile,
      .data$di_reusable,
      .data$di_medicinal,
      .keep_all = TRUE
    )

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
      fam_sterile = "sterile",
      fam_reusable = "reusable",
      fam_medicinal = "medicinal",
      "sku_count"
    ) |>
    dplyr::collect()

  allLinks |>
    dplyr::left_join(famTbl, by = "family_id") |>
    dplyr::mutate(
      sterile = dplyr::if_else(.data$match_priority %in% c(1L, 2L), .data$di_sterile, .data$fam_sterile),
      reusable = dplyr::if_else(.data$match_priority %in% c(1L, 2L), .data$di_reusable, .data$fam_reusable),
      medicinal = dplyr::if_else(.data$match_priority %in% c(1L, 2L), .data$di_medicinal, .data$fam_medicinal),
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
      .data$family_id,
      dplyr::desc(.data$sterile),
      dplyr::desc(.data$reusable),
      dplyr::desc(.data$medicinal)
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
