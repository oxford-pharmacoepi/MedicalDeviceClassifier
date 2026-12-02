
#' Look up device metadata from a local AccessGUDID database
#'
#' Queries a local AccessGUDID database adding device details. If a device is
#' associated with multiple FDA device classes, the highest is given
#' (`"3"` > `"2"` > `"1"`).
#'
#' @param ids A character vector of UDI or Device Identifier (DI) strings.
#' @param gudid A `"gudid_ref"` object created by [gudidFromCon()].
#'
#' @return A [tibble::tibble()] with **one row per element in `ids`**,
#'   preserving input order and duplicates, containing: `ids`, `brand_name`,
#'   `manufacturer_name`, `device_description`, `version_model`, and
#'   `is_implantable`.
#'
#' @importFrom dplyr distinct left_join select filter collect summarise
#'   case_when if_else mutate group_by
#' @importFrom tibble tibble
#' @importFrom stats na.omit
#' @export
#'
#' @examples
#' \dontrun{
#' lookupGudidDevice(c("(01)00884521062852", "00884521062852"), gudid = gudid)
#' }
lookupGudidDevice <- function(ids, gudid) {
  validateGudidRef(gudid)

  inputTbl <- tibble::tibble(
    query_id      = as.character(ids),
    detected_type = detectIdType(ids)
  )

  uniqueResults <- fetchDeviceLocal(inputTbl, gudid) |>
    dplyr::select(
      "query_id", "detected_type", "status", "primary_di",
      "brand_name", "manufacturer_name", "version_model",
      "device_description", "is_implantable"
    )

  classes <- lookupFdaClass(inputTbl$query_id, gudid)

  inputTbl |>
    dplyr::left_join(uniqueResults, by = c("query_id", "detected_type")) |>
    dplyr::left_join(classes, by = c("query_id" = "udi")) |>
    dplyr::select(
      "ids" = "query_id",
      "brand_name",
      "manufacturer_name",
      "device_description",
      "version_model",
      "is_implantable",
      "fda_class"
    )
}

fetchDeviceLocal <- function(inputTbl, gudid) {

  uniqueIds <- inputTbl |>
    dplyr::distinct(dplyr::pick("query_id", "detected_type")) |>
    dplyr::mutate(extracted_di = extractDi(query_id, detected_type))

  validDis <- unique(stats::na.omit(uniqueIds$extracted_di))

  if (length(validDis) == 0L) {
    return(
      uniqueIds |>
        dplyr::mutate(
          status             = dplyr::if_else(detected_type == "invalid", "invalid_input", "not_found"),
          primary_di         = NA_character_,
          brand_name         = NA_character_,
          manufacturer_name  = NA_character_,
          version_model      = NA_character_,
          catalog_number     = NA_character_,
          device_description = NA_character_,
          is_implantable     = NA
        ) |>
        dplyr::select(-"extracted_di")
    )
  }

  idMap <- gudid$identifiers |>
    dplyr::filter(device_id %in% !!validDis) |>
    dplyr::select("extracted_di" = "device_id",
                  "primary_di") |>
    dplyr::distinct() |>
    dplyr::collect()

  primaryDis <- unique(stats::na.omit(idMap$primary_di))

  gmdnTbl <- gudid$gmdn_terms |>
    dplyr::filter(primary_di %in% !!primaryDis) |>
    dplyr::select("primary_di", "implantable") |>
    dplyr::collect() |>
    dplyr::mutate(imp_chr = tolower(as.character(.data$implantable))) |>
    dplyr::group_by(primary_di) |>
    dplyr::summarise(
      is_implantable = dplyr::case_when(
        any(imp_chr == "true", na.rm = TRUE)  ~ TRUE,
        any(imp_chr == "false", na.rm = TRUE) ~ FALSE,
        TRUE                                  ~ NA
      ),
      .groups = "drop"
    )

  devTbl <- gudid$device |>
    dplyr::filter(primary_di %in% !!primaryDis) |>
    dplyr::select(
      "primary_di",
      "brand_name",
      "manufacturer_name"  = "company_name",
      "version_model"      = "version_model_number",
      "catalog_number",
      "device_description"
    ) |>
    dplyr::collect() |>
    dplyr::left_join(gmdnTbl, by = "primary_di")

  uniqueIds |>
    dplyr::left_join(idMap, by = "extracted_di", relationship = "many-to-many") |>
    dplyr::distinct(dplyr::pick("query_id", "detected_type"), .keep_all = TRUE) |>
    dplyr::left_join(devTbl, by = "primary_di") |>
    dplyr::mutate(
      status = dplyr::case_when(
        detected_type == "invalid" ~ "invalid_input",
        is.na(primary_di)          ~ "not_found",
        TRUE                       ~ "ok"
      )
    ) |>
    dplyr::select(-"extracted_di")
}

lookupFdaClass <- function(ids, gudid) {
  validateGudidRef(gudid)

  inputTbl <- tibble::tibble(
    udi          = as.character(ids),
    extracted_di = extractDi(ids, detectIdType(ids))
  )

  validDis <- unique(stats::na.omit(inputTbl$extracted_di))

  if (length(validDis) == 0L) {
    return(tibble::tibble(
      udi       = inputTbl$udi,
      fda_class = NA_character_
    ))
  }

  classTbl <- fetchFdaClassesLocal(validDis, gudid)

  inputTbl |>
    dplyr::left_join(classTbl, by = "extracted_di") |>
    dplyr::select("udi", "fda_class")
}

fetchFdaClassesLocal <- function(dis, gudid) {
  empty <- tibble::tibble(
    extracted_di = character(0),
    fda_class    = character(0)
  )

  idMap <- gudid$identifiers |>
    dplyr::filter(device_id %in% !!dis) |>
    dplyr::select("extracted_di" = "device_id",
                  "primary_di") |>
    dplyr::distinct() |>
    dplyr::collect()

  if (nrow(idMap) == 0L) return(empty)

  primaryDis <- unique(stats::na.omit(idMap$primary_di))

  prodCodeMap <- gudid$product_codes |>
    dplyr::filter(primary_di %in% !!primaryDis) |>
    dplyr::select("primary_di", "product_code") |>
    dplyr::distinct() |>
    dplyr::collect()

  if (nrow(prodCodeMap) == 0L) return(empty)

  prodCodes <- unique(stats::na.omit(prodCodeMap$product_code))

  pcCol  <- pickCol(gudid$device_classification, c("product_code", "productcode"))
  clsCol <- pickCol(gudid$device_classification, c("device_class", "deviceclass"))

  classMap <- gudid$device_classification |>
    dplyr::select(
      product_code = dplyr::all_of(pcCol),
      device_class = dplyr::all_of(clsCol)
    ) |>
    dplyr::filter(product_code %in% !!prodCodes) |>
    dplyr::distinct() |>
    dplyr::collect()

  if (nrow(classMap) == 0L) return(empty)

  idMap |>
    dplyr::left_join(prodCodeMap, by = "primary_di", relationship = "many-to-many") |>
    dplyr::left_join(classMap, by = "product_code", relationship = "many-to-many") |>
    dplyr::summarise(
      fda_class = highestFdaClass(device_class),
      .by = extracted_di
    )
}

highestFdaClass <- function(classes) {
  cls <- unique(stats::na.omit(trimws(as.character(classes))))
  cls <- cls[nzchar(cls)]
  if (length(cls) == 0L) return(NA_character_)

  numericCls <- suppressWarnings(as.integer(cls))
  if (any(!is.na(numericCls))) {
    return(as.character(max(numericCls, na.rm = TRUE)))
  }

  cls[[1L]]
}

#' Look up SNOMED CT mappings from a local AccessGUDID database
#'
#' Queries SNOMED CT mappings completely offline for one or more UDI or DI
#' strings using a local AccessGUDID DuckDB database.
#'
#' @param ids A character vector of UDI or Device Identifier (DI) strings.
#' @param gudid A `"gudid_ref"` object created by [gudidFromCon()].
#'
#' @return A [tibble::tibble()] with **potentially multiple rows per element in
#'   `ids`**, preserving input order and duplicates, containing: `udi`,
#'   `snomed_id`, and `snomed_name`. Inputs with no mapping or invalid format
#'   return a single row with `NA` SNOMED fields.
#'
#' @importFrom dplyr distinct left_join select mutate filter collect all_of
#' @importFrom tibble tibble
#' @importFrom stats na.omit
#' @export
#'
#' @examples
#' \dontrun{
#' lookupGudidSnomed(c("(01)00884521062852", "00884521062852"), gudid = gudid)
#' }
lookupGudidSnomed <- function(ids, gudid) {
  validateGudidRef(gudid)

  inputTbl <- tibble::tibble(
    udi           = as.character(ids),
    detected_type = detectIdType(ids)
  )

  uniqueResults <- fetchSnomedLocal(inputTbl, gudid)

  inputTbl |>
    dplyr::left_join(
      uniqueResults,
      by = c("udi", "detected_type"),
      relationship = "many-to-many"
    ) |>
    dplyr::select("udi", "snomed_id", "snomed_name")
}

pickCol <- function(tbl, candidates) {
  col <- findCol(tbl, candidates)
  if (is.null(col)) {
    available <- colnames(tbl)
    cli::cli_abort(c(
      "Expected one of these columns: {.field {candidates}}.",
      "i" = "Available columns: {.field {available}}."
    ))
  }
  col
}

fetchSnomedLocal <- function(inputTbl, gudid) {
  uniqueIds <- inputTbl |>
    dplyr::distinct(dplyr::pick("udi", "detected_type")) |>
    dplyr::mutate(extracted_di = extractDi(udi, detected_type))

  validDis <- unique(stats::na.omit(uniqueIds$extracted_di))

  if (length(validDis) == 0L) {
    return(
      uniqueIds |>
        dplyr::mutate(
          snomed_id   = NA_character_,
          snomed_name = NA_character_
        ) |>
        dplyr::select(-extracted_di)
    )
  }

  idMap <- gudid$identifiers |>
    dplyr::filter(device_id %in% !!validDis) |>
    dplyr::select("extracted_di" = "device_id",
                  "primary_di") |>
    dplyr::distinct() |>
    dplyr::collect()

  primaryDis <- unique(stats::na.omit(idMap$primary_di))

  snomedRaw <- gudid$snomed_mappings |>
    dplyr::filter(primary_di %in% !!primaryDis) |>
    dplyr::select("primary_di", "snomed") |>
    dplyr::distinct() |>
    dplyr::collect()

  snomedTbl <- parseSnomedMappings(snomedRaw)

  uniqueIds |>
    dplyr::left_join(idMap, by = "extracted_di", relationship = "many-to-many") |>
    dplyr::left_join(snomedTbl, by = "primary_di", relationship = "many-to-many") |>
    dplyr::select("udi", "detected_type", "snomed_id", "snomed_name")
}

parseSnomedMappings <- function(snomedRaw) {
  if (nrow(snomedRaw) == 0L) {
    return(tibble::tibble(
      primary_di  = character(0),
      snomed_id   = character(0),
      snomed_name = character(0)
    ))
  }

  purrr::pmap(snomedRaw, \(primary_di, snomed) {
    val <- trimws(as.character(snomed))
    if (is.na(val) || !nzchar(val)) {
      return(tibble::tibble(
        primary_di  = primary_di,
        snomed_id   = NA_character_,
        snomed_name = NA_character_
      ))
    }

    entries <- trimws(unlist(strsplit(val, "\\s*[;\\r\\n]+\\s*", perl = TRUE)))
    entries <- entries[nzchar(entries)]

    purrr::map(entries, \(entry) {
      hasId <- grepl("^\\d+", entry, perl = TRUE)
      id <- if (hasId) sub("^(\\d+).*$", "\\1", entry, perl = TRUE) else NA_character_
      rest <- if (hasId) sub("^\\d+\\s*[:^~-]*\\s*", "", entry, perl = TRUE) else entry
      rest <- trimws(rest)

      tibble::tibble(
        primary_di  = primary_di,
        snomed_id   = id,
        snomed_name = if (nzchar(rest)) rest else NA_character_
      )
    }) |>
      purrr::list_rbind()
  }) |>
    purrr::list_rbind() |>
    dplyr::distinct()
}

findCol <- function(tbl, candidates) {
  matched <- intersect(candidates, colnames(tbl))
  if (length(matched) == 0L) return(NULL)
  matched[[1L]]
}

#' Look up GMDN terms from a local AccessGUDID database
#'
#' Queries Global Medical Device Nomenclature (GMDN) terms for one or more UDI
#' or DI strings completely offline using a local AccessGUDID DuckDB database.
#'
#' @param ids A character vector of UDI or Device Identifier (DI) strings.
#' @param gudid A `"gudid_ref"` object created by [gudidFromCon()].
#'
#' @return A [tibble::tibble()] with **potentially multiple rows per element in
#'   `ids`**, preserving input order and duplicates, containing: `udi`,
#'   `gmdn_code`, `gmdn_name`, and `gmdn_definition`. Devices with no recorded
#'   GMDN terms return a single row with `NA` GMDN fields.
#'
#' @importFrom dplyr distinct left_join select mutate filter collect
#' @importFrom tibble tibble
#' @importFrom stats na.omit
#' @export
#'
#' @examples
#' \dontrun{
#' lookupGudidGmdn("(01)00884521062852", gudid = gudid)
#' }
lookupGudidGmdn <- function(ids, gudid) {
  validateGudidRef(gudid)

  inputTbl <- tibble::tibble(
    udi           = as.character(ids),
    detected_type = detectIdType(ids)
  )

  uniqueResults <- fetchGmdnLocal(inputTbl, gudid)

  inputTbl |>
    dplyr::left_join(
      uniqueResults,
      by = c("udi", "detected_type"),
      relationship = "many-to-many"
    ) |>
    dplyr::select(
      "udi", "gmdn_code", "gmdn_name", "gmdn_definition"
    )
}

fetchGmdnLocal <- function(inputTbl, gudid) {
  uniqueIds <- inputTbl |>
    dplyr::distinct(dplyr::pick("udi", "detected_type")) |>
    dplyr::mutate(extracted_di = extractDi(udi, detected_type))

  validDis <- unique(stats::na.omit(uniqueIds$extracted_di))

  if (length(validDis) == 0L) {
    return(
      uniqueIds |>
        dplyr::mutate(
          gmdn_code       = NA_character_,
          gmdn_name       = NA_character_,
          gmdn_definition = NA_character_,
          gmdn_status     = NA_character_,
          implantable     = NA_character_
        ) |>
        dplyr::select(-"extracted_di")
    )
  }

  idMap <- gudid$identifiers |>
    dplyr::filter(device_id %in% !!validDis) |>
    dplyr::select("extracted_di" = "device_id", "primary_di") |>
    dplyr::distinct() |>
    dplyr::collect()

  primaryDis <- unique(stats::na.omit(idMap$primary_di))

  gmdnTbl <- gudid$gmdn_terms |>
    dplyr::filter(primary_di %in% !!primaryDis) |>
    dplyr::select(
      "primary_di",
      "gmdn_code",
      "gmdn_name"       = "gmdn_pt_name",
      "gmdn_definition" = "gmdn_pt_definition",
      "gmdn_status"     = "gmdn_code_status",
      "implantable"
    ) |>
    dplyr::collect()

  uniqueIds |>
    dplyr::left_join(idMap, by = "extracted_di", relationship = "many-to-many") |>
    dplyr::left_join(gmdnTbl, by = "primary_di", relationship = "many-to-many") |>
    dplyr::select(
      "udi", "detected_type",
      "gmdn_code", "gmdn_name", "gmdn_definition", "gmdn_status", "implantable"
    )
}

validateGudidRef <- function(gudid) {
  if (!inherits(gudid, "gudid_ref")) {
    cli::cli_abort(c(
      "{.arg gudid} must be a {.cls gudid_ref} object.",
      "i" = "Create one from a DuckDB connection with {.fn gudidFromCon}."
    ))
  }
}

detectIdType <- function(id) {
  x <- trimws(as.character(id))

  dplyr::case_when(
    is.na(x) | !nzchar(x)                                             ~ "invalid",
    grepl("^\\(01\\)|^[+=]|^01\\d{14}.+|[()/$\\x1d]", x, perl = TRUE) ~ "udi",
    grepl("^[A-Za-z0-9]{6,25}$", x)                                   ~ "di",
    TRUE                                                              ~ "invalid"
  )
}

extractDi <- function(id, type) {
  x <- trimws(as.character(id))

  dplyr::case_when(
    type == "di"                                 ~ x,
    type == "udi" & grepl("^\\(01\\)\\d{14}", x) ~ sub("^\\(01\\)(\\d{14}).*$", "\\1", x),
    type == "udi" & grepl("^01\\d{14}", x)       ~ sub("^01(\\d{14}).*$", "\\1", x),
    type == "udi" & grepl("^\\+", x)             ~ sub("^\\+([A-Za-z0-9]+).*$", "\\1", x),
    type == "udi" & grepl("^=", x)               ~ sub("^=([A-Za-z0-9]{1,20}).*$", "\\1", x),
    TRUE                                         ~ NA_character_
  )
}
