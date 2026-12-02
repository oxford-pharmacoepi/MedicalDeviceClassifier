#' Look up device metadata from a local AccessGUDID database
#'
#' Queries a local AccessGUDID DuckDB database completely offline for one or
#' more UDI or DI strings.
#'
#' @param ids A character vector of UDI or Device Identifier (DI) strings.
#' @param gudid A `"gudid_ref"` object created by [gudidFromCon()].
#'
#' @return A [tibble::tibble()] with **one row per element in `ids`**,
#'   preserving input order and duplicates, containing: `query_id`,
#'   `detected_type`, `status`, `primary_di`, `brand_name`, `manufacturer_name`,
#'   `version_model`, `catalog_number`, `device_description`, and
#'   `product_codes` (list-column).
#'
#' @importFrom dplyr distinct left_join select filter collect summarise
#'   case_when if_else
#' @importFrom purrr map
#' @importFrom tibble tibble
#' @importFrom stats na.omit
#' @importFrom cli cli_abort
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
      query_id, detected_type, status, primary_di,
      brand_name, manufacturer_name, version_model,
      device_description, is_implantable
    )

  inputTbl |>
    dplyr::left_join(uniqueResults, by = c("query_id", "detected_type")) |>
    dplyr::select(
      ids = query_id,
      brand_name,
      manufacturer_name,
      device_description,
      version_model,
      is_implantable
    )
}

fetchDeviceLocal <- function(inputTbl, gudid) {
  uniqueIds <- inputTbl |>
    dplyr::distinct(query_id, detected_type) |>
    dplyr::mutate(extracted_di = extractDi(query_id, detected_type))

  validDis <- unique(stats::na.omit(uniqueIds$extracted_di))

  if (length(validDis) == 0L) {
    return(uniqueIds |>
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
             dplyr::select(-extracted_di))
  }

  idMap <- gudid$identifiers |>
    dplyr::filter(deviceId %in% !!validDis) |>
    dplyr::select(extracted_di = deviceId, primary_di = PrimaryDI) |>
    dplyr::distinct() |>
    dplyr::collect()

  primaryDis <- unique(stats::na.omit(idMap$primary_di))

  gmdnTbl <- gudid$gmdnTerms |>
    dplyr::filter(PrimaryDI %in% !!primaryDis) |>
    dplyr::select(primary_di = PrimaryDI, implantable) |>
    dplyr::collect() |>
    dplyr::mutate(imp_chr = tolower(as.character(implantable))) |>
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
    dplyr::filter(PrimaryDI %in% !!primaryDis) |>
    dplyr::select(
      primary_di         = PrimaryDI,
      brand_name         = brandName,
      manufacturer_name  = companyName,
      version_model      = versionModelNumber,
      catalog_number     = catalogNumber,
      device_description = deviceDescription
    ) |>
    dplyr::collect() |>
    dplyr::left_join(gmdnTbl, by = "primary_di")

  uniqueIds |>
    dplyr::left_join(idMap, by = "extracted_di", relationship = "many-to-many") |>
    dplyr::distinct(query_id, detected_type, .keep_all = TRUE) |>
    dplyr::left_join(devTbl, by = "primary_di") |>
    dplyr::mutate(
      status = dplyr::case_when(
        detected_type == "invalid" ~ "invalid_input",
        is.na(primary_di)          ~ "not_found",
        TRUE                       ~ "ok"
      )
    ) |>
    dplyr::select(-extracted_di)
}

#' Look up the highest FDA device class from openFDA
#'
#' Extracts Device Identifiers (DIs) from one or more UDI or DI strings and
#' batch-queries the openFDA UDI endpoint (`device/udi.json`) to return the
#' highest associated FDA device class (`"3"` > `"2"` > `"1"`).
#'
#' @param ids A character vector of UDI or Device Identifier (DI) strings.
#' @param openfdaApiKey Optional openFDA API key. Defaults to `OPENFDA_API_KEY`.
#'
#' @return A [tibble::tibble()] with **one row per element in `ids`**,
#'   preserving input order and duplicates, containing only two columns:
#'   `udi` and `fda_class`.
#'
#' @importFrom dplyr distinct left_join mutate select summarise
#' @importFrom purrr map map_chr list_rbind
#' @importFrom tibble tibble
#' @importFrom rlang %||%
#' @importFrom stats na.omit
#' @importFrom httr2 request req_url_query req_error req_perform resp_status
#'   resp_body_json
#' @export
#'
#' @examples
#' \dontrun{
#' lookupFdaClass(c("(01)00884521062852", "00884521062852"))
#' }
lookupFdaClass <- function(ids,
                           openfdaApiKey = Sys.getenv("OPENFDA_API_KEY")) {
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

  classTbl <- fetchFdaClassesByDi(validDis, openfdaApiKey = openfdaApiKey)

  inputTbl |>
    dplyr::left_join(classTbl, by = "extracted_di") |>
    dplyr::select(udi, fda_class)
}


fetchFdaClassesByDi <- function(dis,
                                openfdaApiKey = Sys.getenv("OPENFDA_API_KEY")) {
  chunks <- split(dis, ceiling(seq_along(dis) / 50L))

  resTbl <- purrr::map(chunks, \(batch) {
    quoted <- paste0('"', batch, '"', collapse = " OR ")
    query  <- paste0("identifiers.id:(", quoted, ")")

    req <- httr2::request("https://api.fda.gov/device/udi.json") |>
      httr2::req_url_query(search = query, limit = 100L) |>
      httr2::req_error(is_error = \(r) FALSE)

    if (nzchar(openfdaApiKey)) {
      req <- httr2::req_url_query(req, api_key = openfdaApiKey)
    }

    resp <- httr2::req_perform(req)
    if (httr2::resp_status(resp) != 200L) return(tibble::tibble())

    results <- httr2::resp_body_json(resp)$results %||% list()

    purrr::map(results, \(rec) {
      recIds <- purrr::map_chr(
        rec$identifiers %||% list(),
        \(x) as.character(x$id %||% NA_character_)
      )
      matchedDis <- intersect(unique(stats::na.omit(recIds)), batch)
      if (length(matchedDis) == 0L) return(tibble::tibble())

      classes <- purrr::map_chr(
        rec$product_codes %||% list(),
        \(pc) as.character(pc$openfda$device_class %||% NA_character_)
      )

      tibble::tibble(
        extracted_di = matchedDis,
        fda_class    = highestFdaClass(classes)
      )
    }) |>
      purrr::list_rbind()
  }) |>
    purrr::list_rbind()

  if (nrow(resTbl) == 0L) {
    return(tibble::tibble(
      extracted_di = character(0),
      fda_class    = character(0)
    ))
  }

  resTbl |>
    dplyr::summarise(
      fda_class = highestFdaClass(fda_class),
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

#' Look up SNOMED CT mappings from AccessGUDID
#'
#' Queries the NLM AccessGUDID v3 SNOMED endpoint directly for one or more UDI
#' or DI strings. Does not require a local AccessGUDID database.
#'
#' @param ids A character vector of UDI or Device Identifier (DI) strings.
#' @param apiKey UMLS API key required by the NLM SNOMED endpoint. Defaults to
#'   `UMLS_API_KEY`.
#'
#' @return A [tibble::tibble()] with **potentially multiple rows per element in
#'   `ids`**, preserving input order and duplicates, containing: `udi`,
#'   `snomed_id`, and `snomed_name`. Inputs with no mapping or invalid format
#'   return a single row with `NA` SNOMED fields.
#'
#' @importFrom dplyr distinct left_join select
#' @importFrom purrr map pmap list_rbind
#' @importFrom tibble tibble
#' @importFrom rlang %||%
#' @importFrom cli cli_abort
#' @importFrom httr2 request req_url_query req_throttle req_error req_perform
#'   resp_status resp_body_json
#' @export
#'
#' @examples
#' \dontrun{
#' lookupGudidSnomed(c("(01)00884521062852", "00884521062852"))
#' }
lookupGudidSnomed <- function(ids, apiKey = Sys.getenv("UMLS_API_KEY")) {
  if (!is.character(apiKey) || length(apiKey) != 1L || is.na(apiKey) || !nzchar(apiKey)) {
    cli::cli_abort(c(
      "A valid UMLS API key is required for SNOMED lookups.",
      "i" = "Set {.envvar UMLS_API_KEY} or pass {.arg apiKey} explicitly."
    ))
  }

  inputTbl <- tibble::tibble(
    udi           = as.character(ids),
    detected_type = detectIdType(ids)
  )

  uniqueIds <- dplyr::distinct(inputTbl, udi, detected_type)

  pb <- cli::cli_progress_bar(
    name  = "Looking up SNOMED mappings",
    total = nrow(uniqueIds)
  )

  uniqueResults <- purrr::pmap(uniqueIds, \(udi, detected_type) {
    snomed <- fetchSingleSnomed(udi, detected_type, apiKey)
    cli::cli_progress_update(id = pb)

    tibble::tibble(
      udi           = udi,
      detected_type = detected_type,
      snomed_id     = snomed$snomed_id,
      snomed_name   = snomed$snomed_name
    )
  }) |>
    purrr::list_rbind()

  cli::cli_progress_done(id = pb)

  inputTbl |>
    dplyr::left_join(
      uniqueResults,
      by = c("udi", "detected_type"),
      relationship = "many-to-many"
    ) |>
    dplyr::select(udi, snomed_id, snomed_name)
}
fetchSingleSnomed <- function(id, type, apiKey) {
  empty <- tibble::tibble(
    snomed_id   = NA_character_,
    snomed_name = NA_character_
  )

  if (type == "invalid") return(empty)

  req <- httr2::request("https://accessgudid.nlm.nih.gov/api/v3/devices/snomed.json") |>
    httr2::req_url_query(apiKey = apiKey) |>
    httr2::req_throttle(rate = 10 / 1) |>
    httr2::req_error(is_error = \(resp) FALSE)

  req <- if (type == "udi") {
    httr2::req_url_query(req, udi = id)
  } else {
    httr2::req_url_query(req, di = id)
  }

  resp <- httr2::req_perform(req)
  if (httr2::resp_status(resp) != 200L) return(empty)

  concepts <- httr2::resp_body_json(resp)$concepts
  if (length(concepts) == 0L) return(empty)

  purrr::map(concepts, \(x) {
    tibble::tibble(
      snomed_id   = as.character(x$snomedIdentifier %||% NA_character_),
      snomed_name = as.character(x$snomedCTName %||% NA_character_)
    )
  }) |>
    purrr::list_rbind()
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
#'   `gmdn_code`, `gmdn_name`, `gmdn_definition`, `gmdn_status`, and
#'   `implantable`. Devices with no recorded GMDN terms return a single row
#'   with `NA` GMDN fields.
#'
#' @importFrom dplyr left_join select
#' @importFrom tibble tibble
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
      udi, gmdn_code, gmdn_name, gmdn_definition
    )
}

#' @noRd
fetchGmdnLocal <- function(inputTbl, gudid) {
  uniqueIds <- inputTbl |>
    dplyr::distinct(udi, detected_type) |>
    dplyr::mutate(extracted_di = extractDi(udi, detected_type))

  validDis <- unique(stats::na.omit(uniqueIds$extracted_di))

  if (length(validDis) == 0L) {
    return(uniqueIds |>
             dplyr::mutate(
               gmdn_code       = NA_character_,
               gmdn_name       = NA_character_,
               gmdn_definition = NA_character_,
               gmdn_status     = NA_character_,
               implantable     = NA_character_
             ) |>
             dplyr::select(-extracted_di))
  }

  idMap <- gudid$identifiers |>
    dplyr::filter(deviceId %in% !!validDis) |>
    dplyr::select(extracted_di = deviceId, primary_di = PrimaryDI) |>
    dplyr::distinct() |>
    dplyr::collect()

  primaryDis <- unique(stats::na.omit(idMap$primary_di))

  gmdnTbl <- gudid$gmdnTerms |>
    dplyr::filter(PrimaryDI %in% !!primaryDis) |>
    dplyr::select(
      primary_di      = PrimaryDI,
      gmdn_code       = gmdnCode,
      gmdn_name       = gmdnPTName,
      gmdn_definition = gmdnPTDefinition,
      gmdn_status     = gmdnCodeStatus,
      implantable     = implantable
    ) |>
    dplyr::collect()

  uniqueIds |>
    dplyr::left_join(idMap, by = "extracted_di", relationship = "many-to-many") |>
    dplyr::left_join(gmdnTbl, by = "primary_di", relationship = "many-to-many") |>
    dplyr::select(
      udi, detected_type,
      gmdn_code, gmdn_name, gmdn_definition, gmdn_status, implantable
    )
}



# ---- Internal Helpers --------------------------------------------------------

#' @noRd
validateGudidRef <- function(gudid) {
  if (!inherits(gudid, "gudid_ref")) {
    cli::cli_abort(c(
      "{.arg gudid} must be a {.cls gudid_ref} object.",
      "i" = "Create one from a DuckDB connection with {.fn gudidFromCon}."
    ))
  }
}

#' @noRd
detectIdType <- function(id) {
  x <- trimws(as.character(id))

  dplyr::case_when(
    is.na(x) | !nzchar(x)                                             ~ "invalid",
    grepl("^\\(01\\)|^[+=]|^01\\d{14}.+|[()/$\\x1d]", x, perl = TRUE) ~ "udi",
    grepl("^[A-Za-z0-9]{6,25}$", x)                                   ~ "di",
    TRUE                                                              ~ "invalid"
  )
}

#' @noRd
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


