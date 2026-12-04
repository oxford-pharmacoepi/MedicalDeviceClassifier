#' Look up device and product metadata from a local NHS dm+d database
#'
#' Queries a local NHS dm+d DuckDB database for one or more dm+d SNOMED CT
#' concept IDs (`vtmid`, `vpid`, `vppid`, `apid`, `appid`), resolving product
#' names, brand, supplier, and VTM name up the dm+d hierarchy (`AMPP` -> `AMP` ->
#' `VMPP` -> `VMP` -> `VTM`).
#'
#' @param ids A character (or numeric) vector of dm+d SNOMED CT concept IDs
#'   (6 to 18 digits).
#' @param dmd A `"dmd_ref"` object created by [dmdFromCon()].
#'
#' @return A [tibble::tibble()] with **one row per element in `ids`**,
#'   preserving input order and duplicates, containing: `ids`, `brand_name`,
#'   `supplier_name`, `product_description`, and `vtm_name`.
#'
#' @importFrom dplyr distinct left_join select filter collect if_else mutate
#'   coalesce bind_rows pick
#' @importFrom tibble tibble
#' @importFrom stats na.omit
#' @export
#'
#' @examples
#' \dontrun{
#' lookupDmdDevice(c("322236009", "39720311000001101"), dmd = dmd)
#' }
lookupDmdDevice <- function(ids, dmd) {
  validateDmdRef(dmd)

  inputTbl <- tibble::tibble(
    query_id = as.character(ids),
    clean_id = normalizeDmdCode(ids)
  )

  uniqueResults <- fetchDmdDeviceLocal(unique(stats::na.omit(inputTbl$clean_id)), dmd)

  inputTbl |>
    dplyr::left_join(uniqueResults, by = "clean_id", na_matches = "never") |>
    dplyr::select(
      "ids" = "query_id",
      "brand_name",
      "supplier_name",
      "product_description",
      "vtm_name"
    )
}

#' @noRd
fetchDmdDeviceLocal <- function(validKeys, dmd) {
  emptyResult <- tibble::tibble(
    clean_id            = character(),
    brand_name          = character(),
    supplier_name       = character(),
    product_description = character(),
    vtm_name            = character()
  )

  if (length(validKeys) == 0L) {
    return(emptyResult)
  }

  # 1. Match directly against the five dm+d hierarchy tables
  amppDirect <- dmd$ampp |>
    dplyr::filter(.data$appid %in% !!validKeys) |>
    dplyr::select(clean_id = "appid", "apid", pack_name = "name") |>
    dplyr::collect()

  ampDirect <- dmd$amp |>
    dplyr::filter(.data$apid %in% !!validKeys) |>
    dplyr::select(clean_id = "apid", "vpid") |>
    dplyr::collect() |>
    dplyr::mutate(apid = .data$clean_id)

  vmppDirect <- dmd$vmpp |>
    dplyr::filter(.data$vppid %in% !!validKeys) |>
    dplyr::select(clean_id = "vppid", "vpid", pack_name = "name") |>
    dplyr::collect()

  vmpDirect <- dmd$vmp |>
    dplyr::filter(.data$vpid %in% !!validKeys) |>
    dplyr::select(clean_id = "vpid", "vtmid") |>
    dplyr::collect() |>
    dplyr::mutate(vpid = .data$clean_id)

  vtmDirect <- dmd$vtm |>
    dplyr::filter(.data$vtmid %in% !!validKeys) |>
    dplyr::select(clean_id = "vtmid") |>
    dplyr::collect() |>
    dplyr::mutate(vtmid = .data$clean_id)

  matched <- dplyr::bind_rows(
    amppDirect, ampDirect, vmppDirect, vmpDirect, vtmDirect
  ) |>
    dplyr::distinct(dplyr::pick("clean_id"), .keep_all = TRUE)

  if (nrow(matched) == 0L) {
    return(emptyResult)
  }

  for (col in c("apid", "vpid", "vtmid", "pack_name")) {
    if (!col %in% names(matched)) matched[[col]] <- NA_character_
  }

  # 2. Traverse up the hierarchy: AMP -> VMP -> VTM
  allApids <- unique(stats::na.omit(matched$apid))
  ampDetails <- if (length(allApids) > 0L) {
    dmd$amp |>
      dplyr::filter(.data$apid %in% !!allApids) |>
      dplyr::select(
        "apid",
        amp_vpid = "vpid",
        brand_name = "name",
        amp_desc = "desc",
        "suppcd"
      ) |>
      dplyr::collect()
  } else {
    tibble::tibble(
      apid = character(), amp_vpid = character(),
      brand_name = character(), amp_desc = character(), suppcd = character()
    )
  }

  matched <- matched |>
    dplyr::left_join(ampDetails, by = "apid", na_matches = "never") |>
    dplyr::mutate(vpid = dplyr::coalesce(.data$vpid, .data$amp_vpid)) |>
    dplyr::select(-"amp_vpid")

  allVpids <- unique(stats::na.omit(matched$vpid))
  vmpDetails <- if (length(allVpids) > 0L) {
    dmd$vmp |>
      dplyr::filter(.data$vpid %in% !!allVpids) |>
      dplyr::select("vpid", vmp_vtmid = "vtmid", generic_name = "name") |>
      dplyr::collect()
  } else {
    tibble::tibble(vpid = character(), vmp_vtmid = character(), generic_name = character())
  }

  matched <- matched |>
    dplyr::left_join(vmpDetails, by = "vpid", na_matches = "never") |>
    dplyr::mutate(vtmid = dplyr::coalesce(.data$vtmid, .data$vmp_vtmid)) |>
    dplyr::select(-"vmp_vtmid")

  allVtmids <- unique(stats::na.omit(matched$vtmid))
  vtmDetails <- if (length(allVtmids) > 0L) {
    dmd$vtm |>
      dplyr::filter(.data$vtmid %in% !!allVtmids) |>
      dplyr::select("vtmid", vtm_name = "name") |>
      dplyr::collect()
  } else {
    tibble::tibble(vtmid = character(), vtm_name = character())
  }

  # 3. Decode supplier lookup and assemble final columns
  supplierLkp <- dmd$lookup |>
    dplyr::filter(.data$category == "supplier") |>
    dplyr::select(suppcd = "cd", supplier_name = "desc") |>
    dplyr::collect()

  matched |>
    dplyr::left_join(vtmDetails, by = "vtmid", na_matches = "never") |>
    dplyr::left_join(supplierLkp, by = "suppcd", na_matches = "never") |>
    dplyr::mutate(
      product_description = dplyr::coalesce(
        .data$pack_name,
        .data$amp_desc,
        .data$generic_name,
        .data$vtm_name
      )
    ) |>
    dplyr::select(
      "clean_id",
      "brand_name",
      "supplier_name",
      "product_description",
      "vtm_name"
    )
}

#' @noRd
validateDmdRef <- function(dmd) {
  if (!inherits(dmd, "dmd_ref")) {
    cli::cli_abort(c(
      "{.arg dmd} must be a {.cls dmd_ref} object.",
      "i" = "Create one from a DuckDB connection with {.fn dmdFromCon}."
    ))
  }
}

#' Normalize and validate dm+d SNOMED CT concept IDs (6-18 digits)
#' @noRd
normalizeDmdCode <- function(id) {
  x <- trimws(as.character(id))
  dplyr::if_else(!is.na(x) & grepl("^\\d{6,18}$", x), x, NA_character_)
}
