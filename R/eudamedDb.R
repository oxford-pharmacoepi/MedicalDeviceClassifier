#' Download the latest EUDAMED bulk UDI extract and reference tables
#'
#' Downloads the official European Commission DG SANTE EUDAMED public bulk UDI
#' extract (`eudamed-udi-full.json.gz`) and English reference lookup tables
#' (`reference_en.json`) into a folder ready for [buildEudamedDb()].
#'
#' Both endpoints are public open-data APIs requiring no login or API key
#' (governed by European Commission Decision 2011/833/EU; EMDN codes are
#' provided free of charge under EU MDR Article 26). Downloaded data reflects
#' manufacturer-submitted public records and should be attributed to the
#' European Commission (EUDAMED / DG SANTE).
#'
#' @param destDir A single string specifying the directory where the downloaded
#'   files will be saved. Created recursively if it does not exist.
#' @param url Optional single string specifying a direct URL to the EUDAMED
#'   bulk UDI JSONL archive. If `NULL` (default), uses the official DG SANTE
#'   bulk endpoint.
#' @param refUrl Optional single string specifying a direct URL to the EUDAMED
#'   reference lookup API. If `NULL` (default), uses the official DG SANTE
#'   English reference endpoint.
#' @param overwrite A single logical value. If `FALSE` (default), aborts if
#'   target files already exist in `destDir`. If `TRUE`, replaces existing
#'   files.
#'
#' @return Invisibly returns `destDir`, the path containing the downloaded
#'   EUDAMED files.
#'
#' @importFrom curl curl_download curl_fetch_memory new_handle handle_setheaders
#'   parse_headers_list
#' @importFrom jsonlite fromJSON write_json
#' @importFrom stringr str_squish
#' @importFrom cli cli_abort cli_inform cli_alert_success
#' @export
#'
#' @examples
#' \dontrun{
#' # Download and build a local DuckDB database in one pipeline
#' downloadEudamed(destDir = here::here("data/eudamed")) |>
#'   buildEudamedDb(dbPath = here::here("eudamed.duckdb"))
#' }
downloadEudamed <- function(destDir,
                            url = NULL,
                            refUrl = NULL,
                            overwrite = FALSE) {

  if (!is.character(destDir) || length(destDir) != 1L || is.na(destDir) || !nzchar(destDir)) {
    cli::cli_abort("{.arg destDir} must be a single non-empty directory path string.")
  }
  if (!is.null(url) &&
      (!is.character(url) || length(url) != 1L || is.na(url) || !nzchar(url))) {
    cli::cli_abort("{.arg url} must be {.val NULL} or a single non-empty URL string.")
  }
  if (!is.null(refUrl) &&
      (!is.character(refUrl) || length(refUrl) != 1L || is.na(refUrl) || !nzchar(refUrl))) {
    cli::cli_abort("{.arg refUrl} must be {.val NULL} or a single non-empty URL string.")
  }
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
    cli::cli_abort("{.arg overwrite} must be {.val TRUE} or {.val FALSE}.")
  }

  if (is.null(url)) {
    url <- "https://api.datalake.sante.service.ec.europa.eu/eudamed-udi-full/?format=json&api-version=v1.0"
  }
  if (is.null(refUrl)) {
    refUrl <- "https://api.datalake.sante.service.ec.europa.eu/eudamed/reference?LANGUAGE=en&format=json&api-version=v1.0"
  }

  dirCreated <- !dir.exists(destDir)
  if (dirCreated) {
    dir.create(destDir, recursive = TRUE)
  }

  dataFile <- "eudamed-udi-full.json.gz"
  metaFile <- "eudamed-udi-full.meta.json"
  refFile <- "reference_en.json"

  dataPath <- file.path(destDir, dataFile)
  refPath <- file.path(destDir, refFile)

  for (target in c(dataPath, refPath)) {
    if (file.exists(target) && !overwrite) {
      cli::cli_abort(c(
        "Target file already exists at {.path {target}}.",
        "i" = "Set {.code overwrite = TRUE} to replace it."
      ))
    }
  }

  stageDir <- tempfile(pattern = ".eudamed-download-", tmpdir = destDir)
  dir.create(stageDir, recursive = TRUE)
  on.exit({
    unlink(stageDir, recursive = TRUE, force = TRUE)
    if (dirCreated && dir.exists(destDir) &&
        length(list.files(destDir, all.files = TRUE, no.. = TRUE)) == 0L) {
      unlink(destDir, recursive = TRUE, force = TRUE)
    }
  }, add = TRUE)

  stageDataPath <- file.path(stageDir, dataFile)
  stageMetaPath <- file.path(stageDir, metaFile)

  ua <- "MedicalDeviceClassifier (R package)"

  # Probe headers (ETag / Last-Modified) for metadata tracking
  metaInfo <- list(
    url = url,
    etag = "",
    last_modified = "",
    downloaded_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  )
  probeHandle <- curl::new_handle(maxfilesize = 1024L)
  curl::handle_setheaders(probeHandle, "User-Agent" = ua, "Range" = "bytes=0-0")
  probeRes <- tryCatch(
    curl::curl_fetch_memory(url, handle = probeHandle),
    error = function(e) NULL
  )
  if (!is.null(probeRes) && probeRes$status_code %in% c(200L, 206L)) {
    hdrs <- curl::parse_headers_list(probeRes$headers)
    if (!is.null(hdrs[["etag"]])) metaInfo$etag <- as.character(hdrs[["etag"]])
    if (!is.null(hdrs[["last-modified"]])) {
      metaInfo$last_modified <- as.character(hdrs[["last-modified"]])
    }
  }

  cli::cli_inform("Downloading EUDAMED bulk UDI extract ({.file {dataFile}})...")
  dlHandle <- curl::new_handle()
  curl::handle_setheaders(dlHandle, "User-Agent" = ua)
  tryCatch(
    curl::curl_download(url = url, destfile = stageDataPath, quiet = FALSE, handle = dlHandle),
    error = function(e) {
      cli::cli_abort(
        c(
          "Failed to download EUDAMED bulk UDI extract from {.url {url}}.",
          "i" = "Check your network connection or pass a direct link via {.arg url}."
        ),
        parent = e
      )
    }
  )

  if (!file.exists(stageDataPath) || isTRUE(file.info(stageDataPath)$size <= 0)) {
    cli::cli_abort(
      "Downloaded EUDAMED bulk UDI file from {.url {url}} is empty."
    )
  }

  jsonlite::write_json(metaInfo, path = stageMetaPath, auto_unbox = TRUE, pretty = TRUE)

  cli::cli_inform("Downloading EUDAMED reference lookup tables...")
  downloadEudamedReference(outDir = stageDir, refUrl = refUrl, userAgent = ua)

  publishStagedFiles(
    stageDir = stageDir,
    destDir = destDir,
    files = c(dataFile, metaFile, refFile)
  )

  cli::cli_alert_success(
    "Downloaded EUDAMED bulk UDI extract and reference tables to {.path {destDir}}"
  )
  invisible(destDir)
}

#' Atomically swap staged files into a target directory with rollback on error
#' @noRd
publishStagedFiles <- function(stageDir,
                               destDir,
                               files,
                               extraBackupFiles = character(0L)) {
  backupDir <- tempfile(pattern = ".eudamed-backup-", tmpdir = destDir)
  dir.create(backupDir, recursive = TRUE)
  on.exit(unlink(backupDir, recursive = TRUE, force = TRUE), add = TRUE)

  backedUp <- character(0L)
  published <- character(0L)

  rollback <- function() {
    for (f in rev(published)) {
      dst <- file.path(destDir, f)
      if (file.exists(dst)) unlink(dst, force = TRUE)
    }
    for (f in rev(backedUp)) {
      src <- file.path(backupDir, f)
      dst <- file.path(destDir, f)
      if (file.exists(src)) suppressWarnings(file.rename(src, dst))
    }
  }

  backupTargets <- unique(c(files, extraBackupFiles))
  for (f in backupTargets) {
    livePath <- file.path(destDir, f)
    if (file.exists(livePath)) {
      ok <- suppressWarnings(file.rename(livePath, file.path(backupDir, f)))
      if (!isTRUE(ok)) {
        rollback()
        cli::cli_abort(
          "Failed to replace existing file at {.path {livePath}}. Previous files were left intact."
        )
      }
      backedUp <- c(backedUp, f)
    }
  }

  for (f in files) {
    stagedPath <- file.path(stageDir, f)
    livePath <- file.path(destDir, f)
    ok <- suppressWarnings(file.rename(stagedPath, livePath))
    if (!isTRUE(ok)) {
      rollback()
      cli::cli_abort(
        "Failed to publish staged file to {.path {livePath}}. Previous files were restored."
      )
    }
    published <- c(published, f)
  }

  invisible(TRUE)
}

#' Download paginated EUDAMED English reference tables and write reference_en.json
#' @noRd
downloadEudamedReference <- function(outDir,
                                     refUrl,
                                     userAgent = "MedicalDeviceClassifier (R package)",
                                     maxPages = 200L) {
  nextUrl <- refUrl
  page <- 0L
  byCode <- list()
  totalRows <- 0L

  while (!is.null(nextUrl) && nzchar(nextUrl) && page < maxPages) {
    page <- page + 1L
    h <- curl::new_handle()
    curl::handle_setheaders(h, "User-Agent" = userAgent, "Accept" = "application/json")

    res <- tryCatch(
      curl::curl_fetch_memory(nextUrl, handle = h),
      error = function(e) {
        cli::cli_abort(
          "Failed to fetch EUDAMED reference table page {.val {page}}.",
          parent = e
        )
      }
    )

    isFileUrl <- grepl("^file://", nextUrl, ignore.case = TRUE)
    if ((!isFileUrl && res$status_code != 200L) || (isFileUrl && res$status_code != 0L)) {
      cli::cli_abort(
        "EUDAMED reference API returned HTTP status {.val {res$status_code}} on page {.val {page}}."
      )
    }

    txt <- rawToChar(res$content)
    Encoding(txt) <- "UTF-8"
    payload <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
    vals <- payload$value
    if (length(vals) > 0L) {
      totalRows <- totalRows + length(vals)
      for (r in vals) {
        code <- trimws(as.character(if (is.null(r$CODE)) "" else r$CODE))
        idKey <- normalizeEudamedRefId(r$ID)
        val <- stringr::str_squish(as.character(if (is.null(r$VALUE)) "" else r$VALUE))
        if (nzchar(code) && !is.na(idKey) && nzchar(idKey)) {
          if (is.null(byCode[[code]])) byCode[[code]] <- list()
          byCode[[code]][[idKey]] <- val
        }
      }
    }

    nextUrl <- payload$nextLink
  }

  if (totalRows == 0L) {
    cli::cli_abort("EUDAMED reference API returned no reference records.")
  }

  outPayload <- list(
    fetched_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    total_rows = totalRows,
    by_code = byCode
  )
  refPath <- file.path(outDir, "reference_en.json")
  jsonlite::write_json(outPayload, path = refPath, auto_unbox = TRUE, pretty = TRUE)

  cli::cli_inform("Fetched {totalRows} EUDAMED reference records.")
  invisible(refPath)
}

#' Normalize numeric or string EUDAMED reference IDs to canonical integer strings
#' @noRd
normalizeEudamedRefId <- function(x) {
  if (is.null(x) || length(x) == 0L || is.na(x[[1L]])) {
    return(NA_character_)
  }
  s <- trimws(as.character(x[[1L]]))
  if (!nzchar(s)) {
    return(NA_character_)
  }
  num <- suppressWarnings(as.numeric(s))
  if (!is.na(num) && is.finite(num) && num == floor(num)) {
    return(format(num, scientific = FALSE, trim = TRUE))
  }
  s
}

#' Read reference_en.json into a flat tibble (code, id, value)
#' @noRd
readEudamedReference <- function(refPath) {
  emptyRef <- tibble::tibble(
    code = character(0L),
    id = character(0L),
    value = character(0L)
  )

  if (!file.exists(refPath)) {
    return(emptyRef)
  }

  payload <- jsonlite::fromJSON(refPath, simplifyVector = FALSE)

  if (!is.null(payload$by_code) && length(payload$by_code) > 0L) {
    rows <- purrr::imap(payload$by_code, function(idMap, codeName) {
      if (length(idMap) == 0L) return(emptyRef)
      tibble::tibble(
        code = rep(as.character(codeName), length(idMap)),
        id = vapply(names(idMap), normalizeEudamedRefId, character(1L)),
        value = vapply(
          idMap,
          \(v) stringr::str_squish(as.character(if (is.null(v)) "" else v)),
          character(1L)
        )
      )
    })
    return(dplyr::distinct(dplyr::bind_rows(rows)))
  }

  if (!is.null(payload$value) && length(payload$value) > 0L) {
    rows <- purrr::map(payload$value, function(r) {
      tibble::tibble(
        code = trimws(as.character(if (is.null(r$CODE)) NA_character_ else r$CODE)),
        id = normalizeEudamedRefId(r$ID),
        value = stringr::str_squish(as.character(if (is.null(r$VALUE)) NA_character_ else r$VALUE))
      )
    })
    return(
      dplyr::bind_rows(rows) |>
        dplyr::filter(!is.na(.data$code), nzchar(.data$code), !is.na(.data$id), nzchar(.data$id)) |>
        dplyr::distinct()
    )
  }

  emptyRef
}

#' Create a DuckDB database from EUDAMED bulk JSONL files
#'
#' Streams the EUDAMED bulk UDI extract (`eudamed-udi-full.json.gz`, or an
#' uncompressed `.json`/`.jsonl` file) and reference lookup table
#' (`reference_en.json`) created by [downloadEudamed()] into a local DuckDB
#' database with four tables: `device_families`, `identifiers`, `reference`,
#' and `eudamed_metadata`.
#'
#' @details
#' On-disk builds are staged in a temporary database in the target directory
#' and published only after the build completes, leaving any pre-existing
#' database intact if parsing or validation fails.
#'
#' Input JSONL is parsed strictly (`ignore_errors = false`) so malformed lines
#' fail the build with an error rather than producing blank device rows. In the
#' resulting schema, `identifiers` preserves each DI's own `sterile`,
#' `reusable`, and `medicinal` flags, while `device_families` aggregates
#' SKU-level boolean flags across each family using logical OR (`bool_or()`).
#'
#' @param path A single string specifying the path to the folder containing
#'   the EUDAMED files downloaded by [downloadEudamed()].
#' @param dbPath A single string specifying the output DuckDB file path
#'   (e.g., `here::here("eudamed.duckdb")`), or `NULL` to create a temporary
#'   in-memory DuckDB database.
#' @param overwrite A single logical value. If `FALSE`, aborts if the target
#'   DuckDB file already exists. If `TRUE` (default), deletes the existing
#'   database file before rebuilding. Ignored when `dbPath` is `NULL`.
#'
#' @return If `dbPath` is `NULL`, an open `DBIConnection` to the in-memory
#'   DuckDB database (disconnect with `DBI::dbDisconnect(con, shutdown = TRUE)`
#'   when finished). If `dbPath` is provided, returns `dbPath` invisibly after
#'   writing and closing the database on disk.
#'
#' @importFrom DBI dbConnect dbDisconnect dbExecute dbGetQuery dbQuoteString
#'   dbWriteTable
#' @importFrom duckdb duckdb
#' @importFrom jsonlite fromJSON
#' @importFrom tibble tibble
#' @importFrom dplyr bind_rows distinct filter
#' @importFrom purrr imap map
#' @importFrom stringr str_squish
#' @importFrom cli cli_abort cli_inform cli_warn cli_alert_success
#' @importFrom rlang .data
#' @export
#'
#' @examples
#' \dontrun{
#' # In-memory database (default)
#' con <- buildEudamedDb(path = here::here("data/eudamed"))
#' DBI::dbListTables(con)
#' DBI::dbDisconnect(con, shutdown = TRUE)
#'
#' # Persistent database on disk
#' buildEudamedDb(
#'   path = here::here("data/eudamed"),
#'   dbPath = here::here("eudamed.duckdb")
#' )
#' }
buildEudamedDb <- function(path,
                           dbPath = NULL,
                           overwrite = TRUE) {

  if (!is.character(path) || length(path) != 1L || is.na(path) || !dir.exists(path)) {
    cli::cli_abort("{.arg path} must be a valid path to an existing directory.")
  }
  if (!is.null(dbPath) &&
      (!is.character(dbPath) || length(dbPath) != 1L || is.na(dbPath) || !nzchar(dbPath))) {
    cli::cli_abort("{.arg dbPath} must be {.val NULL} or a single non-empty file path string.")
  }
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
    cli::cli_abort("{.arg overwrite} must be {.val TRUE} or {.val FALSE}.")
  }

  udiFiles <- list.files(
    path,
    pattern = "^eudamed-udi-full\\.(json\\.gz|jsonl\\.gz|json|jsonl)$",
    full.names = TRUE
  )
  if (length(udiFiles) == 0L) {
    cli::cli_abort(c(
      "No EUDAMED bulk UDI file ({.file eudamed-udi-full.json.gz}) found in {.path {path}}.",
      "i" = "Download it first with {.fn downloadEudamed}."
    ))
  }
  udiPath <- udiFiles[[1L]]

  isMemory <- is.null(dbPath)
  stageDir <- NULL
  outDir <- NULL
  dbFile <- NULL
  targetDb <- ":memory:"

  if (!isMemory) {
    outDir <- dirname(dbPath)
    dbFile <- basename(dbPath)

    if (file.exists(dbPath) && !overwrite) {
      cli::cli_abort(c(
        "Database file already exists at {.path {dbPath}}.",
        "i" = "Set {.code overwrite = TRUE} to replace it."
      ))
    }

    if (!dir.exists(outDir)) {
      dir.create(outDir, recursive = TRUE)
    }

    stageDir <- tempfile(pattern = ".eudamed-build-", tmpdir = outDir)
    dir.create(stageDir, recursive = TRUE)
    targetDb <- file.path(stageDir, dbFile)
  }

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = targetDb)
  conClosed <- FALSE

  # Avoid DuckDB 2.0.x Roaring compression corruption on large boolean columns
  if (!isMemory) {
    tryCatch(
      DBI::dbExecute(con, "SET disabled_compression_methods = 'roaring';"),
      error = function(e) NULL
    )
  }

  if (isMemory) {
    cleanup <- TRUE
    on.exit(
      if (cleanup && !conClosed) DBI::dbDisconnect(con, shutdown = TRUE),
      add = TRUE
    )
  } else {
    on.exit({
      if (!conClosed) DBI::dbDisconnect(con, shutdown = TRUE)
      unlink(stageDir, recursive = TRUE, force = TRUE)
    }, add = TRUE)
  }

  # 1. Load reference table
  refPath <- file.path(path, "reference_en.json")
  if (!file.exists(refPath)) {
    cli::cli_warn(
      "No {.file reference_en.json} found in {.path {path}}; coded EUDAMED fields will remain numeric."
    )
  }
  cli::cli_inform("Importing table: {.field reference}")
  refDf <- readEudamedReference(refPath)
  DBI::dbWriteTable(con, "reference", refDf, overwrite = TRUE)

  # 2. Stream bulk JSONL into DuckDB and decode reference IDs in a single pass
  cleanUdiPath <- normalizePath(udiPath, winslash = "/", mustWork = TRUE)
  cli::cli_inform("Streaming {.file {basename(udiPath)}} into DuckDB...")

  sqlSquish <- function(col) {
    sprintf("NULLIF(regexp_replace(trim(COALESCE(%s, '')), '\\s+', ' ', 'g'), '')", col)
  }
  sqlRefKey <- function(col) {
    sprintf(
      "CASE WHEN TRY_CAST(%s AS DOUBLE) IS NOT NULL AND TRY_CAST(%s AS DOUBLE) = floor(TRY_CAST(%s AS DOUBLE))
            THEN CAST(CAST(TRY_CAST(%s AS DOUBLE) AS BIGINT) AS VARCHAR)
            ELSE NULLIF(trim(COALESCE(%s, '')), '') END",
      col, col, col, col, col
    )
  }
  sqlBool <- function(col) {
    sprintf(
      "CASE
         WHEN lower(trim(COALESCE(%s, ''))) IN ('1', 'true', 'yes', 'y') THEN TRUE
         WHEN lower(trim(COALESCE(%s, ''))) IN ('0', 'false', 'no', 'n') THEN FALSE
         ELSE NULL
       END",
      col, col
    )
  }

  tryCatch(
    DBI::dbExecute(con, sprintf(
      "CREATE TEMP TABLE decoded_eudamed AS
       WITH raw_eudamed AS (
         SELECT * FROM read_json(
           %s,
           format = 'newline_delimited',
           ignore_errors = false,
           columns = {
             'BASIC_UDI': 'VARCHAR',
             'PRIMARY_DI': 'VARCHAR',
             'MF_SRN': 'VARCHAR',
             'MF_NAME': 'VARCHAR',
             'TRADE_NAME': 'VARCHAR',
             'DEVICE_NAME': 'VARCHAR',
             'DEVICE_MODEL': 'VARCHAR',
             'REFERENCE': 'VARCHAR',
             'NOMENCLATURE_CODE': 'VARCHAR',
             'RISK_CLASS_ID': 'VARCHAR',
             'APPLICABLE_LEGISLATION_ID': 'VARCHAR',
             'SPECIAL_DEVICE_TYPE_ID': 'VARCHAR',
             'STATUS_ID': 'VARCHAR',
             'LATEST_VERSION': 'VARCHAR',
             'ACTIVE': 'VARCHAR',
             'IMPLANTABLE': 'VARCHAR',
             'STERILE': 'VARCHAR',
             'REUSABLE': 'VARCHAR',
             'MEASURING_FUNCTION': 'VARCHAR',
             'MEDICINAL_PRODUCT': 'VARCHAR',
             'ANIMAL_TISSUES': 'VARCHAR',
             'HUMAN_TISSUES': 'VARCHAR',
             'SELF_TESTING': 'VARCHAR',
             'NEAR_PATIENT_TESTING': 'VARCHAR',
             'COMPANION_DIAGNOSTICS': 'VARCHAR',
             'REAGENT': 'VARCHAR',
             'INSTRUMENT': 'VARCHAR',
             'KIT': 'VARCHAR',
             'MEDICAL_PURPOSE': 'VARCHAR'
           }
         )
       ),
       base AS (
         SELECT
           %s AS basic_udi,
           %s AS primary_di,
           %s AS manufacturer_srn,
           %s AS manufacturer_name,
           %s AS trade_name,
           %s AS device_name,
           %s AS device_model,
           %s AS reference,
           upper(%s) AS emdn_code,
           COALESCE(r_rc.value, %s) AS risk_class,
           COALESCE(r_leg.value, %s) AS legislation,
           COALESCE(r_sp.value, %s) AS special_device_type,
           COALESCE(r_st.value, %s) AS status,
           %s AS is_active,
           %s AS is_implantable,
           %s AS sterile,
           %s AS reusable,
           %s AS measuring,
           %s AS medicinal,
           %s AS animal_tissues,
           %s AS human_tissues,
           %s AS self_testing,
           %s AS near_patient,
           %s AS companion_dx,
           %s AS reagent,
           %s AS instrument,
           %s AS kit,
           substr(%s, 1, 300) AS medical_purpose
         FROM raw_eudamed u
         LEFT JOIN reference r_rc
           ON r_rc.code = 'RISK_CLASS_ID' AND r_rc.id = %s
         LEFT JOIN reference r_leg
           ON r_leg.code = 'APPLICABLE_LEGISLATION_ID' AND r_leg.id = %s
         LEFT JOIN reference r_sp
           ON r_sp.code = 'SPECIAL_DEVICE_TYPE_ID' AND r_sp.id = %s
         LEFT JOIN reference r_st
           ON r_st.code = 'STATUS_ID' AND r_st.id = %s
         WHERE lower(trim(COALESCE(u.LATEST_VERSION, '1'))) NOT IN ('0', 'false')
       )
       SELECT
         base.*,
         %s AS device_class,
         %s AS emdn_category,
         COALESCE(lower(base.special_device_type) = 'software', FALSE) AS is_software
       FROM base
       WHERE base.primary_di IS NOT NULL
          OR base.basic_udi IS NOT NULL
          OR base.trade_name IS NOT NULL
          OR base.device_name IS NOT NULL;",
      DBI::dbQuoteString(con, cleanUdiPath),
      sqlSquish("u.BASIC_UDI"),
      sqlSquish("u.PRIMARY_DI"),
      sqlSquish("u.MF_SRN"),
      sqlSquish("u.MF_NAME"),
      sqlSquish("u.TRADE_NAME"),
      sqlSquish("u.DEVICE_NAME"),
      sqlSquish("u.DEVICE_MODEL"),
      sqlSquish('u."REFERENCE"'),
      sqlSquish("u.NOMENCLATURE_CODE"),
      sqlRefKey("u.RISK_CLASS_ID"),
      sqlRefKey("u.APPLICABLE_LEGISLATION_ID"),
      sqlRefKey("u.SPECIAL_DEVICE_TYPE_ID"),
      sqlRefKey("u.STATUS_ID"),
      sqlBool("u.ACTIVE"),
      sqlBool("u.IMPLANTABLE"),
      sqlBool("u.STERILE"),
      sqlBool("u.REUSABLE"),
      sqlBool("u.MEASURING_FUNCTION"),
      sqlBool("u.MEDICINAL_PRODUCT"),
      sqlBool("u.ANIMAL_TISSUES"),
      sqlBool("u.HUMAN_TISSUES"),
      sqlBool("u.SELF_TESTING"),
      sqlBool("u.NEAR_PATIENT_TESTING"),
      sqlBool("u.COMPANION_DIAGNOSTICS"),
      sqlBool("u.REAGENT"),
      sqlBool("u.INSTRUMENT"),
      sqlBool("u.KIT"),
      sqlSquish("u.MEDICAL_PURPOSE"),
      sqlRefKey("u.RISK_CLASS_ID"),
      sqlRefKey("u.APPLICABLE_LEGISLATION_ID"),
      sqlRefKey("u.SPECIAL_DEVICE_TYPE_ID"),
      sqlRefKey("u.STATUS_ID"),
      eudamedDeviceClassSql("base.risk_class", "base.legislation"),
      eudamedEmdnCategorySql("base.emdn_code")
    )),
    error = function(e) {
      cli::cli_abort(
        c(
          "Failed to parse EUDAMED bulk UDI file {.file {basename(udiPath)}}.",
          "i" = "Ensure the file contains valid newline-delimited JSON records."
        ),
        parent = e
      )
    }
  )

  # 3. Build deduplicated device_families table
  cli::cli_inform("Building table: {.field device_families}")
  DBI::dbExecute(
    con,
    "CREATE OR REPLACE TABLE device_families AS
     WITH grouped AS (
       SELECT
         basic_udi,
         manufacturer_srn,
         any_value(manufacturer_name) AS manufacturer_name,
         any_value(trade_name) AS trade_name,
         any_value(device_name) AS device_name,
         legislation,
         risk_class,
         any_value(device_class) AS device_class,
         emdn_code,
         any_value(emdn_category) AS emdn_category,
         is_implantable,
         is_active,
         any_value(is_software) AS is_software,
         special_device_type,
         bool_or(sterile) AS sterile,
         bool_or(reusable) AS reusable,
         bool_or(measuring) AS measuring,
         bool_or(medicinal) AS medicinal,
         bool_or(animal_tissues) AS animal_tissues,
         bool_or(human_tissues) AS human_tissues,
         bool_or(self_testing) AS self_testing,
         bool_or(near_patient) AS near_patient,
         bool_or(companion_dx) AS companion_dx,
         bool_or(reagent) AS reagent,
         bool_or(instrument) AS instrument,
         bool_or(kit) AS kit,
         any_value(medical_purpose) AS medical_purpose,
         any_value(status) AS status,
         CAST(COUNT(*) AS INTEGER) AS sku_count
       FROM decoded_eudamed
       GROUP BY
         basic_udi,
         manufacturer_srn,
         lower(manufacturer_name),
         lower(trade_name),
         lower(device_name),
         risk_class,
         legislation,
         emdn_code,
         is_active,
         is_implantable,
         special_device_type
     )
     SELECT
       CAST(ROW_NUMBER() OVER () AS INTEGER) AS family_id,
       *
     FROM grouped;"
  )

  # 4. Build full identifiers table ordered for fast DuckDB zonemap lookups
  cli::cli_inform("Building table: {.field identifiers}")
  DBI::dbExecute(
    con,
    "CREATE OR REPLACE TABLE identifiers AS
     SELECT DISTINCT
       f.family_id,
       d.primary_di,
       d.basic_udi,
       d.reference,
       d.device_model,
       d.sterile,
       d.reusable,
       d.medicinal
     FROM decoded_eudamed d
     INNER JOIN device_families f
       ON d.basic_udi IS NOT DISTINCT FROM f.basic_udi
      AND d.manufacturer_srn IS NOT DISTINCT FROM f.manufacturer_srn
      AND lower(d.manufacturer_name) IS NOT DISTINCT FROM lower(f.manufacturer_name)
      AND lower(d.trade_name) IS NOT DISTINCT FROM lower(f.trade_name)
      AND lower(d.device_name) IS NOT DISTINCT FROM lower(f.device_name)
      AND d.risk_class IS NOT DISTINCT FROM f.risk_class
      AND d.legislation IS NOT DISTINCT FROM f.legislation
      AND d.emdn_code IS NOT DISTINCT FROM f.emdn_code
      AND d.is_active IS NOT DISTINCT FROM f.is_active
      AND d.is_implantable IS NOT DISTINCT FROM f.is_implantable
      AND d.special_device_type IS NOT DISTINCT FROM f.special_device_type
     WHERE d.primary_di IS NOT NULL
        OR d.basic_udi IS NOT NULL
        OR d.reference IS NOT NULL
        OR d.device_model IS NOT NULL
     ORDER BY d.primary_di, d.basic_udi;"
  )

  nRecords <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM decoded_eudamed;")$n[[1L]]
  nFamilies <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM device_families;")$n[[1L]]

  DBI::dbExecute(con, "DROP TABLE IF EXISTS decoded_eudamed;")

  # 5. Record source attribution and build metadata
  metaPath <- file.path(path, "eudamed-udi-full.meta.json")
  metaFile <- if (file.exists(metaPath)) {
    tryCatch(jsonlite::fromJSON(metaPath, simplifyVector = TRUE), error = function(e) list())
  } else {
    list()
  }

  getMetaField <- function(field) {
    val <- metaFile[[field]]
    if (is.null(val) || length(val) == 0L || !nzchar(as.character(val[[1L]]))) {
      NA_character_
    } else {
      as.character(val[[1L]])
    }
  }

  metaDf <- tibble::tibble(
    source_attribution = "European Commission (EUDAMED / DG SANTE Public API)",
    source_url = getMetaField("url"),
    etag = getMetaField("etag"),
    last_modified = getMetaField("last_modified"),
    downloaded_at = getMetaField("downloaded_at"),
    source_path = basename(normalizePath(path, mustWork = FALSE)),
    built_at = as.character(Sys.time()),
    n_records = as.numeric(nRecords),
    n_families = as.numeric(nFamilies)
  )
  DBI::dbWriteTable(con, "eudamed_metadata", metaDf, overwrite = TRUE)

  if (isMemory) {
    cleanup <- FALSE
    cli::cli_alert_success(
      "Created in-memory EUDAMED DuckDB database ({nFamilies} device famil{?y/ies} from {nRecords} record{?s})."
    )
    return(con)
  }

  DBI::dbExecute(con, "CHECKPOINT;")
  DBI::dbDisconnect(con, shutdown = TRUE)
  conClosed <- TRUE

  publishStagedFiles(
    stageDir = stageDir,
    destDir = outDir,
    files = dbFile,
    extraBackupFiles = paste0(dbFile, ".wal")
  )

  cli::cli_alert_success(
    "Created EUDAMED DuckDB database ({nFamilies} device famil{?y/ies} from {nRecords} record{?s}) at {.path {dbPath}}"
  )
  invisible(dbPath)
}

#' SQL CASE expression mapping EUDAMED risk_class + legislation to package EU MDR/IVDR labels
#' @noRd
eudamedDeviceClassSql <- function(riskCol, legCol) {
  sprintf(
    "CASE
       WHEN %s IS NULL OR trim(%s) = '' THEN NULL
       WHEN lower(COALESCE(%s, '')) LIKE '%%ivdd%%' OR lower(COALESCE(%s, '')) LIKE '%%98/79%%' THEN NULL
       WHEN lower(%s) LIKE '%%class a%%' OR lower(trim(%s)) = 'a' THEN 'IVD (Class A)'
       WHEN lower(%s) LIKE '%%class b%%' OR lower(trim(%s)) = 'b' THEN 'IVD (Class B)'
       WHEN lower(%s) LIKE '%%class c%%' OR lower(trim(%s)) = 'c' THEN 'IVD (Class C)'
       WHEN lower(%s) LIKE '%%class d%%' OR lower(trim(%s)) = 'd' THEN 'IVD (Class D)'
       WHEN lower(%s) LIKE '%%iii%%' OR lower(%s) LIKE '%%aimd%%' OR lower(%s) LIKE '%%active implantable%%' THEN 'Class III'
       WHEN lower(%s) LIKE '%%iib%%' THEN 'Class IIb'
       WHEN lower(%s) LIKE '%%iia%%' THEN 'Class IIa'
       WHEN regexp_matches(lower(trim(%s)), '(^|[^a-z])(class\\s+i|is|im|ir|i)([^a-z]|$)') THEN 'Class I'
       ELSE NULL
     END",
    riskCol, riskCol,
    legCol, legCol,
    riskCol, riskCol,
    riskCol, riskCol,
    riskCol, riskCol,
    riskCol, riskCol,
    riskCol, riskCol, riskCol,
    riskCol,
    riskCol,
    riskCol
  )
}

#' SQL CASE expression mapping EMDN code first letter to package top-level category
#' @noRd
eudamedEmdnCategorySql <- function(emdnCol) {
  sprintf(
    "CASE upper(substr(trim(COALESCE(%s, '')), 1, 1))
       WHEN 'A' THEN 'A - Devices for Administration, Withdrawal and Collection'
       WHEN 'B' THEN 'B - Haematology and Haemotransfusion Devices'
       WHEN 'C' THEN 'C - Cardiocirculatory System Devices'
       WHEN 'D' THEN 'D - Disinfectants, Antiseptics, Sterilising Agents and Detergents'
       WHEN 'F' THEN 'F - Dialysis Devices'
       WHEN 'G' THEN 'G - Gastrointestinal Devices'
       WHEN 'H' THEN 'H - Suture Devices'
       WHEN 'J' THEN 'J - Active-Implantable Devices'
       WHEN 'K' THEN 'K - Endotherapy and Electrosurgical Devices'
       WHEN 'L' THEN 'L - Reusable Surgical Instruments'
       WHEN 'M' THEN 'M - Devices for General and Specialist Dressings'
       WHEN 'N' THEN 'N - Nervous and Medullary Systems Devices'
       WHEN 'P' THEN 'P - Implantable Prosthetic and Osteosynthesis Devices'
       WHEN 'Q' THEN 'Q - Dental, Ophthalmologic and ENT Devices'
       WHEN 'R' THEN 'R - Respiratory and Anaesthesia Devices'
       WHEN 'S' THEN 'S - Sterilisation Devices'
       WHEN 'T' THEN 'T - Patient Protective Equipment and Incontinence Aids'
       WHEN 'U' THEN 'U - Devices for Urogenital System'
       WHEN 'V' THEN 'V - Various Medical Devices'
       WHEN 'W' THEN 'W - In Vitro Diagnostic Medical Devices'
       WHEN 'X' THEN 'X - Products Without an Intended Medical Purpose (Annex XVI)'
       WHEN 'Y' THEN 'Y - Devices for Persons with Disabilities'
       WHEN 'Z' THEN 'Z - Medical Equipment and Related Accessories, Software and Consumables'
       ELSE NULL
     END",
    emdnCol
  )
}

#' Create single reference to tables in a EUDAMED database
#'
#' Validates a DBI database connection and returns a named list of lazy
#' [dplyr::tbl()] references for all four EUDAMED tables, wrapped in the
#' `"eudamed_ref"` S3 class.
#'
#' @param con A valid, open `DBIConnection` object connected to a EUDAMED
#'   database (such as one created by [buildEudamedDb()]).
#'
#' @return An object of class `"eudamed_ref"` (inheriting from `"list"`),
#'   containing four named `tbl_sql` references: `device_families`,
#'   `identifiers`, `reference`, and `eudamed_metadata`.
#'
#' @importFrom DBI dbIsValid dbListTables
#' @importFrom dplyr tbl
#' @importFrom purrr map
#' @importFrom rlang set_names
#' @importFrom cli cli_abort
#' @export
#'
#' @examples
#' \dontrun{
#' db <- DBI::dbConnect(
#'   duckdb::duckdb(),
#'   dbdir = here::here("eudamed.duckdb"),
#'   read_only = TRUE
#' )
#' eudamed <- eudamedFromCon(db)
#' eudamed$device_families
#' eudamed$identifiers
#' DBI::dbDisconnect(db, shutdown = TRUE)
#' }
eudamedFromCon <- function(con) {
  if (!inherits(con, "DBIConnection") || !DBI::dbIsValid(con)) {
    cli::cli_abort("{.arg con} must be a valid, open {.cls DBIConnection} object.")
  }

  eudamedTables <- rlang::set_names(c(
    "device_families",
    "identifiers",
    "reference",
    "eudamed_metadata"
  ))

  existingTables <- DBI::dbListTables(con)
  missingTables <- setdiff(eudamedTables, existingTables)

  if (length(missingTables) > 0L) {
    cli::cli_abort(c(
      "Database connection is missing expected EUDAMED table{?s}: {.field {missingTables}}.",
      "i" = "Did you build the database with {.fn downloadEudamed} and {.fn buildEudamedDb}?"
    ))
  }

  eudamedRef <- purrr::map(eudamedTables, \(x) dplyr::tbl(src = con, from = x))

  structure(eudamedRef, class = c("eudamed_ref", class(eudamedRef)))
}

#' @export
print.eudamed_ref <- function(x, ...) {
  meta <- tryCatch(dplyr::collect(x$eudamed_metadata), error = function(e) NULL)

  cli::cli_rule("EUDAMED Reference Object")
  if (!is.null(meta) && nrow(meta) > 0L) {
    bullets <- character(0L)
    if (!is.na(meta$last_modified[[1L]])) {
      bullets <- c(bullets, "*" = "Last modified: {.val {meta$last_modified[[1L]]}}")
    }
    bullets <- c(
      bullets,
      "*" = "Built at: {.val {meta$built_at[[1L]]}} ({.val {meta$n_families[[1L]]}} device families from {.val {meta$n_records[[1L]]}} records)"
    )
    cli::cli_bullets(bullets)
  }
  cli::cli_bullets(c(
    "*" = "Tables ({length(x)}): {.field {names(x)}}"
  ))
  invisible(x)
}
