#' Download the latest NHS dm+d release (and optional dm+d bonus mappings)
#'
#' Downloads the latest NHSBSA dm+d XML `.zip` release from NHS TRUD (Item 24),
#' extracts its `.xml` files (including any nested GTIN archives such as
#' `*-GTIN.zip`) into a folder ready for [buildDmdDb()], and optionally downloads
#' the dm+d bonus file (Item 25) containing BNF, ATC, and DDD mappings.
#'
#' @param destDir A single string specifying the directory where the `.zip`
#'   archive and extracted folder will be saved. Created recursively if it does
#'   not exist.
#' @param url Optional single string specifying a direct URL to an NHS dm+d
#'   `.zip` archive. If `NULL` (default), automatically resolves the latest
#'   release via the NHS TRUD API.
#' @param apiKey A single non-empty string containing your NHS TRUD API key.
#'   Defaults to `Sys.getenv("TRUD_API_KEY")`. Required when `url` is `NULL` or
#'   `includeBonus = TRUE`.
#' @param includeBonus A single logical value. If `TRUE` (default), also
#'   downloads the NHS dm+d bonus file (TRUD Item 25) and extracts its BNF,
#'   ATC, and DDD mapping XML into the same output directory.
#' @param overwrite A single logical value. If `FALSE` (default), aborts if
#'   the target `.zip` file or extraction directory already exists. If `TRUE`,
#'   replaces existing files.
#'
#' @return Invisibly returns the path to the extracted directory containing
#'   the `.xml` files.
#'
#' @importFrom curl curl_download curl_fetch_memory
#' @importFrom jsonlite fromJSON
#' @importFrom tools file_path_sans_ext
#' @importFrom utils unzip URLencode
#' @importFrom cli cli_abort cli_inform cli_alert_success
#' @export
#'
#' @examples
#' \dontrun{
#' Sys.setenv(TRUD_API_KEY = "your-trud-api-key")
#'
#' # Download, extract, and build a DuckDB database in one pipeline
#' downloadDmd(destDir = here::here("data")) |>
#'   buildDmdDb(dbPath = here::here("dmd.duckdb"))
#' }
downloadDmd <- function(destDir,
                        url = NULL,
                        apiKey = Sys.getenv("TRUD_API_KEY"),
                        includeBonus = TRUE,
                        overwrite = FALSE) {

  if (!is.character(destDir) || length(destDir) != 1L || is.na(destDir) || !nzchar(destDir)) {
    cli::cli_abort("{.arg destDir} must be a single non-empty directory path string.")
  }
  if (!is.null(url) &&
      (!is.character(url) || length(url) != 1L || is.na(url) || !nzchar(url))) {
    cli::cli_abort("{.arg url} must be {.val NULL} or a single non-empty URL string.")
  }
  if (!is.logical(includeBonus) || length(includeBonus) != 1L || is.na(includeBonus)) {
    cli::cli_abort("{.arg includeBonus} must be {.val TRUE} or {.val FALSE}.")
  }
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
    cli::cli_abort("{.arg overwrite} must be {.val TRUE} or {.val FALSE}.")
  }

  needsApiKey <- is.null(url) || isTRUE(includeBonus)
  if (needsApiKey &&
      (!is.character(apiKey) || length(apiKey) != 1L || is.na(apiKey) || !nzchar(apiKey))) {
    cli::cli_abort(c(
      "{.arg apiKey} must be a single non-empty NHS TRUD API key string.",
      "i" = "Get an API key from your NHS TRUD account and pass it directly or set {.envvar TRUD_API_KEY}."
    ))
  }

  zipName <- NULL
  if (is.null(url)) {
    release <- resolveLatestDmdRelease(itemId = 24L, apiKey = apiKey)
    url <- release$archiveFileUrl
    zipName <- release$archiveFileName
  } else {
    zipName <- basename(sub("\\?.*$", "", url))
  }

  if (!dir.exists(destDir)) {
    dir.create(destDir, recursive = TRUE)
  }

  zipPath <- file.path(destDir, zipName)
  if (file.exists(zipPath)) {
    if (!overwrite) {
      cli::cli_abort(c(
        "Archive already exists at {.path {zipPath}}.",
        "i" = "Set {.code overwrite = TRUE} to replace it."
      ))
    }
    cli::cli_inform("Removing existing archive at {.path {zipPath}}")
    file.remove(zipPath)
  }

  cli::cli_inform("Downloading {.file {zipName}} from NHS TRUD...")
  downloadOk <- FALSE
  on.exit(
    if (!downloadOk && file.exists(zipPath)) file.remove(zipPath),
    add = TRUE
  )

  curl::curl_download(url = url, destfile = zipPath, quiet = FALSE)
  downloadOk <- TRUE

  # Inspect archive layout so the returned path always directly contains .xml files
  zipEntries <- utils::unzip(zipPath, list = TRUE)$Name
  topDirs <- unique(sub("/.*$", "", zipEntries[grepl("/", zipEntries)]))
  hasSingleRoot <- length(topDirs) == 1L && all(startsWith(zipEntries, paste0(topDirs, "/")))

  if (hasSingleRoot) {
    extractTarget <- destDir
    outDir <- file.path(destDir, topDirs)
  } else {
    outDir <- file.path(destDir, tools::file_path_sans_ext(zipName))
    extractTarget <- outDir
  }

  if (dir.exists(outDir)) {
    if (!overwrite) {
      cli::cli_abort(c(
        "Target directory already exists at {.path {outDir}}.",
        "i" = "Set {.code overwrite = TRUE} to replace it."
      ))
    }
    cli::cli_inform("Removing existing directory at {.path {outDir}}")
    unlink(outDir, recursive = TRUE)
  }

  cli::cli_inform("Extracting {.file {zipName}} to {.path {outDir}}...")
  utils::unzip(zipPath, exdir = extractTarget)

  # Unpack any nested archives (e.g. week492026-r2_3-GTIN.zip) inside the dm+d release
  nestedZips <- list.files(outDir, pattern = "\\.zip$", full.names = TRUE, recursive = TRUE)
  for (nz in nestedZips) {
    cli::cli_inform("Extracting nested archive {.file {basename(nz)}}...")
    utils::unzip(nz, exdir = outDir)
  }

  if (isTRUE(includeBonus)) {
    cli::cli_inform("Getting NHS dm+d bonus mappings (BNF, ATC, DDD)...")
    downloadDmdBonus(outDir = outDir, apiKey = apiKey, overwrite = overwrite)
  }

  cli::cli_alert_success("Extracted NHS dm+d release to {.path {outDir}}")
  invisible(outDir)
}

#' Resolve the latest release metadata for an NHS TRUD item
#' @noRd
resolveLatestDmdRelease <- function(itemId, apiKey = Sys.getenv("TRUD_API_KEY")) {
  endpoint <- sprintf(
    "https://isd.digital.nhs.uk/trud/api/v1/keys/%s/items/%d/releases?latest",
    utils::URLencode(apiKey, reserved = TRUE),
    as.integer(itemId)
  )

  cli::cli_inform("Querying NHS TRUD API for latest release of item {.val {itemId}}...")
  res <- tryCatch(
    curl::curl_fetch_memory(endpoint),
    error = function(e) {
      cli::cli_abort(
        c(
          "Failed to reach the NHS TRUD API.",
          "i" = "Check your network connection or pass a direct archive link via {.arg url}."
        ),
        parent = e
      )
    }
  )

  if (res$status_code != 200L) {
    apiMsg <- tryCatch(
      jsonlite::fromJSON(rawToChar(res$content))$message,
      error = function(e) NULL
    )
    cli::cli_abort(c(
      "NHS TRUD API returned HTTP status {.val {res$status_code}} for item {.val {itemId}}.",
      if (!is.null(apiMsg)) c("x" = "TRUD message: {apiMsg}"),
      "i" = "Verify your {.arg apiKey} and confirm you are subscribed to item {.val {itemId}} in TRUD."
    ))
  }

  payload <- jsonlite::fromJSON(rawToChar(res$content), simplifyVector = FALSE)
  if (length(payload$releases) == 0L) {
    cli::cli_abort("No releases returned by NHS TRUD API for item {.val {itemId}}.")
  }

  payload$releases[[1L]]
}

#' Download NHS dm+d bonus file (TRUD Item 25) and extract its XML into outDir
#' @noRd
downloadDmdBonus <- function(outDir,
                             apiKey = Sys.getenv("TRUD_API_KEY"),
                             overwrite = FALSE) {

  if (!is.character(outDir) || length(outDir) != 1L || is.na(outDir) || !nzchar(outDir)) {
    cli::cli_abort("{.arg outDir} must be a single non-empty directory path string.")
  }
  if (!dir.exists(outDir)) {
    dir.create(outDir, recursive = TRUE)
  }

  release <- resolveLatestDmdRelease(itemId = 25L, apiKey = apiKey)

  workDir <- tempfile("dmd_bonus_")
  dir.create(workDir, recursive = TRUE)
  on.exit(unlink(workDir, recursive = TRUE), add = TRUE)

  zipPath <- file.path(workDir, release$archiveFileName)
  extractDir <- file.path(workDir, "extracted")

  cli::cli_inform("Downloading {.file {release$archiveFileName}}...")
  curl::curl_download(url = release$archiveFileUrl, destfile = zipPath, quiet = FALSE)
  utils::unzip(zipPath, exdir = extractDir)

  # dm+d bonus archives typically contain a nested .zip holding f_bnf1_*.xml
  nestedZips <- list.files(extractDir, pattern = "\\.zip$", full.names = TRUE, recursive = TRUE)
  for (nz in nestedZips) {
    utils::unzip(nz, exdir = extractDir)
  }

  xmlFiles <- list.files(extractDir, pattern = "\\.xml$", full.names = TRUE, recursive = TRUE)
  if (length(xmlFiles) == 0L) {
    cli::cli_abort("No {.file .xml} files found inside the NHS dm+d bonus archive.")
  }

  for (xf in xmlFiles) {
    destFile <- file.path(outDir, basename(xf))
    if (file.exists(destFile) && !overwrite) {
      cli::cli_abort(c(
        "Target already exists at {.path {destFile}}.",
        "i" = "Set {.code overwrite = TRUE} to replace existing files."
      ))
    }
    file.copy(xf, destFile, overwrite = TRUE)
  }

  cli::cli_alert_success(
    "Added {length(xmlFiles)} dm+d bonus XML file{?s} to {.path {outDir}}"
  )
  invisible(outDir)
}


#' Create a DuckDB database from NHS dm+d XML files
#'
#' Parses the NHS dm+d XML files in a release directory (such as one created by
#' [downloadDmd()]) and writes each table—including `amp_info` (sizes, colours,
#' and product order numbers), `ampp_pack_info` (pack order numbers), `gtin`
#' (from `f_gtin2_*.xml` or a nested `*-GTIN.zip` archive), a unified
#' `identifiers` table, `lookup`, optional `bnf` mappings (if `f_bnf1_*.xml`
#' is present), and `dmd_metadata`—into a DuckDB database.
#'
#' @param path A single string specifying the path to the folder containing
#'   the NHS dm+d `.xml` files.
#' @param dbPath A single string specifying the output DuckDB file path
#'   (e.g., `here::here("dmd.duckdb")`), or `NULL` to create a temporary
#'   in-memory DuckDB database.
#' @param overwrite A single logical value. If `FALSE`, aborts if the target
#'   DuckDB file already exists. If `TRUE` (default), deletes the existing
#'   database file before rebuilding. Ignored when `dbPath` is `NULL`.
#' @param schema A named list defining the XML-to-table mapping. Defaults to
#'   the built-in dm+d core schema.
#'
#' @return If `dbPath` is `NULL`, an open `DBIConnection` to the in-memory
#'   DuckDB database (disconnect with `DBI::dbDisconnect(con, shutdown = TRUE)`
#'   when finished). If `dbPath` is provided, returns `dbPath` invisibly after
#'   writing and closing the database on disk.
#'
#' @importFrom DBI dbConnect dbDisconnect dbWriteTable dbExecute dbListTables
#' @importFrom duckdb duckdb
#' @importFrom xml2 read_xml xml_find_all xml_find_first xml_text xml_children xml_name
#' @importFrom purrr map_chr map_dfc map_dfr keep
#' @importFrom tibble tibble
#' @importFrom cli cli_abort cli_inform cli_warn cli_alert_success
#' @export
#'
#' @examples
#' \dontrun{
#' # In-memory database (default)
#' con <- buildDmdDb(path = here::here("data/nhsbsa_dmd_1.0.0_20260101000001"))
#' DBI::dbListTables(con)
#' DBI::dbDisconnect(con, shutdown = TRUE)
#'
#' # Persistent database on disk
#' buildDmdDb(
#'   path = here::here("data/nhsbsa_dmd_1.0.0_20260101000001"),
#'   dbPath = here::here("dmd.duckdb")
#' )
#' }
buildDmdDb <- function(path,
                       dbPath = NULL,
                       overwrite = TRUE,
                       schema = dmdSchema()) {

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

  xmlFiles <- list.files(path, pattern = "\\.xml$", full.names = TRUE, recursive = TRUE)
  if (length(xmlFiles) == 0L) {
    cli::cli_abort("No {.file .xml} files found in {.path {path}}.")
  }

  isMemory <- is.null(dbPath)

  if (!isMemory) {
    outDir <- dirname(dbPath)
    if (!dir.exists(outDir)) {
      dir.create(outDir, recursive = TRUE)
    }

    if (file.exists(dbPath)) {
      if (!overwrite) {
        cli::cli_abort(c(
          "Database file already exists at {.path {dbPath}}.",
          "i" = "Set {.code overwrite = TRUE} to replace it."
        ))
      }
      cli::cli_inform("Removing existing database at {.path {dbPath}}")
      file.remove(dbPath)

      walPath <- paste0(dbPath, ".wal")
      if (file.exists(walPath)) {
        file.remove(walPath)
      }
    }
  }

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = if (isMemory) ":memory:" else dbPath)

  if (isMemory) {
    cleanup <- TRUE
    on.exit(if (cleanup) DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  } else {
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  }

  # Unpack nested *-GTIN.zip on the fly if f_gtin2_*.xml is not already extracted
  searchDirs <- path
  if (length(list.files(path, pattern = "^f_gtin2_.*\\.xml$", recursive = TRUE)) == 0L) {
    gtinZips <- list.files(
      path,
      pattern = "gtin.*\\.zip$",
      ignore.case = TRUE,
      full.names = TRUE,
      recursive = TRUE
    )
    if (length(gtinZips) > 0L) {
      gtinTmp <- tempfile("dmd_gtin_")
      dir.create(gtinTmp, recursive = TRUE)
      on.exit(unlink(gtinTmp, recursive = TRUE), add = TRUE)
      cli::cli_inform("Extracting nested GTIN archive {.file {basename(gtinZips[[1L]])}}...")
      utils::unzip(gtinZips[[1L]], exdir = gtinTmp)
      searchDirs <- c(path, gtinTmp)
    }
  }

  tablesWritten <- 0L
  prefixes <- unique(purrr::map_chr(schema, "prefix"))

  for (pref in prefixes) {
    pattern <- paste0("^", pref, "_.*\\.xml$")
    matched <- list.files(searchDirs, pattern = pattern, full.names = TRUE, recursive = TRUE)

    if (length(matched) == 0L) {
      cli::cli_warn("Missing XML file for prefix {.val {pref}}; skipping.")
      next
    }

    cli::cli_inform("Reading XML: {.file {basename(matched[[1L]])}}")
    doc <- xml2::read_xml(matched[[1L]])

    subSchemas <- purrr::keep(schema, \(x) identical(x$prefix, pref))

    for (tblName in names(subSchemas)) {
      spec <- subSchemas[[tblName]]
      cli::cli_inform("Importing table: {.field {tblName}}")
      nodes <- xml2::xml_find_all(doc, spec$xpath)
      df <- purrr::map_dfc(spec$fields, \(tag) extractXmlTag(nodes, tag))
      DBI::dbWriteTable(con, tblName, df, overwrite = TRUE)
      tablesWritten <- tablesWritten + 1L
    }

    rm(doc)
    gc(verbose = FALSE)
  }

  # Parse and combine all lookup categories into a single `lookup` table
  lookupFile <- list.files(searchDirs, pattern = "^f_lookup2_.*\\.xml$", full.names = TRUE, recursive = TRUE)
  if (length(lookupFile) > 0L) {
    cli::cli_inform("Reading XML: {.file {basename(lookupFile[[1L]])}}")
    doc <- xml2::read_xml(lookupFile[[1L]])
    categories <- xml2::xml_children(doc)

    lookupDf <- purrr::map_dfr(categories, function(catNode) {
      items <- xml2::xml_children(catNode)
      tibble::tibble(
        category = tolower(xml2::xml_name(catNode)),
        cd       = extractXmlTag(items, "CD"),
        desc     = extractXmlTag(items, "DESC")
      )
    })

    cli::cli_inform("Importing table: {.field lookup}")
    DBI::dbWriteTable(con, "lookup", lookupDf, overwrite = TRUE)
    tablesWritten <- tablesWritten + 1L
    rm(doc)
    gc(verbose = FALSE)
  }

  # Optional: parse BNF / ATC / DDD bonus file if present
  bnfFile <- list.files(searchDirs, pattern = "^f_bnf1_.*\\.xml$", full.names = TRUE, recursive = TRUE)
  if (length(bnfFile) > 0L) {
    cli::cli_inform("Reading XML: {.file {basename(bnfFile[[1L]])}}")
    doc <- xml2::read_xml(bnfFile[[1L]])
    nodes <- xml2::xml_find_all(doc, ".//VMPS/VMP")

    bnfDf <- tibble::tibble(
      vpid      = extractXmlTag(nodes, "VPID"),
      bnf       = extractXmlTag(nodes, "BNF"),
      atc       = extractXmlTag(nodes, "ATC"),
      ddd       = extractXmlTag(nodes, "DDD"),
      ddd_uomcd = extractXmlTag(nodes, "DDD_UOMCD")
    )

    cli::cli_inform("Importing table: {.field bnf}")
    DBI::dbWriteTable(con, "bnf", bnfDf, overwrite = TRUE)
    tablesWritten <- tablesWritten + 1L
    rm(doc)
    gc(verbose = FALSE)
  }

  # Build unified `identifiers` table (GTINs, order numbers, and previous IDs)
  cli::cli_inform("Building table: {.field identifiers}")
  buildDmdIdentifiersTable(con)
  tablesWritten <- tablesWritten + 1L

  # Record release metadata
  vmpFiles <- list.files(searchDirs, pattern = "^f_vmp2_.*\\.xml$", recursive = TRUE)
  releaseId <- if (length(vmpFiles) > 0L) {
    sub("^f_vmp2_(.*)\\.xml$", "\\1", basename(vmpFiles[[1L]]))
  } else {
    NA_character_
  }

  metaDf <- tibble::tibble(
    release_id  = releaseId,
    source_path = basename(normalizePath(path, mustWork = FALSE)),
    built_at    = as.character(Sys.time())
  )
  DBI::dbWriteTable(con, "dmd_metadata", metaDf, overwrite = TRUE)
  tablesWritten <- tablesWritten + 1L

  if (isMemory) {
    cleanup <- FALSE
    cli::cli_alert_success(
      "Created in-memory DuckDB database with {tablesWritten} table{?s}."
    )
    return(con)
  }

  cli::cli_alert_success(
    "Created DuckDB database with {tablesWritten} table{?s} at {.path {dbPath}}"
  )
  invisible(dbPath)
}

#' Build a unified identifiers lookup table inside DuckDB
#' @noRd
buildDmdIdentifiersTable <- function(con) {
  existing <- DBI::dbListTables(con)
  parts <- character(0L)

  if ("gtin" %in% existing) {
    parts <- c(parts, paste(
      "SELECT gtin AS identifier, 'gtin' AS identifier_type,",
      "appid AS dmd_id, 'AMPP' AS dmd_level, start_dt, end_dt",
      "FROM gtin WHERE gtin IS NOT NULL AND gtin <> ''"
    ))
  }
  if ("amp_info" %in% existing) {
    parts <- c(parts, paste(
      "SELECT prod_order_no AS identifier, 'prod_order_no' AS identifier_type,",
      "apid AS dmd_id, 'AMP' AS dmd_level, NULL::VARCHAR AS start_dt, NULL::VARCHAR AS end_dt",
      "FROM amp_info WHERE prod_order_no IS NOT NULL AND prod_order_no <> ''"
    ))
  }
  if ("ampp_pack_info" %in% existing) {
    parts <- c(parts, paste(
      "SELECT pack_order_no AS identifier, 'pack_order_no' AS identifier_type,",
      "appid AS dmd_id, 'AMPP' AS dmd_level, NULL::VARCHAR AS start_dt, NULL::VARCHAR AS end_dt",
      "FROM ampp_pack_info WHERE pack_order_no IS NOT NULL AND pack_order_no <> ''"
    ))
  }
  if ("vmp" %in% existing) {
    parts <- c(parts, paste(
      "SELECT vpidprev AS identifier, 'vpidprev' AS identifier_type,",
      "vpid AS dmd_id, 'VMP' AS dmd_level, NULL::VARCHAR AS start_dt, NULL::VARCHAR AS end_dt",
      "FROM vmp WHERE vpidprev IS NOT NULL AND vpidprev <> ''"
    ))
  }
  if ("vtm" %in% existing) {
    parts <- c(parts, paste(
      "SELECT vtmidprev AS identifier, 'vtmidprev' AS identifier_type,",
      "vtmid AS dmd_id, 'VTM' AS dmd_level, NULL::VARCHAR AS start_dt, NULL::VARCHAR AS end_dt",
      "FROM vtm WHERE vtmidprev IS NOT NULL AND vtmidprev <> ''"
    ))
  }
  if ("ingredient" %in% existing) {
    parts <- c(parts, paste(
      "SELECT isidprev AS identifier, 'isidprev' AS identifier_type,",
      "isid AS dmd_id, 'ING' AS dmd_level, NULL::VARCHAR AS start_dt, NULL::VARCHAR AS end_dt",
      "FROM ingredient WHERE isidprev IS NOT NULL AND isidprev <> ''"
    ))
  }

  if (length(parts) == 0L) {
    DBI::dbExecute(
      con,
      paste(
        "CREATE OR REPLACE TABLE identifiers (",
        "identifier VARCHAR, identifier_type VARCHAR, dmd_id VARCHAR,",
        "dmd_level VARCHAR, start_dt VARCHAR, end_dt VARCHAR);"
      )
    )
    return(invisible(NULL))
  }

  sql <- paste(
    "CREATE OR REPLACE TABLE identifiers AS",
    paste(parts, collapse = " UNION ALL "),
    ";"
  )
  DBI::dbExecute(con, sql)
  invisible(NULL)
}

#' Safely extract a child or relative XPath tag's text across an XML node-set
#' @noRd
extractXmlTag <- function(nodes, tag) {
  if (length(nodes) == 0L) {
    return(character(0L))
  }
  xpath <- if (grepl("^[./]", tag)) tag else paste0("./", tag)
  xml2::xml_text(xml2::xml_find_first(nodes, xpath))
}

#' Core NHS dm+d XML schema mapping
#' @noRd
dmdSchema <- function() {
  list(
    vtm = list(
      prefix = "f_vtm2", xpath = ".//VTM",
      fields = c(vtmid = "VTMID", name = "NM", invalid = "INVALID", vtmidprev = "VTMIDPREV")
    ),
    vmp = list(
      prefix = "f_vmp2", xpath = ".//VMPS/VMP",
      fields = c(
        vpid = "VPID", vtmid = "VTMID", name = "NM", abbrev_name = "ABBREVNM",
        invalid = "INVALID", vpidprev = "VPIDPREV", non_avail = "NON_AVAILCD",
        df_ind = "DF_INDCD", udfs = "UDFS", udfs_uom = "UDFS_UOMCD",
        unit_dose_uom = "UNIT_DOSE_UOMCD"
      )
    ),
    vmp_ingredients = list(
      prefix = "f_vmp2", xpath = ".//VIRTUAL_PRODUCT_INGREDIENT/VPI",
      fields = c(
        vpid = "VPID", isid = "ISID", basis_strnt = "BASIS_STRNTCD",
        strnt_nmrtr_val = "STRNT_NMRTR_VAL", strnt_nmrtr_uom = "STRNT_NMRTR_UOMCD",
        strnt_dnmtr_val = "STRNT_DNMTR_VAL", strnt_dnmtr_uom = "STRNT_DNMTR_UOMCD"
      )
    ),
    vmp_form = list(
      prefix = "f_vmp2", xpath = ".//DRUG_FORM/DFORM",
      fields = c(vpid = "VPID", formcd = "FORMCD")
    ),
    vmp_route = list(
      prefix = "f_vmp2", xpath = ".//DRUG_ROUTE/DROUTE",
      fields = c(vpid = "VPID", routecd = "ROUTECD")
    ),
    vmpp = list(
      prefix = "f_vmpp2", xpath = ".//VMPPS/VMPP",
      fields = c(
        vppid = "VPPID", vpid = "VPID", name = "NM", invalid = "INVALID",
        qtyval = "QTYVAL", qty_uomcd = "QTY_UOMCD", combpackcd = "COMBPACKCD"
      )
    ),
    amp = list(
      prefix = "f_amp2", xpath = ".//AMPS/AMP",
      fields = c(
        apid = "APID", vpid = "VPID", name = "NM", abbrev_name = "ABBREVNM",
        desc = "DESC", suppcd = "SUPPCD", lic_authcd = "LIC_AUTHCD",
        avail_restrictcd = "AVAIL_RESTRICTCD", invalid = "INVALID"
      )
    ),
    amp_info = list(
      prefix = "f_amp2", xpath = ".//AP_INFO",
      fields = c(
        apid = "APID", sz_weight = "SZ_WEIGHT", colourcd = "COLOURCD",
        prod_order_no = "PROD_ORDER_NO"
      )
    ),
    ampp = list(
      prefix = "f_ampp2", xpath = ".//AMPPS/AMPP",
      fields = c(
        appid = "APPID", vppid = "VPPID", apid = "APID", name = "NM",
        abbrev_name = "ABBREVNM", legal_catcd = "LEGAL_CATCD",
        subp = "SUBP", discd = "DISCD", invalid = "INVALID"
      )
    ),
    ampp_pack_info = list(
      prefix = "f_ampp2", xpath = ".//PACK_INFO",
      fields = c(
        appid = "APPID", reimb_statcd = "REIMB_STATCD",
        reimb_statdt = "REIMB_STATDT", pack_order_no = "PACK_ORDER_NO"
      )
    ),
    ingredient = list(
      prefix = "f_ingredient2", xpath = ".//ING",
      fields = c(isid = "ISID", name = "NM", invalid = "INVALID", isidprev = "ISIDPREV")
    ),
    gtin = list(
      prefix = "f_gtin2", xpath = ".//GTINDATA",
      fields = c(
        appid = "../AMPPID | ../APPID", gtin = "GTIN",
        start_dt = "STARTDT", end_dt = "ENDDT"
      )
    )
  )
}


#' Create single reference to tables in an NHS dm+d database
#'
#' Validates a DBI database connection and returns a named list of lazy
#' [dplyr::tbl()] references for all core NHS dm+d tables (plus `gtin` and
#' `bnf` if present), wrapped in the `"dmd_ref"` S3 class.
#'
#' @param con A valid, open `DBIConnection` object connected to an NHS dm+d
#'   database (such as one created by [buildDmdDb()]).
#'
#' @return An object of class `"dmd_ref"` (inheriting from `"list"`),
#'   containing named `tbl_sql` references: `vtm`, `vmp`, `vmp_ingredients`,
#'   `vmp_form`, `vmp_route`, `vmpp`, `amp`, `amp_info`, `ampp`,
#'   `ampp_pack_info`, `ingredient`, `identifiers`, `lookup`, `dmd_metadata`,
#'   and optionally `gtin` and `bnf`.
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
#'   dbdir = here::here("dmd.duckdb"),
#'   read_only = TRUE
#' )
#' dmd <- dmdFromCon(db)
#' dmd$vmp
#' dmd$amp_info
#' dmd$gtin
#' dmd$identifiers
#' DBI::dbDisconnect(db, shutdown = TRUE)
#' }
dmdFromCon <- function(con) {
  if (!inherits(con, "DBIConnection") || !DBI::dbIsValid(con)) {
    cli::cli_abort("{.arg con} must be a valid, open {.cls DBIConnection} object.")
  }

  core_tables <- c(
    "vtm",
    "vmp",
    "vmp_ingredients",
    "vmp_form",
    "vmp_route",
    "vmpp",
    "amp",
    "amp_info",
    "ampp",
    "ampp_pack_info",
    "ingredient",
    "identifiers",
    "lookup",
    "dmd_metadata"
  )
  optional_tables <- c("gtin", "bnf")

  existing_tables <- DBI::dbListTables(con)
  missing_tables <- setdiff(core_tables, existing_tables)

  if (length(missing_tables) > 0L) {
    cli::cli_abort(c(
      "Database connection is missing expected NHS dm+d table{?s}: {.field {missing_tables}}.",
      "i" = "Did you build the database with {.fn downloadDmd} and {.fn buildDmdDb}?"
    ))
  }

  present_optional <- intersect(optional_tables, existing_tables)
  dmd_tables <- rlang::set_names(c(core_tables, present_optional))

  dmd_ref <- purrr::map(dmd_tables, \(x) dplyr::tbl(src = con, from = x))

  structure(dmd_ref, class = c("dmd_ref", class(dmd_ref)))
}

#' @export
print.dmd_ref <- function(x, ...) {
  meta <- tryCatch(dplyr::collect(x$dmd_metadata), error = function(e) NULL)

  cli::cli_rule("NHS dm+d Reference Object")
  if (!is.null(meta) && nrow(meta) > 0L) {
    cli::cli_bullets(c(
      "*" = "Release ID: {.val {meta$release_id[[1L]]}} ({.file {meta$source_path[[1L]]}})",
      "*" = "Built at: {.val {meta$built_at[[1L]]}}"
    ))
  }
  cli::cli_bullets(c(
    "*" = "Tables ({length(x)}): {.field {names(x)}}"
  ))
  invisible(x)
}
