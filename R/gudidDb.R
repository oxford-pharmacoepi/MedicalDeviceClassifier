#' Download the latest AccessGUDID release
#'
#' Downloads the latest full AccessGUDID `.zip` release from the and extracts
#' its `.txt` files into a folder ready for [buildGudidDb()].
#'
#' @param destDir A single string specifying the directory where the `.zip`
#'   archive and extracted folder will be saved. Created recursively if it does
#'   not exist.
#' @param url Optional single string specifying a direct URL to an AccessGUDID
#'   delimited `.zip` archive. If `NULL` (default), automatically resolves the
#'   latest full release from the AccessGUDID delimited downloads page.
#' @param overwrite A single logical value. If `FALSE` (default), aborts if
#'   the target `.zip` file or extraction directory already exists. If `TRUE`,
#'   replaces existing files.
#'
#' @return Invisibly returns the path to the extracted directory containing
#'   the `.txt` files.
#'
#' @importFrom curl curl_download
#' @importFrom xml2 read_html xml_find_all xml_attr url_absolute
#' @importFrom tools file_path_sans_ext
#' @importFrom utils unzip
#' @importFrom cli cli_abort cli_inform cli_alert_success
#' @export
#'
#' @examples
#' \dontrun{
#' # Download, extract, and build a DuckDB database in one pipeline
#' downloadGudid(destDir = here::here("data")) |>
#'   buildGudidDb(dbPath = here::here("gudid.duckdb"))
#' }
downloadGudid <- function(destDir,
                          url = NULL,
                          overwrite = FALSE) {

  if (!is.character(destDir) || length(destDir) != 1L || is.na(destDir) || !nzchar(destDir)) {
    cli::cli_abort("{.arg destDir} must be a single non-empty directory path string.")
  }
  if (!is.null(url) &&
      (!is.character(url) || length(url) != 1L || is.na(url) || !nzchar(url))) {
    cli::cli_abort("{.arg url} must be {.val NULL} or a single non-empty URL string.")
  }
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
    cli::cli_abort("{.arg overwrite} must be {.val TRUE} or {.val FALSE}.")
  }

  if (is.null(url)) {
    url <- resolveLatestGudidUrl()
  }

  if (!dir.exists(destDir)) {
    dir.create(destDir, recursive = TRUE)
  }

  zipName <- basename(sub("\\?.*$", "", url))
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

  cli::cli_inform("Downloading {.file {zipName}} from AccessGUDID...")
  downloadOk <- FALSE
  on.exit(
    if (!downloadOk && file.exists(zipPath)) file.remove(zipPath),
    add = TRUE
  )

  curl::curl_download(url = url, destfile = zipPath, quiet = FALSE)
  downloadOk <- TRUE

  # Inspect archive layout so the returned path always directly contains .txt files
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

  cli::cli_alert_success("Extracted AccessGUDID release to {.path {outDir}}")
  invisible(outDir)
}

#' Resolve the latest AccessGUDID delimited full release URL
#' @noRd
resolveLatestGudidUrl <- function(
    pageUrl = "https://accessgudid.nlm.nih.gov/download/delimited") {

  cli::cli_inform("Checking {.url {pageUrl}} for the latest release...")
  doc <- tryCatch(
    xml2::read_html(pageUrl),
    error = function(e) {
      cli::cli_abort(
        c(
          "Failed to fetch AccessGUDID delimited downloads page.",
          "i" = "Pass a direct archive link via {.arg url} if the portal is unreachable."
        ),
        parent = e
      )
    }
  )

  hrefs <- xml2::xml_attr(xml2::xml_find_all(doc, "//a[@href]"), "href")
  pattern <- "AccessGUDID_Delimited_Full_Release_([0-9]{8})\\.zip$"
  matches <- grep(pattern, hrefs, value = TRUE)

  if (length(matches) == 0L) {
    cli::cli_abort(c(
      "Could not find a delimited release {.file .zip} link on {.url {pageUrl}}.",
      "i" = "NLM may have changed the page layout. Supply a direct link via {.arg url}."
    ))
  }

  dates <- sub(paste0(".*", pattern), "\\1", matches)
  latestHref <- matches[which.max(as.integer(dates))]

  xml2::url_absolute(latestHref, base = pageUrl)
}


#' Create a DuckDB database from AccessGUDID text files
#'
#' Reads all `.txt` files from a AccessGUDID release and writes each file as a
#' table into a DuckDB database.
#'
#' @param path A single string specifying the path to the folder containing
#'   the AccessGUDID `.txt` files.
#' @param dbPath A single string specifying the output DuckDB file path
#'   (e.g., `here::here("gudid.duckdb")`), or `NULL` to create a
#'   temporary in-memory DuckDB database.
#' @param overwrite A single logical value. If `FALSE`, aborts if the target
#'   DuckDB file already exists. If `TRUE`, deletes the existing
#'   database file before rebuilding. Ignored when `dbPath` is `NULL`.
#'
#' @return If `dbPath` is `NULL`, an open `DBIConnection` to the in-memory
#'   DuckDB database (disconnect with `DBI::dbDisconnect(con, shutdown = TRUE)`
#'   when finished). If `dbPath` is provided, returns `dbPath` invisibly after
#'   writing and closing the database on disk.
#'
#' @importFrom DBI dbConnect dbDisconnect dbQuoteIdentifier dbQuoteString dbExecute
#' @importFrom duckdb duckdb
#' @importFrom purrr walk
#' @importFrom tools file_path_sans_ext
#' @importFrom cli cli_abort cli_inform cli_alert_success
#' @export
#'
#' @examples
#' \dontrun{
#' # In-memory database (default)
#' con <- buildGudidDb(
#'   path = here::here("AccessGUDID_Delimited_Full_Release_20260202")
#' )
#' DBI::dbListTables(con)
#' DBI::dbDisconnect(con, shutdown = TRUE)
#'
#' # Persistent database on disk
#' buildGudidDb(
#'   path = here::here("AccessGUDID_Delimited_Full_Release_20260202"),
#'   dbPath = here::here("gudid.duckdb")
#' )
#' }
buildGudidDb <- function(path,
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

  files <- list.files(path, pattern = "\\.txt$", full.names = TRUE)
  if (length(files) == 0L) {
    cli::cli_abort("No {.file .txt} files found in {.path {path}}.")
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

  purrr::walk(files, \(filePath) {
    tableName <- tools::file_path_sans_ext(basename(filePath))
    cleanPath <- normalizePath(filePath, winslash = "/", mustWork = TRUE)

    query <- sprintf(
      "CREATE OR REPLACE TABLE %s AS SELECT * FROM read_csv(%s, delim = '|', header = true, quote = '', all_varchar = true);",
      DBI::dbQuoteIdentifier(con, tableName),
      DBI::dbQuoteString(con, cleanPath)
    )

    cli::cli_inform("Importing table: {.field {tableName}}")
    DBI::dbExecute(con, query)
  })

  if (isMemory) {
    cleanup <- FALSE
    cli::cli_alert_success(
      "Created in-memory DuckDB database with {length(files)} table{?s}."
    )
    return(con)
  }

  cli::cli_alert_success(
    "Created DuckDB database with {length(files)} table{?s} at {.path {dbPath}}"
  )

  invisible(dbPath)
}

#' Create single reference to tables in an AccessGUDID databse
#'
#' Validates a DBI database connection and returns a named list of lazy
#' [dplyr::tbl()] references for all nine standard AccessGUDID tables,
#' wrapped in the `"gudid_ref"` S3 class.
#'
#' @param con A valid, open `DBIConnection` object connected to an AccessGUDID
#'   database (such as one created by [buildGudidDb()]).
#'
#' @return An object of class `"gudid_ref"` (inheriting from `"list"`),
#'   containing nine named `tbl_sql` references: `contacts`, `device`,
#'   `deviceSizes`, `environmentalConditions`, `gmdnTerms`, `identifiers`,
#'   `premarketSubmissions`, `productCodes`, and `sterilizationMethodTypes`.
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
#'   dbdir = here::here("gudid.duckdb"),
#'   read_only = TRUE
#' )
#' gudid <- gudidFromCon(db)
#' gudid$device
#' }
gudidFromCon <- function(con) {
  if (!inherits(con, "DBIConnection") || !DBI::dbIsValid(con)) {
    cli::cli_abort("{.arg con} must be a valid, open {.cls DBIConnection} object.")
  }

  gudid_tables <- rlang::set_names(c(
    "contacts",
    "device",
    "deviceSizes",
    "environmentalConditions",
    "gmdnTerms",
    "identifiers",
    "premarketSubmissions",
    "productCodes",
    "sterilizationMethodTypes"
  ))

  existing_tables <- DBI::dbListTables(con)
  missing_tables <- setdiff(gudid_tables, existing_tables)

  if (length(missing_tables) > 0L) {
    cli::cli_abort(c(
      "Database connection is missing expected AccessGUDID table{?s}: {.field {missing_tables}}.",
      "i" = "Did you build the database with {.fn buildGudidDb}?"
    ))
  }

  gudid_ref <- purrr::map(gudid_tables, \(x) dplyr::tbl(src = con, from = x))

  structure(gudid_ref, class = c("gudid_ref", class(gudid_ref)))
}



