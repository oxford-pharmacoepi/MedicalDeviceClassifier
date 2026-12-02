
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



