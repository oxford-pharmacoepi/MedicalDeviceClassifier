# Create a DuckDB database from AccessGUDID text files

Reads all `.txt` files from an AccessGUDID release directory (including
`snomedMappings.txt` and `deviceClassification.txt` created by
[`downloadGudid()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/downloadGudid.md))
and writes each file as a table into a DuckDB database.

## Usage

``` r
buildGudidDb(path, dbPath = NULL, overwrite = TRUE)
```

## Arguments

- path:

  A single string specifying the path to the folder containing the
  AccessGUDID `.txt` files.

- dbPath:

  A single string specifying the output DuckDB file path (e.g.,
  `here::here("gudid.duckdb")`), or `NULL` to create a temporary
  in-memory DuckDB database.

- overwrite:

  A single logical value. If `FALSE`, aborts if the target DuckDB file
  already exists. If `TRUE`, deletes the existing database file before
  rebuilding. Ignored when `dbPath` is `NULL`.

## Value

If `dbPath` is `NULL`, an open `DBIConnection` to the in-memory DuckDB
database (disconnect with `DBI::dbDisconnect(con, shutdown = TRUE)` when
finished). If `dbPath` is provided, returns `dbPath` invisibly after
writing and closing the database on disk.

## Examples

``` r
if (FALSE) { # \dontrun{
# In-memory database (default)
con <- buildGudidDb(
  path = here::here("AccessGUDID_Delimited_Full_Release_20260202")
)
DBI::dbListTables(con)
DBI::dbDisconnect(con, shutdown = TRUE)

# Persistent database on disk
buildGudidDb(
  path = here::here("AccessGUDID_Delimited_Full_Release_20260202"),
  dbPath = here::here("gudid.duckdb")
)
} # }
```
