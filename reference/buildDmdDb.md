# Create a DuckDB database from NHS dm+d XML files

Parses the NHS dm+d XML files in a release directory (such as one
created by
[`downloadDmd()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/downloadDmd.md))
and writes each table—including `amp_info` (sizes, colours, and product
order numbers), `ampp_pack_info` (pack order numbers), `gtin` (from
`f_gtin2_*.xml` or a nested `*-GTIN.zip` archive), a unified
`identifiers` table, `lookup`, optional `bnf` mappings (if
`f_bnf1_*.xml` is present), and `dmd_metadata`—into a DuckDB database.

## Usage

``` r
buildDmdDb(path, dbPath = NULL, overwrite = TRUE, schema = dmdSchema())
```

## Arguments

- path:

  A single string specifying the path to the folder containing the NHS
  dm+d `.xml` files.

- dbPath:

  A single string specifying the output DuckDB file path (e.g.,
  `here::here("dmd.duckdb")`), or `NULL` to create a temporary in-memory
  DuckDB database.

- overwrite:

  A single logical value. If `FALSE`, aborts if the target DuckDB file
  already exists. If `TRUE` (default), deletes the existing database
  file before rebuilding. Ignored when `dbPath` is `NULL`.

- schema:

  A named list defining the XML-to-table mapping. Defaults to the
  built-in dm+d core schema.

## Value

If `dbPath` is `NULL`, an open `DBIConnection` to the in-memory DuckDB
database (disconnect with `DBI::dbDisconnect(con, shutdown = TRUE)` when
finished). If `dbPath` is provided, returns `dbPath` invisibly after
writing and closing the database on disk.

## Examples

``` r
if (FALSE) { # \dontrun{
# In-memory database (default)
con <- buildDmdDb(path = here::here("data/nhsbsa_dmd_1.0.0_20260101000001"))
DBI::dbListTables(con)
DBI::dbDisconnect(con, shutdown = TRUE)

# Persistent database on disk
buildDmdDb(
  path = here::here("data/nhsbsa_dmd_1.0.0_20260101000001"),
  dbPath = here::here("dmd.duckdb")
)
} # }
```
