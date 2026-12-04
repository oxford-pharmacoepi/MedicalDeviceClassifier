# Create single reference to tables in an NHS dm+d database

Validates a DBI database connection and returns a named list of lazy
[`dplyr::tbl()`](https://dplyr.tidyverse.org/reference/tbl.html)
references for all core NHS dm+d tables (plus `gtin` and `bnf` if
present), wrapped in the `"dmd_ref"` S3 class.

## Usage

``` r
dmdFromCon(con)
```

## Arguments

- con:

  A valid, open `DBIConnection` object connected to an NHS dm+d database
  (such as one created by
  [`buildDmdDb()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/buildDmdDb.md)).

## Value

An object of class `"dmd_ref"` (inheriting from `"list"`), containing
named `tbl_sql` references: `vtm`, `vmp`, `vmp_ingredients`, `vmp_form`,
`vmp_route`, `vmpp`, `amp`, `amp_info`, `ampp`, `ampp_pack_info`,
`ingredient`, `identifiers`, `lookup`, `dmd_metadata`, and optionally
`gtin` and `bnf`.

## Examples

``` r
if (FALSE) { # \dontrun{
db <- DBI::dbConnect(
  duckdb::duckdb(),
  dbdir = here::here("dmd.duckdb"),
  read_only = TRUE
)
dmd <- dmdFromCon(db)
dmd$vmp
dmd$amp_info
dmd$gtin
dmd$identifiers
DBI::dbDisconnect(db, shutdown = TRUE)
} # }
```
