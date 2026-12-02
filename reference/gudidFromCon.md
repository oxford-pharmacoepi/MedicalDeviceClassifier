# Create single reference to tables in an AccessGUDID database

Validates a DBI database connection and returns a named list of lazy
[`dplyr::tbl()`](https://dplyr.tidyverse.org/reference/tbl.html)
references for all eleven AccessGUDID, SNOMED CT mapping, and FDA device
classification tables, wrapped in the `"gudid_ref"` S3 class.

## Usage

``` r
gudidFromCon(con)
```

## Arguments

- con:

  A valid, open `DBIConnection` object connected to an AccessGUDID
  database (such as one created by
  [`buildGudidDb()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/buildGudidDb.md)).

## Value

An object of class `"gudid_ref"` (inheriting from `"list"`), containing
eleven named `tbl_sql` references: `contacts`, `device`,
`device_classification`, `device_sizes`, `environmental_conditions`,
`gmdn_terms`, `identifiers`, `premarket_submissions`, `product_codes`,
`snomed_mappings`, and `sterilization_method_types`.

## Examples

``` r
if (FALSE) { # \dontrun{
db <- DBI::dbConnect(
  duckdb::duckdb(),
  dbdir = here::here("gudid.duckdb"),
  read_only = TRUE
)
gudid <- gudidFromCon(db)
gudid$device
gudid$snomed_mappings
gudid$device_classification
} # }
```
