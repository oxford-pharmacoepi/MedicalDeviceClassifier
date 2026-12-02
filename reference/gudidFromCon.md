# Create single reference to tables in an AccessGUDID databse

Validates a DBI database connection and returns a named list of lazy
[`dplyr::tbl()`](https://dplyr.tidyverse.org/reference/tbl.html)
references for all nine standard AccessGUDID tables, wrapped in the
`"gudid_ref"` S3 class.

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
nine named `tbl_sql` references: `contacts`, `device`, `deviceSizes`,
`environmentalConditions`, `gmdnTerms`, `identifiers`,
`premarketSubmissions`, `productCodes`, and `sterilizationMethodTypes`.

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
} # }
```
