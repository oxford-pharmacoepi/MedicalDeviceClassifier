# Look up SNOMED CT mappings from a local AccessGUDID database

Queries SNOMED CT mappings completely offline for one or more UDI or DI
strings using a local AccessGUDID DuckDB database.

## Usage

``` r
lookupGudidSnomed(ids, gudid)
```

## Arguments

- ids:

  A character vector of UDI or Device Identifier (DI) strings.

- gudid:

  A `"gudid_ref"` object created by
  [`gudidFromCon()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/gudidFromCon.md).

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with **potentially multiple rows per element in `ids`**, preserving
input order and duplicates, containing: `udi`, `snomed_id`, and
`snomed_name`. Inputs with no mapping or invalid format return a single
row with `NA` SNOMED fields.

## Examples

``` r
if (FALSE) { # \dontrun{
lookupGudidSnomed(c("(01)00884521062852", "00884521062852"), gudid = gudid)
} # }
```
