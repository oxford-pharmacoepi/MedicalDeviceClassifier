# Look up GMDN terms from a local AccessGUDID database

Queries Global Medical Device Nomenclature (GMDN) terms for one or more
UDI or DI strings completely offline using a local AccessGUDID DuckDB
database.

## Usage

``` r
lookupGudidGmdn(ids, gudid)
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
input order and duplicates, containing: `udi`, `gmdn_code`, `gmdn_name`,
`gmdn_definition`, `gmdn_status`, and `implantable`. Devices with no
recorded GMDN terms return a single row with `NA` GMDN fields.

## Examples

``` r
if (FALSE) { # \dontrun{
lookupGudidGmdn("(01)00884521062852", gudid = gudid)
} # }
```
