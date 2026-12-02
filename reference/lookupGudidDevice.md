# Look up device metadata from a local AccessGUDID database

Queries a local AccessGUDID DuckDB database completely offline for one
or more UDI or DI strings.

## Usage

``` r
lookupGudidDevice(ids, gudid)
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
with **one row per element in `ids`**, preserving input order and
duplicates, containing: `query_id`, `detected_type`, `status`,
`primary_di`, `brand_name`, `manufacturer_name`, `version_model`,
`catalog_number`, `device_description`, and `product_codes`
(list-column).

## Examples

``` r
if (FALSE) { # \dontrun{
lookupGudidDevice(c("(01)00884521062852", "00884521062852"), gudid = gudid)
} # }
```
