# Look up device and product metadata from a local NHS dm+d database

Queries a local NHS dm+d DuckDB database for one or more dm+d SNOMED CT
concept IDs (`vtmid`, `vpid`, `vppid`, `apid`, `appid`), resolving
product names, brand, supplier, and VTM name up the dm+d hierarchy
(`AMPP` -\> `AMP` -\> `VMPP` -\> `VMP` -\> `VTM`).

## Usage

``` r
lookupDmdDevice(ids, dmd)
```

## Arguments

- ids:

  A character (or numeric) vector of dm+d SNOMED CT concept IDs (6 to 18
  digits).

- dmd:

  A `"dmd_ref"` object created by
  [`dmdFromCon()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/dmdFromCon.md).

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with **one row per element in `ids`**, preserving input order and
duplicates, containing: `ids`, `brand_name`, `supplier_name`,
`product_description`, and `vtm_name`.

## Examples

``` r
if (FALSE) { # \dontrun{
lookupDmdDevice(c("322236009", "39720311000001101"), dmd = dmd)
} # }
```
