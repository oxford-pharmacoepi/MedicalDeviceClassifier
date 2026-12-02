# Look up device metadata from a local AccessGUDID database

Queries a local AccessGUDID database adding device details. If a device
is associated with multiple FDA device classes, the highest is given
(`"3"` \> `"2"` \> `"1"`).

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
duplicates, containing: `ids`, `brand_name`, `manufacturer_name`,
`device_description`, `version_model`, and `is_implantable`.

## Examples

``` r
if (FALSE) { # \dontrun{
lookupGudidDevice(c("(01)00884521062852", "00884521062852"), gudid = gudid)
} # }
```
