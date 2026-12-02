# Look up the highest FDA device class from openFDA

Extracts Device Identifiers (DIs) from one or more UDI or DI strings and
batch-queries the openFDA UDI endpoint (`device/udi.json`) to return the
highest associated FDA device class (`"3"` \> `"2"` \> `"1"`).

## Usage

``` r
lookupFdaClass(ids, openfdaApiKey = Sys.getenv("OPENFDA_API_KEY"))
```

## Arguments

- ids:

  A character vector of UDI or Device Identifier (DI) strings.

- openfdaApiKey:

  Optional openFDA API key. Defaults to `OPENFDA_API_KEY`.

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
with **one row per element in `ids`**, preserving input order and
duplicates, containing only two columns: `udi` and `fda_class`.

## Examples

``` r
if (FALSE) { # \dontrun{
lookupFdaClass(c("(01)00884521062852", "00884521062852"))
} # }
```
