# Look up SNOMED CT mappings from AccessGUDID

Queries the NLM AccessGUDID v3 SNOMED endpoint directly for one or more
UDI or DI strings. Does not require a local AccessGUDID database.

## Usage

``` r
lookupGudidSnomed(ids, apiKey = Sys.getenv("UMLS_API_KEY"))
```

## Arguments

- ids:

  A character vector of UDI or Device Identifier (DI) strings.

- apiKey:

  UMLS API key required by the NLM SNOMED endpoint. Defaults to
  `UMLS_API_KEY`.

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
lookupGudidSnomed(c("(01)00884521062852", "00884521062852"))
} # }
```
