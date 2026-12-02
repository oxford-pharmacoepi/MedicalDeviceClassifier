# Download the latest AccessGUDID release, SNOMED CT mappings, and FDA device classifications

Downloads the latest full AccessGUDID `.zip` release from NLM, extracts
its `.txt` files into a folder ready for
[`buildGudidDb()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/buildGudidDb.md),
and downloads both UDI-to-SNOMED CT mappings (`snomedMappings.txt`) and
FDA CDRH device classifications (`deviceClassification.txt`).

## Usage

``` r
downloadGudid(
  destDir,
  url = NULL,
  apiKey = Sys.getenv("UMLS_API_KEY"),
  overwrite = FALSE
)
```

## Arguments

- destDir:

  A single string specifying the directory where the `.zip` archive and
  extracted folder will be saved. Created recursively if it does not
  exist.

- url:

  Optional single string specifying a direct URL to an AccessGUDID
  delimited `.zip` archive. If `NULL` (default), automatically resolves
  the latest full release from the AccessGUDID delimited downloads page.

- apiKey:

  A single non-empty string containing your UMLS Terminology Services
  (UTS) API key to download UDI-to-SNOMED CT mappings. Defaults to
  `Sys.getenv("UMLS_API_KEY")`. Aborts if missing or empty.

- overwrite:

  A single logical value. If `FALSE` (default), aborts if the target
  `.zip` file or extraction directory already exists. If `TRUE`,
  replaces existing files.

## Value

Invisibly returns the path to the extracted directory containing the
`.txt` files.

## Examples

``` r
if (FALSE) { # \dontrun{
Sys.setenv(UMLS_API_KEY = "your-umls-api-key")

# Download, extract, and build a DuckDB database in one pipeline
downloadGudid(destDir = here::here("data")) |>
  buildGudidDb(dbPath = here::here("gudid.duckdb"))
} # }
```
