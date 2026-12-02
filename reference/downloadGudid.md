# Download the latest AccessGUDID release

Downloads the latest full AccessGUDID `.zip` release from the and
extracts its `.txt` files into a folder ready for
[`buildGudidDb()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/buildGudidDb.md).

## Usage

``` r
downloadGudid(destDir, url = NULL, overwrite = FALSE)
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
# Download, extract, and build a DuckDB database in one pipeline
downloadGudid(destDir = here::here("data")) |>
  buildGudidDb(dbPath = here::here("gudid.duckdb"))
} # }
```
