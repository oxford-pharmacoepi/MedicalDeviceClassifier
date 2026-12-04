# Download the latest NHS dm+d release (and optional dm+d bonus mappings)

Downloads the latest NHSBSA dm+d XML `.zip` release from NHS TRUD (Item
24), extracts its `.xml` files (including any nested GTIN archives such
as `*-GTIN.zip`) into a folder ready for
[`buildDmdDb()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/buildDmdDb.md),
and optionally downloads the dm+d bonus file (Item 25) containing BNF,
ATC, and DDD mappings.

## Usage

``` r
downloadDmd(
  destDir,
  url = NULL,
  apiKey = Sys.getenv("TRUD_API_KEY"),
  includeBonus = TRUE,
  overwrite = FALSE
)
```

## Arguments

- destDir:

  A single string specifying the directory where the `.zip` archive and
  extracted folder will be saved. Created recursively if it does not
  exist.

- url:

  Optional single string specifying a direct URL to an NHS dm+d `.zip`
  archive. If `NULL` (default), automatically resolves the latest
  release via the NHS TRUD API.

- apiKey:

  A single non-empty string containing your NHS TRUD API key. Defaults
  to `Sys.getenv("TRUD_API_KEY")`. Required when `url` is `NULL` or
  `includeBonus = TRUE`.

- includeBonus:

  A single logical value. If `TRUE` (default), also downloads the NHS
  dm+d bonus file (TRUD Item 25) and extracts its BNF, ATC, and DDD
  mapping XML into the same output directory.

- overwrite:

  A single logical value. If `FALSE` (default), aborts if the target
  `.zip` file or extraction directory already exists. If `TRUE`,
  replaces existing files.

## Value

Invisibly returns the path to the extracted directory containing the
`.xml` files.

## Examples

``` r
if (FALSE) { # \dontrun{
Sys.setenv(TRUD_API_KEY = "your-trud-api-key")

# Download, extract, and build a DuckDB database in one pipeline
downloadDmd(destDir = here::here("data")) |>
  buildDmdDb(dbPath = here::here("dmd.duckdb"))
} # }
```
