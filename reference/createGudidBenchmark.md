# Create a benchmark dataset from an AccessGUDID database

Extracts all eligible devices—or a random subset of size `n`—from a
`"gudid_ref"` connection and maps the complete ground-truth attributes
available in AccessGUDID (`device_name`, `expected_is_medical_device`,
`expected_fda_medical_speciality`, and `expected_is_implantable`) for
use with
[`evaluateDeviceClassifier()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/evaluateDeviceClassifier.md).

## Usage

``` r
createGudidBenchmark(gudid, n = 50, seed = NULL, includeDescription = FALSE)
```

## Arguments

- gudid:

  A `"gudid_ref"` object created by
  [`gudidFromCon()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/gudidFromCon.md).

- n:

  Optional single positive integer specifying the number of devices to
  sample. If `NULL` (default), includes all eligible devices in `gudid`.

- seed:

  Optional single integer seed for reproducible sampling when `n` is
  specified.

- includeDescription:

  Whether to include device description

## Value

A
[`tibble::tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
containing `primary_di`, `device_name`, `expected_is_medical_device`,
`expected_fda_medical_speciality`, and `expected_is_implantable` with no
missing values.

## Details

Only devices with complete values across all output columns are
included. `device_name` is constructed by pasting together non-missing,
non-empty values of `brand_name`, `version_model_number`, and
`device_description` (omitting duplicate substrings).
