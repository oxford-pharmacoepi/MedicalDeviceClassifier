# Evaluate a medical device classifier on a labelled benchmark

Uses the vitals package to evaluate
[`classifyMedicalDevices()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/classifyMedicalDevices.md)
using an ellmer `Chat` model, a decisions decider object, or both in
combination against a labelled benchmark dataset.

Runs
[`classifyMedicalDevices()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/classifyMedicalDevices.md)
once and produces a separate vitals `Task` and accuracy score (`"C"` =
Correct, `"I"` = Incorrect) for each `expected_*` benchmark column
present in `data`:

- `is_medical_device`: Scored across all rows in `data` (when
  `expected_is_medical_device` is present).

- `device_class`, `fda_medical_speciality`, `mhra_medical_speciality`,
  `ema_medical_speciality`, `emdn_category`, `is_implantable`,
  `is_active`, `is_software`: Scored across true medical devices
  (`expected_is_medical_device == "yes"`) when
  `expected_is_medical_device` is present, or across all rows with
  non-`NA` expected values otherwise.

## Usage

``` r
evaluateDeviceClassifier(
  chat = NULL,
  data,
  decider = NULL,
  deciderThreshold = list(is_medical_device = 0.9, device_class = 0.9, attributes = 0.9,
    taxonomies = 0.9),
  batchSize = 1L,
  maxRetries = 3L
)
```

## Arguments

- chat:

  Optional ellmer `Chat` object to evaluate. When `NULL` (default),
  `decider` must be supplied and only the decision model is evaluated.

- data:

  A labelled benchmark `data.frame` or `tibble` containing `device_name`
  and one or more of: `expected_is_medical_device`,
  `expected_device_class`, `expected_fda_medical_speciality`,
  `expected_mhra_medical_speciality`, `expected_ema_medical_speciality`,
  `expected_emdn_category`, `expected_is_implantable`,
  `expected_is_active`, `expected_is_software`.

- decider:

  Optional decisions decider object passed to
  [`classifyMedicalDevices()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/classifyMedicalDevices.md).

- deciderThreshold:

  Named list of confidence thresholds passed to
  [`classifyMedicalDevices()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/classifyMedicalDevices.md).
  Ignored when `chat` is `NULL`.

- batchSize:

  Integer passed to
  [`classifyMedicalDevices()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/classifyMedicalDevices.md).
  Ignored when `chat` is `NULL`.

- maxRetries:

  Integer passed to
  [`classifyMedicalDevices()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/classifyMedicalDevices.md).
  Ignored when `chat` is `NULL`.

## Value

A list (invisibly) with three elements:

- `summary`: A `tibble` with `column`, `n_evaluated`, `n_correct`, and
  `accuracy` (percentage) for each evaluated column.

- `tasks`: A named list of evaluated vitals `Task` objects for the
  evaluated columns. Use
  [`vitals::vitals_bind()`](https://vitals.tidyverse.org/reference/vitals_bind.html)
  to combine them or `res$tasks$fda_medical_speciality$view()` to
  inspect a specific column.

- `results`: A `tibble` combining `data` with the model's predictions
  and a logical `any_incorrect` flag (`TRUE` if any evaluated column for
  that row did not match the expected value).

## Examples

``` r
if (FALSE) { # \dontrun{
library(ellmer)
library(vitals)

# LLM only
chat <- chat_google_gemini(model = "gemini-2.5-flash")
eval_res <- evaluateDeviceClassifier(chat, benchmark_data, batchSize = 20L)

# Decision model only
decider <- decisions::decider_typesafe()
eval_decider <- evaluateDeviceClassifier(data = benchmark_data, decider = decider)

# Hybrid (decider fronted, LLM fallback)
eval_hybrid <- evaluateDeviceClassifier(chat, benchmark_data, decider = decider)

eval_res$summary
dplyr::filter(eval_res$results, any_incorrect)
} # }
```
