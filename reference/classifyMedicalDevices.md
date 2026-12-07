# Classify medical devices

Uses an ellmer `Chat` object (e.g.,
[`ellmer::chat_google_gemini()`](https://ellmer.tidyverse.org/reference/chat_google_gemini.html)
or
[`ellmer::chat_ollama()`](https://ellmer.tidyverse.org/reference/chat_ollama.html)),
a decisions decider object, or both in combination to classify device
data on the following:

- **Is a device:** Flags whether each item is truly a medical device
  (`"yes"` or `"no"`), excluding non-device products such as creams,
  pharmaceuticals, integral drug-device medicines, and nutritional
  feeds.

- **Class:** Assigns medical devices to an EU/UK MDR risk class
  (`Class I`, `Class IIa`, `Class IIb`, `Class III`) or EU/UK IVDR risk
  class (`IVD (Class A)`, `IVD (Class B)`, `IVD (Class C)`,
  `IVD (Class D)`).

- **FDA medical speciality:** Assigns true medical devices to an FDA
  clinical speciality (18 clinical specialities plus `Other`).

- **MHRA medical speciality:** Assigns true medical devices to an MHRA
  speciality (10 clinical specialities plus `Other`).

- **EMA medical speciality:** Assigns true medical devices to an EMA
  Medical Device Expert Panel (12 thematic panels plus `Other`).

- **EMDN category:** Assigns true medical devices to a top-level
  European Medical Device Nomenclature (EMDN) category (23 lettered
  categories, A-Z including Annex XVI Category X, plus `Other`).

- **Implantable:** Flags whether medical devices are implantable
  (`"yes"` or `"no"`).

- **Active status:** Flags whether medical devices are active/powered
  (`"yes"` or `"no"`).

- **Software status:** Flags whether medical devices are standalone
  Software as a Medical Device / SaMD (`"yes"` or `"no"`).

## Usage

``` r
classifyMedicalDevices(
  chat = NULL,
  data,
  decider = NULL,
  deciderThreshold = list(is_medical_device = 0.9, device_class = 0.9, attributes = 0.9,
    taxonomies = 0.9),
  maxRetries = 3L,
  batchSize = 15L
)
```

## Arguments

- chat:

  Optional ellmer `Chat` object (such as from
  `ellmer::chat_openai(model = "gpt-4o-mini")` or
  `ellmer::chat_ollama(model = "qwen2.5:7b", api_args = list(temperature = 0))`).
  When `NULL` (default), `decider` must be supplied and classification
  is performed using the decision model only.

- data:

  A `data.frame` or `tibble` containing a `device_name` column which
  will be used to classify devices.

- decider:

  Optional decisions decider object (e.g.,
  [`decisions::decider_typesafe()`](https://fmegahed.github.io/decisions/reference/decider_typesafe.html)
  or
  [`decisions::decider_systemone()`](https://fmegahed.github.io/decisions/reference/decider_systemone.html)).
  When supplied alongside `chat`, `decider` runs first and only
  uncertain, errored, or logically inconsistent items are sent to
  `chat`. When `chat` is `NULL`, `decider` is used alone to classify all
  items. When `decider` is `NULL`, all items are classified directly
  with `chat`.

- deciderThreshold:

  A named list of confidence thresholds (each a single numeric value
  between `0` and `1`) required for `decider` predictions to bypass
  `chat`. Must contain the exact four names: `is_medical_device`
  (eligibility gate), `device_class` (MDR/IVDR class), `attributes`
  (`is_implantable`, `is_active`, `is_software`), and `taxonomies`
  (`fda_medical_speciality`, `mhra_medical_speciality`,
  `ema_medical_speciality`, `emdn_category`). Defaults to `0.9` for all
  groups. Ignored when `chat` is `NULL`.

- maxRetries:

  Maximum number of attempts for any concept in the LLM step before
  returning `NA_character_`. Ignored when `chat` is `NULL`.

- batchSize:

  Number of unique device names to classify per LLM request. Ignored
  when `chat` is `NULL`.

## Value

A `tibble` with the original rows and columns of `data`, plus the 9
classification columns.
