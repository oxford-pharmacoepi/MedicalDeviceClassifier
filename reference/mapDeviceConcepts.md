# Map free-text medical device names to standard OMOP concept IDs

Queries a ragnar vector store of standard OMOP Device concepts to map
each `device_name` in `data` to a single standard OMOP `concept_id`.

- Any device name with a top retrieval hit within `maxCosineDistance`
  and separated from the second-best unique concept by at least
  `minCosineMargin` is mapped automatically.

- For all remaining device names without an automatic match:

  - When `chat` is `NULL`, they are mapped to `0L`.

  - When an ellmer `Chat` object is supplied and `expandQueries` is
    `TRUE`, the LLM first translates brand names or abbreviations into a
    generic clinical device description (flagging non-devices directly
    as `0L`), retrieves candidates using vector similarity search (plus
    top BM25 lexical hits) on that description—replacing noisy Pass 1
    raw-term candidates—and selects the best branch `concept_id` (or
    `0L`) in Hop 1.

  - When `cdm` is also supplied and Hop 1 selects a non-zero concept
    that has standard OMOP Device descendants (1-2 hierarchy levels
    below), a coarse-to-fine Hop 2 zoom call lets the LLM either keep
    the Hop 1 parent or refine to the single most accurate descendant.

## Usage

``` r
mapDeviceConcepts(
  data,
  store,
  chat = NULL,
  cdm = NULL,
  maxCosineDistance = 0.1,
  minCosineMargin = 0.03,
  topK = 10L,
  maxDescendants = 15L,
  expandQueries = TRUE,
  maxRetries = 3L
)
```

## Arguments

- data:

  A `data.frame` or `tibble` containing a `device_name` column which
  will be used to map devices.

- store:

  A `RagnarStore` object created by
  [`buildDeviceConceptStore()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/buildDeviceConceptStore.md)
  or opened via
  [`ragnar::ragnar_store_connect()`](https://ragnar.tidyverse.org/reference/ragnar_store_create.html).

- chat:

  Optional ellmer `Chat` object (such as from
  `ellmer::chat_openai(model = "gpt-4o-mini")` or
  `ellmer::chat_ollama(model = "qwen2.5:7b", api_args = list(temperature = 0))`)
  used to review any device names not automatically matched within
  `maxCosineDistance`. Defaults to `NULL` (retrieval-only).

- cdm:

  Optional OMOP CDM reference (e.g. a `cdm_reference` object or named
  list containing `concept` and `concept_ancestor` tables). When
  supplied, enables coarse-to-fine Hop 2 hierarchical zoom into up to
  `maxDescendants` standard Device descendants of the Hop 1 selection.
  Defaults to `NULL`.

- maxCosineDistance:

  Numeric. Maximum `cosine_distance` required for an automatic match
  (lower is stricter). Defaults to `0.10`.

- minCosineMargin:

  Numeric. Minimum `cosine_distance` gap required between the top unique
  candidate and the runner-up for an automatic match. Close ties are
  routed to the LLM. Defaults to `0.03`.

- topK:

  Integer. Maximum number of unique candidate concepts to retrieve per
  search pass (raw term and, if enabled, expanded description) for LLM
  review. Defaults to `10L`.

- maxDescendants:

  Integer. Maximum number of relevance-ranked standard OMOP Device
  descendant concepts (1-2 hierarchy levels below the Hop 1 selection)
  to evaluate during Hop 2 hierarchical zoom when `cdm` is provided. Set
  to `0L` to disable hierarchical zoom. Defaults to `15L`.

- expandQueries:

  Logical. If `TRUE` (default) and `chat` is provided, uses `chat` to
  generate a generic clinical description for unmatched terms and runs a
  second retrieval pass before final selection.

- maxRetries:

  Integer. Maximum number of LLM attempts per step before falling back.
  Defaults to `3L`.

## Value

A `tibble` with the original rows and columns of `data`, plus:

- `concept_id`: Integer standard OMOP `concept_id` (`0L` if unmapped or
  no confident match is found).

## Examples

``` r
if (FALSE) { # \dontrun{
library(dplyr)
library(ellmer)

devices <- tibble(
  device_id = 1:3,
  device_name = c(
    "Medtronic Micra AV",
    "drug-eluting coronary stent",
    "Diprobase cream"
  )
)

local_chat <- chat_ollama(
  model = "qwen2.5:7b",
  api_args = list(temperature = 0)
)

res <- mapDeviceConcepts(
  data = devices,
  store = store,
  chat = local_chat,
  cdm = cdm,
  maxCosineDistance = 0.10,
  maxDescendants = 15L,
  expandQueries = TRUE
)
} # }
```
