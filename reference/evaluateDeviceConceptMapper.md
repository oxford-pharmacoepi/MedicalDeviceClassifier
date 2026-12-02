# Evaluate concept mapping on a labelled medical device benchmark

Uses the vitals package to evaluate
[`mapDeviceConcepts()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/mapDeviceConcepts.md)
against a labelled benchmark dataset with ground-truth OMOP `concept_id`
values.

Runs
[`mapDeviceConcepts()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/mapDeviceConcepts.md)
once and produces a vitals `Task` with accuracy (`"C"` = Correct, `"I"`
= Incorrect) comparing predicted `concept_id` values against the
benchmark `concept_id` (renamed to `expected_concept_id` in the returned
results). When `cdm` is provided, predictions with a different
`concept_id` that share the exact same `concept_name` (case- and
whitespace-insensitive) are also counted as correct.

Works with both LLM-assisted runs (`chat` supplied) and retrieval-only
runs (`chat = NULL`). When `cdm` is provided, it is passed to
[`mapDeviceConcepts()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/mapDeviceConcepts.md)
for descendant expansion and also used to enrich `results` with concept
names and hierarchical OMOP `concept_ancestor` match classifications.

## Usage

``` r
evaluateDeviceConceptMapper(
  data,
  store,
  chat = NULL,
  cdm = NULL,
  includeManufacturer = TRUE,
  maxCosineDistance = 0.1,
  minCosineMargin = 0.03,
  topK = 10L,
  maxDescendants = 10L,
  expandQueries = TRUE,
  maxRetries = 3L
)
```

## Arguments

- data:

  A labelled benchmark `data.frame` or `tibble` containing `concept_id`,
  `device_brand_name`, `device_manufacturer_name`, and
  `device_description`.

- store:

  A `RagnarStore` object passed to
  [`mapDeviceConcepts()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/mapDeviceConcepts.md).

- chat:

  Optional ellmer `Chat` object passed to
  [`mapDeviceConcepts()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/mapDeviceConcepts.md).
  Defaults to `NULL` (retrieval-only).

- cdm:

  Optional OMOP CDM reference (containing `concept` and
  `concept_ancestor` tables) passed to
  [`mapDeviceConcepts()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/mapDeviceConcepts.md)
  and used to annotate concept names, treat identical `concept_name`s as
  exact matches, and compute hierarchical match types in the evaluation
  output. Defaults to `NULL`.

- includeManufacturer:

  Logical. If `TRUE` (default), includes `device_manufacturer_name` when
  constructing `device_name`.

- maxCosineDistance:

  Numeric passed to
  [`mapDeviceConcepts()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/mapDeviceConcepts.md).
  Defaults to `0.10`.

- minCosineMargin:

  Numeric passed to
  [`mapDeviceConcepts()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/mapDeviceConcepts.md).
  Defaults to `0.03`.

- topK:

  Integer passed to
  [`mapDeviceConcepts()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/mapDeviceConcepts.md).
  Defaults to `10L`.

- maxDescendants:

  Integer passed to
  [`mapDeviceConcepts()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/mapDeviceConcepts.md).
  Defaults to `10L`.

- expandQueries:

  Logical passed to
  [`mapDeviceConcepts()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/mapDeviceConcepts.md).
  Defaults to `TRUE`.

- maxRetries:

  Integer passed to
  [`mapDeviceConcepts()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/mapDeviceConcepts.md).
  Defaults to `3L`.

## Value

A list (invisibly) with three elements:

- `summary`: A `tibble` with `subset`, `n_evaluated`, `n_correct`,
  `n_unmapped` (predicted `0L`), `n_wrong_mapping` (predicted a non-zero
  `concept_id` that did not match `expected_concept_id` or its
  `concept_name`), and `accuracy` (exact-match percentage). When `cdm`
  is supplied, also includes `n_ancestor`, `n_descendant`, `n_sibling`,
  `n_unrelated`, and `hierarchical_accuracy` (exact + ancestor +
  descendant percentage). Includes `"overall"` and, when present,
  `"expected_mapped"` (`expected_concept_id != 0L`) and
  `"expected_unmapped"` (`expected_concept_id == 0L`).

- `task`: An evaluated vitals `Task` object. Use `res$task$view()` to
  inspect individual predictions or
  [`vitals::vitals_bind()`](https://vitals.tidyverse.org/reference/vitals_bind.html)
  to compare multiple models/configurations.

- `results`: A `tibble` combining `data` (with ground truth renamed to
  `expected_concept_id`), the constructed `device_name`, the predicted
  `concept_id`, and a logical `incorrect` flag. When `cdm` is supplied,
  also includes `expected_concept_name`, `predicted_concept_name`, and
  `match_type`.

## Examples

``` r
if (FALSE) { # \dontrun{
library(ellmer)
library(vitals)

chat <- chat_google_gemini(model = "gemini-2.5-flash")
eval_res <- evaluateDeviceConceptMapper(
  data = benchmark_concepts,
  store = store,
  chat = chat,
  cdm = cdm
)
eval_res$summary
dplyr::filter(eval_res$results, incorrect)
} # }
```
