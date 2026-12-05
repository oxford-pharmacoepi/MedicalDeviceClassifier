library(tibble)
library(dplyr)
library(purrr)
library(ellmer)
library(ggplot2)

# From smallest/cheapest to biggest/most expensive
benchmark_grid <- tribble(
  ~model,                              ~is_reasoning, ~batch_size, ~is_open_weight,
  # Small / open-weight
  "google/gemma-3-12b-it",             FALSE,         5L,          TRUE,
  "google/gemma-4-26b-a4b-it",         TRUE,          10L,         TRUE,
  "google/gemma-4-31b-it",             TRUE,          10L,         TRUE,
  "meta-llama/llama-4-maverick",       FALSE,         15L,         TRUE,
  "z-ai/glm-5.3-flash",                TRUE,          15L,         TRUE,
  "openai/gpt-oss-120b",               TRUE,          15L,         TRUE,
  "deepseek/deepseek-v4.1-flash-1017", TRUE,          20L,         TRUE,

  # Fast / mid-tier proprietary
  "openai/gpt-6-luna",                 TRUE,          25L,         FALSE,
  "google/gemini-3.5-flash-lite",      TRUE,          25L,         FALSE,
  "anthropic/claude-haiku-4.5",        TRUE,          25L,         FALSE,
  "google/gemini-3.8-flash",           TRUE,          25L,         FALSE,
  "mistralai/mistral-large-4-0",       TRUE,          20L,         FALSE,

  # Frontier
  "google/gemini-4-hydrogen",          TRUE,          25L,         FALSE,
  "anthropic/claude-sonnet-5.5",       TRUE,          25L,         FALSE,
  "openai/gpt-5.5",                    TRUE,          25L,         FALSE,
  "openai/gpt-6.2-sol",                TRUE,          25L,         FALSE
) |>
  mutate(
    reasoning_effort = if_else(is_reasoning, "low", NA_character_)
  )

# bespoke benchmark -----
benchmark_summary <- vector("list", nrow(benchmark_grid))
benchmark_results <- vector("list", nrow(benchmark_grid))

for (i in seq_len(nrow(benchmark_grid))) {
  row <- benchmark_grid[i, ]
  cli::cli_inform("Running [{i}/{nrow(benchmark_grid)}]: {row$model}")
  tictoc::tic()

  model_params <- if (row$is_reasoning) {
    params(max_tokens = 16384L)
  } else {
    params(temperature = 0, max_tokens = 4096L)
  }

  provider_prefs <- list(
    require_parameters = TRUE,
    data_collection = "deny"
  )
  if (row$is_open_weight && !grepl("^z-ai/", row$model)) {
    provider_prefs$quantizations <- list("bf16", "fp16", "fp8")
  }

  api_args <- list(provider = provider_prefs)
  if (row$is_reasoning) {
    api_args$reasoning <- list(effort = "low", exclude = TRUE)
  }

  ch <- chat_openrouter(
    model = row$model,
    params = model_params,
    api_args = api_args
  )

  res <- evaluateDeviceClassifier(
    ch,
    data = device_test_set,
    batchSize = row$batch_size
  )

  toc_out <- tictoc::toc(quiet = TRUE)
  elapsed_sec <- unname(toc_out$toc - toc_out$tic)

  benchmark_summary[[i]] <- res$summary |>
    mutate(
      model = row$model,
      reasoning_effort = row$reasoning_effort,
      batch_size = row$batch_size,
      elapsed_sec = elapsed_sec,
      .before = 1
    )

  benchmark_results[[i]] <- res$results |>
    mutate(
      model = row$model,
      reasoning_effort = row$reasoning_effort,
      batch_size = row$batch_size,
      .before = 1
    )
}

benchmark_summary <- bind_rows(benchmark_summary)
benchmark_results <- bind_rows(benchmark_results)

readr::write_csv(
  benchmark_summary,
  here::here("vignettes", "benchmark_summary.csv")
)
readr::write_csv(
  benchmark_results,
  here::here("vignettes", "benchmark_results.csv")
)

# gudid benchmark -----

db <- buildGudidDb(here::here("AccessGUDID_Delimited_Full_Release_20261201"))
gudid <- gudidFromCon(db)
gudid_test_data <- createGudidBenchmark(gudid, 100, seed = 123)

gudid_benchmark_summary <- vector("list", nrow(benchmark_grid))
gudid_benchmark_results <- vector("list", nrow(benchmark_grid))

for (i in seq_len(nrow(benchmark_grid))) {
  row <- benchmark_grid[i, ]
  cli::cli_inform("Running GUDID benchmark [{i}/{nrow(benchmark_grid)}]: {row$model}")
  tictoc::tic()

  model_params <- if (row$is_reasoning) {
    params(max_tokens = 16384L)
  } else {
    params(temperature = 0, max_tokens = 4096L)
  }

  provider_prefs <- list(
    require_parameters = TRUE,
    data_collection = "deny"
  )
  if (row$is_open_weight && !grepl("^z-ai/", row$model)) {
    provider_prefs$quantizations <- list("bf16", "fp16", "fp8")
  }

  api_args <- list(provider = provider_prefs)
  if (row$is_reasoning) {
    api_args$reasoning <- list(effort = "low", exclude = TRUE)
  }

  ch <- chat_openrouter(
    model = row$model,
    params = model_params,
    api_args = api_args
  )

  res <- evaluateDeviceClassifier(
    ch,
    data = gudid_test_data,
    batchSize = row$batch_size
  )

  toc_out <- tictoc::toc(quiet = TRUE)
  elapsed_sec <- unname(toc_out$toc - toc_out$tic)

  gudid_benchmark_summary[[i]] <- res$summary |>
    mutate(
      model = row$model,
      reasoning_effort = row$reasoning_effort,
      batch_size = row$batch_size,
      elapsed_sec = elapsed_sec,
      .before = 1
    )

  gudid_benchmark_results[[i]] <- res$results |>
    mutate(
      model = row$model,
      reasoning_effort = row$reasoning_effort,
      batch_size = row$batch_size,
      .before = 1
    )
}

gudid_benchmark_summary <- bind_rows(gudid_benchmark_summary)
gudid_benchmark_results <- bind_rows(gudid_benchmark_results)

readr::write_csv(
  gudid_benchmark_summary,
  here::here("vignettes", "gudid_benchmark_summary.csv")
)
readr::write_csv(
  gudid_benchmark_summary,
  here::here("vignettes", "gudid_benchmark_summary.csv")
)

