library(tibble)
library(dplyr)
library(tidyr)
library(purrr)
library(ellmer)
library(decisions)
library(ggplot2)

# Decision models (via OpenRouter Decisions API)
decider_grid <- tribble(
  ~decider_model,
  "jaredpalmer/kev-4b",
  "baseten/elephant-1",
  "typesafe/jev-1.14",
  "perplexity/pplx-decider-v1.2",
  "liquid/d1.3-ultra",
  "baseten/mammoth-1"
)

# LLMs: from smallest/cheapest to biggest/most expensive
llm_grid <- tribble(
  ~model,                              ~is_reasoning, ~batch_size, ~is_open_weight,
  # Small / open-weight
  "deepseek/deepseek-v4.1-flash-1017", TRUE,          10L,         TRUE,
  # Fast / mid-tier proprietary
  "google/gemini-3.5-flash-lite",      TRUE,          25L,         FALSE,
  "anthropic/claude-haiku-4.5",        TRUE,          25L,         FALSE,
  # Frontier
  "openai/gpt-6.2-sol",                TRUE,          25L,         FALSE
) |>
  mutate(
    reasoning_effort = if_else(is_reasoning, "low", NA_character_)
  )

# Full grid: decider only, LLM only, and both (hybrid)
benchmark_grid <- bind_rows(
  decider_grid |>
    mutate(
      mode = "decider_only",
      model = NA_character_,
      is_reasoning = NA,
      batch_size = NA_integer_,
      is_open_weight = NA,
      reasoning_effort = NA_character_
    ),
  llm_grid |>
    mutate(
      mode = "llm_only",
      decider_model = NA_character_
    ),
  crossing(decider_grid, llm_grid) |>
    mutate(mode = "hybrid")
) |>
  select(
    mode, decider_model, model,
    is_reasoning, reasoning_effort, batch_size, is_open_weight
  )

build_openrouter_chat <- function(row) {
  if (is.na(row$model)) return(NULL)

  model_params <- if (isTRUE(row$is_reasoning)) {
    params(max_tokens = 32768L)
  } else {
    params(temperature = 0, max_tokens = 4096L)
  }

  provider_prefs <- list(
    require_parameters = TRUE,
    data_collection = "deny"
  )
  if (isTRUE(row$is_open_weight) && !grepl("^z-ai/", row$model)) {
    provider_prefs$quantizations <- list("bf16", "fp16", "fp8")
  }

  api_args <- list(provider = provider_prefs)
  if (isTRUE(row$is_reasoning)) {
    api_args$reasoning <- list(effort = "low", exclude = TRUE)
  }

  chat_openrouter(
    model = row$model,
    params = model_params,
    api_args = api_args
  )
}

run_benchmark <- function(grid, data, label = "benchmark") {
  n_runs <- nrow(grid)
  summary_list <- vector("list", n_runs)
  results_list <- vector("list", n_runs)

  for (i in seq_len(n_runs)) {
    row <- grid[i, ]
    run_label <- switch(
      row$mode,
      decider_only = row$decider_model,
      llm_only     = row$model,
      hybrid       = paste0(row$decider_model, " + ", row$model)
    )
    cli::cli_inform("Running {label} [{i}/{n_runs}] ({row$mode}): {run_label}")
    tictoc::tic()

    ch <- build_openrouter_chat(row)
    dec <- if (!is.na(row$decider_model)) {
      decisions::decider_openrouter(row$decider_model)
    } else {
      NULL
    }

    res <- evaluateDeviceClassifier(
      chat = ch,
      data = data,
      decider = dec,
      batchSize = if (is.na(row$batch_size)) 1L else row$batch_size
    )

    toc_out <- tictoc::toc(quiet = TRUE)
    elapsed_sec <- unname(toc_out$toc - toc_out$tic)

    summary_list[[i]] <- res$summary |>
      mutate(
        mode = row$mode,
        decider_model = row$decider_model,
        model = row$model,
        reasoning_effort = row$reasoning_effort,
        batch_size = row$batch_size,
        elapsed_sec = elapsed_sec,
        .before = 1
      )

    results_list[[i]] <- res$results |>
      mutate(
        mode = row$mode,
        decider_model = row$decider_model,
        model = row$model,
        reasoning_effort = row$reasoning_effort,
        batch_size = row$batch_size,
        .before = 1
      )
  }

  list(
    summary = bind_rows(summary_list),
    results = bind_rows(results_list)
  )
}

# bespoke benchmark -----
bespoke_out <- run_benchmark(benchmark_grid, device_test_set, label = "bespoke benchmark")
benchmark_summary <- bespoke_out$summary
benchmark_results <- bespoke_out$results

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

gudid_out <- run_benchmark(benchmark_grid, gudid_test_data, label = "GUDID benchmark")
gudid_benchmark_summary <- gudid_out$summary
gudid_benchmark_results <- gudid_out$results

readr::write_csv(
  gudid_benchmark_summary,
  here::here("vignettes", "gudid_benchmark_summary.csv")
)
readr::write_csv(
  gudid_benchmark_results,
  here::here("vignettes", "gudid_benchmark_results.csv")
)
