library(testthat)
source(here::here("scripts/02_main/16_history_pairs.R"))
results <- read_csv(here("data/results/history_pair_contrasts.csv"), show_col_types = FALSE)
records <- read_parquet(here("data/history_pair_analysis.parquet"))
reference <- read_csv(here("data/results/model_inference.csv"), show_col_types = FALSE) |>
  filter(fixed_effects, variance == "cluster", sample %in% c("full", "restricted"), grepl("-", contrast))

test_that("two-history samples and estimates reproduce independently", {
  expect_equal(nrow(results), 16L)
  expect_equal(anyDuplicated(results[c("state", "sample", "contrast")]), 0L)
  for (i in seq_len(nrow(results))) {
    r <- results[i, ]
    d <- records |> filter(state == r$state, sample == r$sample, contrast == r$contrast)
    ref <- reference |> filter(state == r$state, sample == r$sample, contrast == r$contrast)
    sides <- strsplit(r$contrast, "-", fixed = TRUE)[[1]]
    expect_setequal(unique(d$history), sides)
    expect_equal(d$exposed, as.integer(d$history == sides[1]))
    expect_equal(nrow(d), ref$left_n + ref$right_n)
    expect_equal(sum(d$exposed), ref$left_n)
    expect_equal(r$full_estimate, ref$estimate)
    expect_equal(r$full_model_n, ref$n)
    x <- d$exposed - ave(d$exposed, d$block)
    y <- d$y - ave(d$y, d$block)
    b <- sum(x * y) / sum(x^2)
    score <- rowsum(x * (y - b * x), d$block)
    g <- n_distinct(d$block)
    se <- sqrt(g / (g - 1) * (nrow(d) - 1) / (nrow(d) - 2) * sum(score^2) / sum(x^2)^2)
    expect_equal(b, r$estimate, tolerance = 1e-10)
    expect_equal(se, r$standard_error, tolerance = 1e-10)
    expect_equal(r$df, g - 1)
    expect_equal(r$conf_low, b - qt(.975, g - 1) * se)
    expect_equal(r$conf_high, b + qt(.975, g - 1) * se)
    blocks <- d |> summarise(left = sum(exposed == 1), right = sum(exposed == 0),
      difference = mean(y[exposed == 1]) - mean(y[exposed == 0]), .by = block) |>
      filter(left > 0, right > 0) |> mutate(weight = left * right / (left + right))
    expect_equal(nrow(blocks), ref$common_clusters)
    expect_equal(weighted.mean(blocks$difference, blocks$weight), b, tolerance = 1e-10)
    expect_true(all(blocks$weight > 0))
  }
})

test_that("pairwise bootstrap settings reproduce", {
  expect_true(all(is.finite(results$bootstrap_low) & is.finite(results$bootstrap_high)))
  expect_true(all(results$bootstrap_low < results$bootstrap_high))
  r <- results[1, ]
  d <- records |> filter(state == r$state, sample == r$sample, contrast == r$contrast)
  check <- fit_persistence(d, "y", r$bootstrap_seed)
  expect_equal(check$bootstrap_low, r$bootstrap_low)
  expect_equal(check$bootstrap_high, r$bootstrap_high)
  expect_equal(check$bootstrap_p, r$bootstrap_p)
})
