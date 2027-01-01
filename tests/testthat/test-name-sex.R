withr::local_dir(here::here())
library(testthat)
source(here::here("scripts/03_mechanisms/06_raj_name_sex_sensitivity.R"))
predictions <- name_sex_predictions()
loaded <- name_sex_samples(predictions)
results <- read_csv("data/results/raj_name_sex_sensitivity.csv", show_col_types = FALSE)
bounds <- read_csv("data/results/raj_name_sex_unknown_bounds.csv", show_col_types = FALSE)

test_that("predictions preserve every manual source record and abstention", {
  manual <- read_csv(raj_path("data/manual/sarpanch/sarpanch_2015_manual_sex.csv"),
    show_col_types = FALSE)
  expect_identical(predictions$source_id_2015, paste0("source_2015:", seq_len(nrow(manual))))
  expect_equal(predictions$name, manual$name)
  expect_equal(predictions$winner_woman_manual, as.integer(manual$sex_manual == "F"))
  expect_equal(predictions$reservation, manual$reservation)
  expect_equal(predictions$category, manual$category)
  expect_equal(nrow(results), 36L)
})

test_that("within-block arithmetic independently reproduces every electoral comparison", {
  for (id in names(loaded$samples)) {
    variants <- name_sex_variants(loaded$samples[[id]])
    for (method in names(variants)) {
      d <- variants[[method]]
      x <- d$exposed - ave(d$exposed, d$block, FUN = mean)
      for (change in if (id == "next_election") FALSE else c(FALSE, TRUE)) {
        y <- if (change) d$y4 - d$outcome else d$outcome
        y <- y - ave(y, d$block, FUN = mean)
        estimate <- sum(x * y) / sum(x^2)
        residual <- y - x * estimate
        scores <- tapply(x * residual / sum(x^2), d$block, sum)
        g <- length(scores)
        n <- nrow(d)
        standard_error <- sqrt(sum(scores^2) * g / (g - 1) * (n - 1) / (n - 2))
        key <- if (change) paste0(id, "_change") else id
        row <- results[results$comparison == key & results$method == method, ]
        expect_equal(nrow(row), 1L)
        expect_equal(row$estimate, estimate, tolerance = 1e-10)
        expect_equal(row$standard_error, standard_error, tolerance = 1e-10)
        expect_equal(row$n, as.numeric(n))
        expect_equal(row$conf_low, estimate - qt(.975, g - 1) * standard_error)
        expect_equal(row$conf_high, estimate + qt(.975, g - 1) * standard_error)
      }
    }
  }
})

test_that("the manual baseline reproduces published estimates and pools change only through 2015", {
  stored <- read_csv("data/results/short_term_pooled.csv", show_col_types = FALSE)
  baseline <- results |> filter(comparison == "pool_both", method == "manual")
  expect_equal(baseline$estimate, stored$estimate[1], tolerance = 1e-10)
  expect_equal(baseline$standard_error, stored$standard_error[1], tolerance = 1e-10)
  published <- read_csv("data/results/persistence_horizons.csv", show_col_types = FALSE) |>
    filter(state == "raj", sample == "fixed", year == 2015)
  for (id in c("1000", "0100", "1100")) {
    row <- results |> filter(comparison == id, method == "manual")
    spec <- persistence_specs$profile[persistence_specs$history == id]
    expect_equal(row$estimate, published$estimate[published$profile == spec], tolerance = 1e-10)
  }
  for (method in c("muse", "manual_scored", "muse_scored")) {
    next_change <- results$estimate[results$comparison == "next_election" & results$method == method] -
      results$estimate[results$comparison == "next_election" & results$method == "manual"]
    for (scope in c("both", "raj")) {
      id <- paste0("pool_", scope)
      delta <- results$estimate[results$comparison == id & results$method == method] -
        results$estimate[results$comparison == id & results$method == "manual"]
      expect_equal(delta, next_change / ifelse(scope == "both", 6, 3), tolerance = 1e-10)
    }
  }
})

test_that("bounds account for the sign of each unknown outcome's regression weight", {
  for (id in names(loaded$samples)) {
    d <- loaded$samples[[id]]
    x <- d$exposed - ave(d$exposed, d$block, FUN = mean)
    for (upper in c(FALSE, TRUE)) {
      y <- d$muse
      missing <- is.na(y)
      y[missing] <- as.integer(if (upper) x[missing] >= 0 else x[missing] < 0)
      estimate <- sum(x * y) / sum(x^2)
      row <- bounds |> filter(comparison == id)
      expect_equal(estimate, if (upper) row$coefficient_high else row$coefficient_low)
    }
  }
})
