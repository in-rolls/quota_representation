withr::local_dir(here::here())
library(testthat)
source(here::here("scripts/03_mechanisms/07_up_allocation_sensitivity.R"))
d <- read_parquet("data/up/allocation_linkage.parquet")
panel <- read_parquet(election_panel_path("up", "up_15_21.parquet"))
stored <- read_csv("data/results/up_allocation_sensitivity.csv", show_col_types = FALSE)
cutoffs <- read_csv("data/results/up_allocation_cutoffs.csv", show_col_types = FALSE)

test_that("linkage conserves records, is one-to-one, and agrees on independent fields", {
  source <- allocation_inputs()
  expect_identical(d$eleid, source$eleid)
  expect_equal(nrow(d), 59162L)
  expect_false(anyDuplicated(na.omit(d$election_gp_key)) > 0)
  matched <- filter(d, matched_2015 == 1)
  expect_true(all(matched$gp_number_agrees))
  expect_equal(as.numeric(matched$recorded_quota), as.numeric(matched$womenreservation))
  caste_map <- c(Unreserved = "general", OBC = "obc", SC = "sc", ST = "st")
  expect_equal(matched$recorded_caste, unname(caste_map[matched$caste_reserved]))
  expect_true(all(is.na(d$open_2021[d$linked_2021 == 0])))
  expect_true(all(d$analysis_available[d$linked_2021 == 0] == 0))
  expect_true(all(d$analysis_available[d$open_2021 == 0 & !is.na(d$open_2021)] == 0))
  scored <- filter(d, !is.na(block_id), !is.na(score), !is.na(womenreservation))
  expect_equal(as.numeric(scored$femaleinstrument), as.numeric(scored$score >= 0))
  a <- filter(d, analysis_available == 1)
  pairs <- unique(data.frame(source = a$block_id,
    panel = panel$dist_block_2021[match(a$election_gp_key, panel$key_2015)]))
  expect_false(anyDuplicated(pairs$source) > 0)
  expect_false(anyDuplicated(pairs$panel) > 0)
  expect_equal(nrow(allocation_dictionary(d)), ncol(d))
})

test_that("independent within-group OLS reproduces adjusted coefficients and clustered uncertainty", {
  models <- allocation_models(d, panel)
  expect_equal(as.data.frame(models$estimates), as.data.frame(stored), tolerance = 1e-10)
  expect_equal(stored$n[2:5], rep(nrow(models$sample), 4))
  for (k in names(models$models)) {
    m <- models$models[[k]]
    x <- model.matrix(m, type = "rhs")
    y <- as.numeric(model.matrix(m, type = "lhs"))
    group <- m$fixef_id[[1]]
    demean <- function(v) v - ave(v, group, FUN = mean)
    x <- apply(x, 2, demean)
    y <- demean(y)
    fit <- lm.fit(x, y)
    expect_equal(fit$rank, ncol(x))
    expect_equal(unname(fit$coefficients["quota_2015"]), unname(coef(m)["quota_2015"]), tolerance = 1e-9)
    cluster <- if (k == "full") {
      panel$dist_block_2021[panel$treat_2021 == 0 & complete.cases(
        panel[c("treat_2015", "female_winner_2021", "dist_block_2021")])]
    } else if (k == "strict") {
      models$sample$block_id[models$sample$strict_name_match]
    } else models$sample$block_id
    score <- rowsum(x * fit$residuals, cluster)
    bread <- solve(crossprod(x))
    g <- nrow(score)
    v <- bread %*% crossprod(score) %*% bread *
      g / (g - 1) * (nrow(x) - 1) / (nrow(x) - ncol(x) - 1)
    expect_equal(sqrt(v["quota_2015", "quota_2015"]), unname(se(m)["quota_2015"]), tolerance = 1e-8)
  }
  baseline <- read_csv("data/results/short_term_pool_components.csv", show_col_types = FALSE)
  expect_equal(stored$estimate[1], baseline$estimate[baseline$comparison == "up_15_21"], tolerance = 1e-10)
})

test_that("local weighted regressions reproduce cutoff estimates without rdrobust", {
  eligible <- filter(d, !is.na(block_id), !is.na(score), !is.na(womenreservation))
  for (i in seq_len(nrow(cutoffs))) {
    row <- cutoffs[i, ]
    z <- switch(row$outcome,
      linked_2021 = filter(eligible, matched_2015 == 1),
      open_2021 = filter(eligible, linked_2021 == 1),
      eligible)
    y <- if (row$outcome == "quota_2015") z$womenreservation else z[[row$outcome]]
    intercepts <- sapply(c(FALSE, TRUE), function(right) {
      h <- if (right) row$h_right else row$h_left
      keep <- if (right) z$score >= 0 & z$score < h else z$score < 0 & z$score > -h
      x <- z$score[keep]
      lm.wfit(cbind(1, x), y[keep], 1 - abs(x) / h)$coefficients[1]
    })
    expect_equal(unname(intercepts[2] - intercepts[1]), row$conventional, tolerance = 1e-9)
    expect_equal(row$n, as.numeric(nrow(z)))
    expect_equal(row$conf_low, row$estimate - qnorm(.975) * row$standard_error)
    expect_equal(row$conf_high, row$estimate + qnorm(.975) * row$standard_error)
  }
  expect_equal(nrow(cutoffs), 15L)
  primary <- filter(cutoffs, bandwidth_multiplier == 1, outcome != "quota_2015")
  expect_equal(primary$p_holm_selection, p.adjust(primary$p_value, "holm"))
})
