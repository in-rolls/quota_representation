# 06_raj_name_sex_sensitivity.R
# Sensitivity of Rajasthan 2015 winner-sex estimates (next-election, pooled, and
# persistence horizons) to replacing manual winner-sex coding with Muse Spark
# name-based probabilities, plus worst-case coefficient bounds for abstentions.
#
# Outputs:
#   - tabs/raj_name_sex_sensitivity.tex
#   - tabs/raj_name_sex_numbers.tex
#   - data/results/raj_name_sex_sensitivity.csv
#   - data/results/raj_name_sex_unknown_bounds.csv
#   - data/results/raj_name_sex_coverage.csv

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
  library(arrow)
  library(fixest)
  library(knitr)
  library(cli)
  library(here)
})

source(here("scripts/lib/config.R"))
source(here("scripts/lib/inference.R"))
source(here("scripts/lib/pooling.R"))

# 1. Load name-sex predictions and align samples -------------------------------

name_sex_predictions <- function() {
  file <- raj_path("data/release/inferred/sarpanch_2015_name_sex.parquet")
  d    <- read_parquet(file)

  stopifnot(
    nrow(d) == 9862L,
    !anyDuplicated(d$source_id_2015),
    all(
      is.na(d$winner_female_probability_from_name) |
        (d$winner_female_probability_from_name >= 0 & d$winner_female_probability_from_name <= 1)
    ),
    all(is.na(d$winner_female_probability_from_name) == d$winner_name_abstained)
  )
  d
}

name_sex_samples <- function(predictions) {
  panels <- load_pool_panels()$panels
  target <- panels$raj_10_15
  index  <- match(target$outcome_id, predictions$source_id_2015)
  stopifnot(!anyNA(index), all(target$y == predictions$winner_woman_manual[index]))

  target$manual  <- target$y
  target$muse    <- predictions$winner_female_probability_from_name[index]
  target$exposed <- target$x

  raw   <- read_analysis_parquet(election_panel_path("raj", "raj_05_20.parquet"))
  panel <- load_persistence_panel("raj")$data
  index <- match(raw$source_id_2015, predictions$source_id_2015)
  stopifnot(
    !anyNA(index),
    identical(panel$id, as.character(raw$source_id_2005)),
    all(panel$y3 == predictions$winner_woman_manual[index])
  )

  panel$manual <- panel$y3
  panel$muse   <- predictions$winner_female_probability_from_name[index]

  samples <- list(next_election = target)
  for (i in seq_len(nrow(persistence_specs))) {
    spec <- persistence_specs[i, ]
    d    <- panel[panel$history %in% c("0000", spec$history), ]
    d    <- d[complete.cases(d[paste0("y", spec$first_index:4L)]), ]
    d$exposed <- as.integer(d$history == spec$history)
    samples[[spec$history]] <- d
  }

  list(panels = panels, samples = samples)
}

name_sex_variants <- function(d) {
  list(
    manual        = mutate(d, outcome = manual),
    muse          = mutate(d, outcome = coalesce(muse, manual)),
    manual_scored = d |> filter(!is.na(muse)) |> mutate(outcome = manual),
    muse_scored   = d |> filter(!is.na(muse)) |> mutate(outcome = muse)
  )
}

name_sex_unknown_bounds <- function(d) {
  # Bounds on the fitted coefficient, not sampling intervals.
  x       <- d$exposed - ave(d$exposed, d$block, FUN = mean)
  weights <- x / sum(x^2)
  missing <- is.na(d$muse)
  known   <- sum(weights[!missing] * d$muse[!missing])

  tibble(
    n                = nrow(d),
    unknown_n        = sum(missing),
    coefficient_low  = known + sum(pmin(weights[missing], 0)),
    coefficient_high = known + sum(pmax(weights[missing], 0))
  )
}

# 2. Main build: sensitivity estimates, bounds, table, and macros --------------

build_name_sex_sensitivity <- function() {
  cli_h1("Rajasthan 2015 winner-sex measurement sensitivity")

  predictions <- name_sex_predictions()
  loaded      <- name_sex_samples(predictions)

  results <- list()
  bounds  <- list()

  labels <- c(
    next_election = "Next election: 2010--2015",
    "1000"        = "1000 versus 0000, outcome 2015",
    "0100"        = "0100 versus 0000, outcome 2015",
    "1100"        = "1100 versus 0000, outcome 2015"
  )

  for (id in names(loaded$samples)) {
    d            <- loaded$samples[[id]]
    bounds[[id]] <- name_sex_unknown_bounds(d) |> mutate(comparison = id)
    variants     <- name_sex_variants(d)

    for (method in names(variants)) {
      current <- variants[[method]]
      results[[length(results) + 1L]] <- fit_persistence(current, "outcome") |>
        mutate(
          comparison = id,
          label      = labels[[id]],
          method     = method,
          unknown_n  = sum(is.na(current$muse))
        )

      if (id != "next_election") {
        current$change <- current$y4 - current$outcome
        results[[length(results) + 1L]] <- fit_persistence(current, "change") |>
          mutate(
            comparison = paste0(id, "_change"),
            label      = paste0(id, ": change from 2015 to 2020"),
            method     = method,
            unknown_n  = sum(is.na(current$muse))
          )
      }
    }
  }

  for (method in names(name_sex_variants(loaded$samples$next_election))) {
    panels           <- loaded$panels
    panels$raj_10_15 <- name_sex_variants(loaded$samples$next_election)[[method]]
    panels$raj_10_15$y <- panels$raj_10_15$outcome
    joint            <- pool_joint_scores(panels)

    for (scope in c("both", "raj")) {
      weights <- pool_weights(
        joint$estimates,
        if (scope == "both") rep(TRUE, 6L) else joint$estimates$state == "raj"
      )
      results[[length(results) + 1L]] <- pool_summary(joint, weights, scope) |>
        mutate(
          comparison = paste0("pool_", scope),
          label      = if_else(scope == "both", "Equal-state pooled estimate", "Rajasthan transition average"),
          method     = method,
          unknown_n  = sum(is.na(panels$raj_10_15$muse))
        )
    }
  }

  results <- bind_rows(results)
  write_csv(results,           here("data/results/raj_name_sex_sensitivity.csv"))
  write_csv(bind_rows(bounds), here("data/results/raj_name_sex_unknown_bounds.csv"))

  coverage <- predictions |>
    mutate(
      quota         = grepl("woman", reservation, ignore.case = TRUE),
      manual_female = winner_woman_manual,
      p             = winner_female_probability_from_name
    ) |>
    summarise(
      n                      = n(),
      scored                 = sum(!is.na(p)),
      manual_share           = mean(manual_female),
      muse_mean              = mean(p, na.rm = TRUE),
      manual_male_muse_high  = sum(manual_female == 0 & p >= 0.8, na.rm = TRUE),
      manual_female_muse_low = sum(manual_female == 1 & p <= 0.2, na.rm = TRUE),
      .by                    = quota
    )
  write_csv(coverage, here("data/results/raj_name_sex_coverage.csv"))

  cli_inform(
    "Predictions: {format(nrow(predictions), big.mark = ',')} rows | abstained = {sum(predictions$winner_name_abstained)}"
  )

  # Export LaTeX table
  order <- c(
    "next_election", "pool_raj", "pool_both",
    "1000", "0100", "1100",
    "1000_change", "0100_change", "1100_change"
  )
  displayed <- filter(results, method %in% c("manual", "muse"))
  cell <- function(d) {
    paste0(
      format_number(100 * d$estimate),
      " [", format_number(100 * d$conf_low),
      ", ", format_number(100 * d$conf_high), "]"
    )
  }

  table_df <- tibble(
    Comparison = vapply(order, \(id) filter(displayed, comparison == id, method == "manual")$label, character(1)),
    `Manual coding`      = vapply(order, \(id) cell(filter(displayed, comparison == id, method == "manual")), character(1)),
    `Muse probabilities` = vapply(order, \(id) cell(filter(displayed, comparison == id, method == "muse")), character(1))
  )

  tex <- kable(
    table_df,
    format   = "latex",
    booktabs = TRUE,
    escape   = FALSE,
    linesep  = "",
    align    = "lrr"
  )
  writeLines(trimws(strsplit(as.character(tex), "\n")[[1]], which = "right"), here("tabs/raj_name_sex_sensitivity.tex"))

  # Export LaTeX macros
  numbers <- c(
    nameSexRows    = as.character(nrow(predictions)),
    nameSexUnknown = as.character(sum(predictions$winner_name_abstained))
  )

  for (quota in c(FALSE, TRUE)) {
    row    <- coverage[coverage$quota == quota, ]
    prefix <- if (quota) "nameSexQuota" else "nameSexOpen"
    numbers[paste0(prefix, "Manual")] <- format_number(100 * row$manual_share)
    numbers[paste0(prefix, "Muse")]   <- format_number(100 * row$muse_mean)
  }

  for (id in c("next_election", "pool_both")) {
    row    <- filter(results, comparison == id, method == "muse")
    prefix <- if (id == "next_election") "nameSexNext" else "nameSexPool"
    numbers[paste0(prefix, "Estimate")] <- format_number(100 * row$estimate)
    numbers[paste0(prefix, "Low")]      <- format_number(100 * row$conf_low)
    numbers[paste0(prefix, "High")]     <- format_number(100 * row$conf_high)
  }

  writeLines(
    paste0("\\newcommand{\\", names(numbers), "}{", numbers, "}"),
    here("tabs/raj_name_sex_numbers.tex")
  )

  cli_alert_success("Wrote {.path tabs/raj_name_sex_sensitivity.tex} and {.path tabs/raj_name_sex_numbers.tex}")
  invisible(results)
}

if (sys.nframe() == 0L) build_name_sex_sensitivity()
