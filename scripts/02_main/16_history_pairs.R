# 16_history_pairs.R
# Pairwise two-history re-estimation of the four cumulative reservation-history
# contrasts (111-000, 111-001, 101-001, 011-001), retaining only the two
# compared histories in each regression to check sensitivity to contamination
# across multiple histories.
#
# Outputs:
#   - tabs/history_pair_contrasts.tex (Table D3)
#   - data/results/history_pair_contrasts.csv
#   - data/history_pair_analysis.parquet

library(dplyr)
library(purrr)
library(readr)
library(tibble)
library(arrow)
library(fixest)
library(fwildclusterboot)
library(kableExtra)
library(cli)
library(here)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/inference.R"))

# 1. Build full and restricted 4-wave cohorts ----------------------------------

history_pair_cohorts <- function(state) {
  end       <- if (state == "raj") "2020" else "2021"
  period    <- if (state == "raj") "05_20" else "05_21"
  district  <- if (state == "raj") "district_std_2015" else "district_name_canonical_2015"
  block     <- paste0(if (state == "raj") "dist_samiti_" else "dist_block_", end)
  outcome   <- paste0("female_winner_", end)
  treatment <- paste0("treat_", c(2005, 2010, 2015))

  raw <- as.data.frame(
    read_analysis_parquet(election_panel_path(state, paste0(state, "_", period, ".parquet")))
  )

  eligible <- map(1:2, \(j) {
    eligible_districts(raw, treatment[j], treatment[j + 1L], district)$selected
  })

  complete <- complete.cases(raw[c(outcome, treatment, block)])
  open     <- !is.na(raw[[paste0("treat_", end)]]) & raw[[paste0("treat_", end)]] == 0

  cohorts <- tibble(
    state    = state,
    history  = do.call(paste0, raw[treatment]),
    district = raw[[district]],
    block    = raw[[block]],
    y        = raw[[outcome]]
  )[complete & open, ]

  list(
    full       = cohorts,
    restricted = filter(cohorts, district %in% Reduce(intersect, eligible))
  )
}

# 2. Estimate pairwise contrasts + wild cluster bootstrap ----------------------

build_history_pairs <- function() {
  reference <- read_csv(here("data/results/model_inference.csv"), show_col_types = FALSE) |>
    filter(
      fixed_effects,
      variance == "cluster",
      sample %in% c("full", "restricted"),
      grepl("-", contrast)
    )

  results <- list()
  records <- list()
  seed    <- 410000L

  cli_h1("Two-history pairwise contrast checks")

  for (state in c("raj", "up")) {
    cohorts <- history_pair_cohorts(state)

    for (sample_name in names(cohorts)) {
      d         <- cohorts[[sample_name]]
      contrasts <- reference |>
        filter(.data$state == .env$state, sample == sample_name)
      stopifnot(nrow(contrasts) == 4L, all(contrasts$n == nrow(d)))

      for (i in seq_len(nrow(contrasts))) {
        r     <- contrasts[i, ]
        sides <- strsplit(r$contrast, "-", fixed = TRUE)[[1]]
        pair  <- d |>
          filter(history %in% sides) |>
          mutate(exposed = as.integer(history == sides[1]))
        stopifnot(sum(pair$exposed == 1) == r$left_n, sum(pair$exposed == 0) == r$right_n)

        seed   <- seed + 1L
        result <- fit_persistence(pair, "y", seed) |>
          mutate(
            state               = state,
            sample              = sample_name,
            contrast            = r$contrast,
            full_model_n        = r$n,
            full_estimate       = r$estimate,
            full_bootstrap_low  = r$bootstrap_low,
            full_bootstrap_high = r$bootstrap_high
          )
        stopifnot(result$mixed_clusters == r$common_clusters)

        cli_inform(
          "{toupper(state)} {sample_name} {r$contrast}: N = {result$treated_n}/{result$control_n} | all = {sprintf('%+.1f', 100 * r$estimate)} pp | pair = {sprintf('%+.1f', 100 * result$estimate)} pp"
        )

        results[[length(results) + 1L]] <- result
        records[[length(records) + 1L]] <- mutate(pair, sample = sample_name, contrast = r$contrast)
      }
    }
  }

  results <- bind_rows(results)
  write_csv(results, here("data/results/history_pair_contrasts.csv"))
  write_parquet(bind_rows(records), here("data/history_pair_analysis.parquet"))
  write_history_pair_exhibits(results)
  invisible(results)
}

# 3. Export Table D3 -----------------------------------------------------------

write_history_pair_exhibits <- function(results) {
  interval <- function(b, lo, hi) {
    sprintf("%.1f [%.1f, %.1f]", 100 * b, 100 * lo, 100 * hi)
  }

  display <- results |>
    transmute(
      State           = recode(state, raj = "Rajasthan", up = "UP"),
      Sample          = sample,
      History         = contrast,
      `N (L/R)`       = paste0(treated_n, "/", control_n),
      `Mixed blocks`  = mixed_clusters,
      `All histories` = interval(full_estimate, full_bootstrap_low, full_bootstrap_high),
      `Two histories` = interval(estimate, bootstrap_low, bootstrap_high)
    )

  tex <- knitr::kable(
    display,
    format    = "latex",
    booktabs  = TRUE,
    row.names = FALSE,
    caption   = "Reservation-History Contrasts Estimated Using Only the Two Compared Histories",
    label     = "history_pair_contrasts"
  ) |>
    kable_styling(font_size = 8, latex_options = "scale_down") |>
    footnote(
      general = paste(
        "Entries are estimates in percentage points with 95% wild cluster bootstrap intervals (9,999 draws).",
        "All models include outcome-year block fixed effects and cluster by block.",
        "All histories reproduces the saturated model in the preceding table; two histories retains only the left and right histories.",
        "L/R counts give the two-history sample; mixed blocks contain both histories.",
        "District restrictions are identical across specifications. The two-history model gives more weight to blocks",
        "with more observations in both histories; blocks containing only one history receive zero weight.",
        "Weights differ across contrasts, so changes need not measure contamination bias alone."
      ),
      threeparttable = TRUE
    )

  writeLines(
    trimws(strsplit(as.character(tex), "\n")[[1]], which = "right"),
    here("tabs/history_pair_contrasts.tex")
  )
  cli_alert_success("Wrote {.path tabs/history_pair_contrasts.tex}")
  invisible(results)
}

if (sys.nframe() == 0L) build_history_pairs()
