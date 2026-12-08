# 06_short_term_main.R
# Core next-election persistence regressions across all six consecutive panels
# (Rajasthan and Uttar Pradesh), with and without outcome-year block fixed effects.
#
# Output: tabs/short_term_combined.tex

library(dplyr)
library(purrr)
library(arrow)
library(fixest)
library(here)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/utils.R"))

# 1. Fit No-FE and Block-FE pairs on open follow-up seats ----------------------

fit_short_term_pair <- function(path, prev_yr, next_yr, block_prefix) {
  outcome <- paste0("female_winner_", next_yr)
  treat   <- paste0("treat_", prev_yr)
  open_yr <- paste0("treat_", next_yr)
  block   <- paste0(block_prefix, next_yr)

  open_df <- read_parquet(path) |>
    filter(.data[[open_yr]] == 0, !is.na(.data[[outcome]]))

  vcov_fml <- as.formula(paste0("~", block))

  list(
    nofe = feols(
      as.formula(paste(outcome, "~", treat)),
      data     = open_df,
      vcov     = vcov_fml,
      fixef.rm = "none",
      ssc      = MODEL_SSC
    ),
    fe = feols(
      as.formula(paste(outcome, "~", treat, "|", block)),
      data     = open_df,
      vcov     = vcov_fml,
      fixef.rm = "none",
      ssc      = MODEL_SSC
    )
  )
}

panels <- list(
  list(path = election_panel_path("raj", "raj_05_10.parquet"), prev = 2005L, next_yr = 2010L, block = "dist_samiti_"),
  list(path = election_panel_path("raj", "raj_10_15.parquet"), prev = 2010L, next_yr = 2015L, block = "dist_samiti_"),
  list(path = election_panel_path("raj", "raj_15_20.parquet"), prev = 2015L, next_yr = 2020L, block = "dist_samiti_"),
  list(path = here("data/up/up_05_10.parquet"),                prev = 2005L, next_yr = 2010L, block = "dist_block_"),
  list(path = here("data/up/up_10_15.parquet"),                prev = 2010L, next_yr = 2015L, block = "dist_block_"),
  list(path = here("data/up/up_15_21.parquet"),                prev = 2015L, next_yr = 2021L, block = "dist_block_")
)

all_models <- panels |>
  map(\(p) fit_short_term_pair(p$path, p$prev, p$next_yr, p$block)) |>
  list_flatten()

# 2. Export combined regression table ------------------------------------------

dict_combined <- c(
  "female_winner_2010" = "Woman Elected",
  "female_winner_2015" = "Woman Elected",
  "female_winner_2020" = "Woman Elected",
  "female_winner_2021" = "Woman Elected",
  "treat_2005"         = "$\\text{Quota}_{t-1}$",
  "treat_2010"         = "$\\text{Quota}_{t-1}$",
  "treat_2015"         = "$\\text{Quota}_{t-1}$",
  "(Intercept)"        = "Intercept",
  "dist_samiti_2010"   = "(District, Samiti)",
  "dist_samiti_2015"   = "(District, Samiti)",
  "dist_samiti_2020"   = "(District, Samiti)",
  "dist_block_2010"    = "(District, Block)",
  "dist_block_2015"    = "(District, Block)",
  "dist_block_2021"    = "(District, Block)"
)

aer_etable(
  all_models,
  file = here("tabs/short_term_combined.tex"),
  headers = list(
    rep(c("Rajasthan", "Uttar Pradesh"), each = 6L),
    rep(
      c(
        "05$\\rightarrow$10", "10$\\rightarrow$15", "15$\\rightarrow$20",
        "05$\\rightarrow$10", "10$\\rightarrow$15", "15$\\rightarrow$21"
      ),
      each = 2L
    ),
    rep(c("No FE", "FE"), 6L)
  ),
  keep         = c("(Intercept)", "%treat_"),
  digits.stats = "r2",
  notes        = "$^{***}$p$<$0.01; $^{**}$p$<$0.05; $^{*}$p$<$0.1. Outcome: woman elected in open seat. Sample restricted to GPs where seat was not reserved for women in outcome year. Block fixed effects and standard-error clustering use outcome-year district-samiti groups in Rajasthan and district-block groups in UP.",
  dict         = dict_combined
)

message("Wrote tabs/short_term_combined.tex")
