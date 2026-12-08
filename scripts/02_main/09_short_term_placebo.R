# 09_short_term_placebo.R
# Temporal falsification (placebo) regressions across all six consecutive panels:
# tests whether future quota assignment (t) predicts prior female victory (t-1)
# among seats that were open in t-1.
#
# Output: tabs/placebo_combined.tex

library(dplyr)
library(purrr)
library(arrow)
library(fixest)
library(cli)
library(here)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/utils.R"))

# 1. Fit No-FE and Block-FE placebo pairs on seats open at t-1 -----------------

fit_placebo_pair <- function(label, path, prev_yr, next_yr, block_prefix) {
  outcome  <- paste0("female_winner_", prev_yr)
  treat    <- paste0("treat_", next_yr)
  open_yr  <- paste0("treat_", prev_yr)
  block    <- paste0(block_prefix, next_yr)

  open_df <- read_parquet(path) |>
    filter(.data[[open_yr]] == 0)

  vcov_fml <- as.formula(paste0("~", block))

  m_nofe <- feols(
    as.formula(paste(outcome, "~", treat)),
    data     = open_df,
    vcov     = vcov_fml,
    fixef.rm = "none",
    ssc      = MODEL_SSC
  )
  m_fe <- feols(
    as.formula(paste(outcome, "~", treat, "|", block)),
    data     = open_df,
    vcov     = vcov_fml,
    fixef.rm = "none",
    ssc      = MODEL_SSC
  )

  cli_inform(
    "{label}: N = {format(nobs(m_fe), big.mark = ',')} | No FE = {sprintf('%+.1f', 100 * coef(m_nofe)[[treat]])} pp (p = {sprintf('%.3f', pvalue(m_nofe)[[treat]])}) | FE = {sprintf('%+.1f', 100 * coef(m_fe)[[treat]])} pp (p = {sprintf('%.3f', pvalue(m_fe)[[treat]])})"
  )

  list(nofe = m_nofe, fe = m_fe)
}

panels <- list(
  list(label = "Raj 05->10", path = election_panel_path("raj", "raj_05_10.parquet"), prev = 2005L, next_yr = 2010L, block = "dist_samiti_"),
  list(label = "Raj 10->15", path = election_panel_path("raj", "raj_10_15.parquet"), prev = 2010L, next_yr = 2015L, block = "dist_samiti_"),
  list(label = "Raj 15->20", path = election_panel_path("raj", "raj_15_20.parquet"), prev = 2015L, next_yr = 2020L, block = "dist_samiti_"),
  list(label = "UP  05->10", path = here("data/up/up_05_10.parquet"),                prev = 2005L, next_yr = 2010L, block = "dist_block_"),
  list(label = "UP  10->15", path = here("data/up/up_10_15.parquet"),                prev = 2010L, next_yr = 2015L, block = "dist_block_"),
  list(label = "UP  15->21", path = here("data/up/up_15_21.parquet"),                prev = 2015L, next_yr = 2021L, block = "dist_block_")
)

cli_h1("Short-term placebo tests (future quota -> prior outcome)")
all_models <- panels |>
  map(\(p) fit_placebo_pair(p$label, p$path, p$prev, p$next_yr, p$block)) |>
  list_flatten()

# 2. Export combined placebo table ---------------------------------------------

dict_placebo <- c(
  "female_winner_2005" = "Woman Elected$_{t-1}$",
  "female_winner_2010" = "Woman Elected$_{t-1}$",
  "female_winner_2015" = "Woman Elected$_{t-1}$",
  "treat_2010"         = "$\\text{Quota}_{t}$",
  "treat_2015"         = "$\\text{Quota}_{t}$",
  "treat_2020"         = "$\\text{Quota}_{t}$",
  "treat_2021"         = "$\\text{Quota}_{t}$",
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
  file = here("tabs/placebo_combined.tex"),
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
  keep  = c("(Intercept)", "%treat_"),
  notes = "$^{***}$p$<$0.01; $^{**}$p$<$0.05; $^{*}$p$<$0.1. Placebo test: FUTURE quota status predicting PAST outcomes. Outcome: woman elected in open seat at $t-1$. Treatment: quota status at $t$. Sample restricted to GPs where seat was open in the outcome election. Standard errors clustered by district-samiti (Rajasthan) or district-block (UP).",
  dict  = dict_placebo
)

cli_alert_success("Wrote {.path tabs/placebo_combined.tex}")
