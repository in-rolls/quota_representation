# 08_short_term_treatment_rotation.R
# Treatment rotation regressions across all six consecutive panels:
# tests whether quota status in t-1 predicts quota status in t (all GPs).
#
# Output: tabs/treatment_rotation.tex

library(dplyr)
library(purrr)
library(arrow)
library(fixest)
library(here)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/utils.R"))

# 1. Fit No-FE and Block-FE rotation pairs on full panels ----------------------

fit_rotation_pair <- function(path, prev_yr, next_yr, block_prefix) {
  outcome  <- paste0("treat_", next_yr)
  treat    <- paste0("treat_", prev_yr)
  block    <- paste0(block_prefix, next_yr)
  panel_df <- read_parquet(path)
  vcov_fml <- as.formula(paste0("~", block))

  list(
    nofe = feols(
      as.formula(paste(outcome, "~", treat)),
      data     = panel_df,
      vcov     = vcov_fml,
      fixef.rm = "none",
      ssc      = MODEL_SSC
    ),
    fe = feols(
      as.formula(paste(outcome, "~", treat, "|", block)),
      data     = panel_df,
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
  map(\(p) fit_rotation_pair(p$path, p$prev, p$next_yr, p$block)) |>
  list_flatten()

# 2. Export combined rotation table --------------------------------------------

dict_rotation <- c(
  "treat_2005"       = "$\\text{Quota}_{t-1}$",
  "treat_2010"       = "$\\text{Quota}_{t-1}$",
  "treat_2015"       = "$\\text{Quota}_{t-1}$",
  "(Intercept)"      = "Intercept",
  "dist_samiti_2010" = "(District, Samiti)",
  "dist_samiti_2015" = "(District, Samiti)",
  "dist_samiti_2020" = "(District, Samiti)",
  "dist_block_2010"  = "(District, Block)",
  "dist_block_2015"  = "(District, Block)",
  "dist_block_2021"  = "(District, Block)"
)

aer_etable(
  all_models,
  file = here("tabs/treatment_rotation.tex"),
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
  notes = "$^{***}$p$<$0.01; $^{**}$p$<$0.05; $^{*}$p$<$0.1. Outcome: quota status in election $t$. Treatment: quota status in election $t-1$. Sample includes all GPs (not restricted to open seats). A negative coefficient indicates that previously reserved GPs are less likely to be reserved again. Standard errors clustered by district-samiti (Rajasthan) or district-block (UP).",
  dict  = dict_rotation
)

message("Wrote tabs/treatment_rotation.tex")
