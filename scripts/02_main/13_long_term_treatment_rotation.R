# 13_long_term_treatment_rotation.R
# Treatment rotation regressions on the 4-wave balanced panels (all GPs
# observed in 2005, 2010, 2015, and 2020/2021): tests whether quota status in
# t-1 predicts quota status in t.
#
# Output: tabs/long_term_treatment_rotation.tex (Table B2)

library(dplyr)
library(purrr)
library(arrow)
library(fixest)
library(cli)
library(here)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/utils.R"))

# 1. Fit No-FE and Block-FE rotation pairs on the 4-wave panels ----------------

fit_rotation_pair <- function(panel_df, label, prev_yr, next_yr, block_prefix) {
  outcome  <- paste0("treat_", next_yr)
  treat    <- paste0("treat_", prev_yr)
  block    <- paste0(block_prefix, next_yr)
  vcov_fml <- as.formula(paste0("~", block))

  m_nofe <- feols(
    as.formula(paste(outcome, "~", treat)),
    data     = panel_df,
    vcov     = vcov_fml,
    fixef.rm = "none",
    ssc      = MODEL_SSC
  )
  m_fe <- feols(
    as.formula(paste(outcome, "~", treat, "|", block)),
    data     = panel_df,
    vcov     = vcov_fml,
    fixef.rm = "none",
    ssc      = MODEL_SSC
  )

  cli_inform(
    "{label} (4-way): N = {format(nobs(m_fe), big.mark = ',')} | No FE = {sprintf('%+.1f', 100 * coef(m_nofe)[[treat]])} pp | FE = {sprintf('%+.1f', 100 * coef(m_fe)[[treat]])} pp"
  )

  list(nofe = m_nofe, fe = m_fe)
}

raj_05_20 <- read_parquet(election_panel_path("raj", "raj_05_20.parquet"))
up_05_21  <- read_parquet(here("data/up/up_05_21.parquet"))

transitions <- list(
  list(df = raj_05_20, label = "Raj 05->10", prev = 2005L, next_yr = 2010L, block = "dist_samiti_"),
  list(df = raj_05_20, label = "Raj 10->15", prev = 2010L, next_yr = 2015L, block = "dist_samiti_"),
  list(df = raj_05_20, label = "Raj 15->20", prev = 2015L, next_yr = 2020L, block = "dist_samiti_"),
  list(df = up_05_21,  label = "UP  05->10", prev = 2005L, next_yr = 2010L, block = "dist_block_"),
  list(df = up_05_21,  label = "UP  10->15", prev = 2010L, next_yr = 2015L, block = "dist_block_"),
  list(df = up_05_21,  label = "UP  15->21", prev = 2015L, next_yr = 2021L, block = "dist_block_")
)

cli_h1("Long-term 4-way panel treatment rotation")
all_models <- transitions |>
  map(\(tr) fit_rotation_pair(tr$df, tr$label, tr$prev, tr$next_yr, tr$block)) |>
  list_flatten()

# 2. Export combined 4-way rotation table (Table B2) ---------------------------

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

notes_text <- paste0(
  "$^{***}$p$<$0.01; $^{**}$p$<$0.05; $^{*}$p$<$0.1. ",
  "Outcome: quota status in election $t$. Treatment: quota status in election $t-1$. ",
  "Sample includes GPs present in all four election years (4-way panel). ",
  "A negative coefficient indicates that previously reserved GPs are less likely to be reserved again. ",
  "Standard errors clustered by district-samiti (Rajasthan) or district-block (UP)."
)

aer_etable(
  all_models,
  file = here("tabs/long_term_treatment_rotation.tex"),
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
  notes = notes_text,
  dict  = dict_rotation
)

cli_alert_success("Wrote {.path tabs/long_term_treatment_rotation.tex}")
