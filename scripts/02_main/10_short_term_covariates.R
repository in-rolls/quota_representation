# 10_short_term_covariates.R
# Covariate-adjusted short-term regressions, open-sample Census balance tests,
# and allocation-unit (treatment-block and caste-stratum) sensitivity checks
# across all six SHRUG-matched panels.
#
# Outputs:
#   - tabs/short_term_sample_comparisons.tex
#   - tabs/open_sample_balance.tex
#   - tabs/short_term_allocation_checks.tex
#   - data/results/short_term_covariate_estimates.csv
#   - data/results/short_term_sample_comparisons.csv
#   - data/results/open_sample_balance.csv
#   - data/results/short_term_allocation_checks.csv

library(dplyr)
library(tidyr)
library(purrr)
library(readr)
library(tibble)
library(broom)
library(arrow)
library(fixest)
library(kableExtra)
library(cli)
library(here)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/utils.R"))

COVARIATES <- c("log_pop", "sc_share", "lit_share", "female_share", "infra_index")

# 1. Data preparation helpers --------------------------------------------------

add_shrug_covariates <- function(df) {
  df |>
    mutate(
      log_pop      = log(pc01_pca_tot_p + 1),
      sc_share     = if_else(pc01_pca_tot_p > 0, pc01_pca_p_sc / pc01_pca_tot_p, NA_real_),
      lit_share    = if_else(pc01_pca_tot_p > 0, pc01_pca_p_lit / pc01_pca_tot_p, NA_real_),
      female_share = if_else(pc01_pca_tot_p > 0, pc01_pca_tot_f / pc01_pca_tot_p, NA_real_),
      infra_index  = rowSums(
        across(
          c(pc01_vd_edu_fac, pc01_vd_medi_fac, pc01_vd_power_supl, pc01_vd_bank_fac),
          as.numeric
        ),
        na.rm = FALSE
      )
    )
}

panel_spec <- function(state, period) {
  years        <- paste0("20", strsplit(period, "_")[[1]])
  block_prefix <- if (state == "raj") "dist_samiti_" else "dist_block_"
  caste_prefix <- if (state == "raj") "caste_category_" else "reservation_class_"

  list(
    state          = state,
    period         = period,
    label          = sprintf("%s %s->%s", if (state == "raj") "Raj" else "UP ", substr(years[1], 3, 4), substr(years[2], 3, 4)),
    path           = here("data", state, paste0("shrug_gp_", state, "_", period, "_block.parquet")),
    prev_yr        = years[1],
    next_yr        = years[2],
    treatment      = paste0("treat_", years[1]),
    current        = paste0("treat_", years[2]),
    outcome        = paste0("female_winner_", years[2]),
    block          = paste0(block_prefix, years[2]),
    baseline_block = paste0(block_prefix, years[1]),
    caste          = paste0(caste_prefix, years[1])
  )
}

load_open_panel <- function(spec) {
  df <- read_parquet(spec$path) |>
    add_shrug_covariates() |>
    filter(.data[[spec$current]] == 0)

  if (spec$state == "raj") {
    dist_prev   <- df[[paste0("district_std_", spec$prev_yr)]]
    samiti_prev <- df[[paste0("samiti_std_", spec$prev_yr)]]
    df[[spec$baseline_block]] <- if_else(
      is.na(dist_prev) | is.na(samiti_prev),
      NA_character_,
      paste(dist_prev, samiti_prev, sep = "::")
    )
  }

  df
}

# 2. Estimation helpers --------------------------------------------------------

fit_feols <- function(formula, data, cluster_var) {
  feols(
    formula,
    data     = data,
    vcov     = as.formula(paste0("~", cluster_var)),
    ssc      = MODEL_SSC,
    fixef.rm = "none",
    notes    = FALSE
  )
}

tidy_treatment <- function(fits, spec) {
  imap(fits, \(mod, spec_name) {
    tidy(mod, conf.int = TRUE) |>
      filter(term == spec$treatment) |>
      mutate(
        state         = spec$state,
        period        = spec$period,
        specification = spec_name,
        n             = nobs(mod)
      )
  }) |>
    list_rbind()
}

run_panel_checks <- function(spec) {
  open_df  <- load_open_panel(spec)
  complete <- open_df |>
    drop_na(all_of(c(spec$outcome, spec$treatment, spec$block, COVARIATES)))

  cov_rhs      <- paste(COVARIATES, collapse = " + ")
  fml_plain    <- as.formula(paste(spec$outcome, "~", spec$treatment, "|", spec$block))
  fml_adj_nofe <- as.formula(paste(spec$outcome, "~", spec$treatment, "+", cov_rhs))
  fml_adj_fe   <- as.formula(paste(spec$outcome, "~", spec$treatment, "+", cov_rhs, "|", spec$block))

  # Covariate-adjusted No-FE and Block-FE models (for short_term_covariate_estimates.csv)
  mod_adj_nofe <- fit_feols(fml_adj_nofe, open_df,  spec$block)
  mod_adj_fe   <- fit_feols(fml_adj_fe,   complete, spec$block)

  # Full vs Census-complete vs Census-adjusted comparison
  sample_fits <- list(
    full     = fit_feols(fml_plain, open_df,  spec$block),
    common   = fit_feols(fml_plain, complete, spec$block),
    adjusted = mod_adj_fe
  )
  stopifnot(nobs(sample_fits$common) == nobs(sample_fits$adjusted))

  # Open-sample joint balance Wald test on the 5 Census covariates
  joint_mod <- fit_feols(
    as.formula(paste(spec$treatment, "~", cov_rhs, "|", spec$block)),
    complete,
    spec$block
  )
  balance_row <- tibble(
    state   = spec$state,
    period  = spec$period,
    n       = nobs(joint_mod),
    blocks  = n_distinct(complete[[spec$block]]),
    joint_p = wald(joint_mod, keep = COVARIATES, print = FALSE)$p
  )

  # Allocation-unit sensitivity (outcome block vs treatment block vs block x caste)
  alloc_df <- open_df |>
    drop_na(all_of(c(spec$outcome, spec$treatment, spec$block, spec$baseline_block, spec$caste))) |>
    mutate(
      allocation_group = interaction(.data[[spec$baseline_block]], .data[[spec$caste]], drop = TRUE)
    )

  alloc_fits <- list(
    outcome_block         = fit_feols(fml_plain, alloc_df, spec$block),
    treatment_block       = fit_feols(as.formula(paste(spec$outcome, "~", spec$treatment, "|", spec$baseline_block)), alloc_df, spec$baseline_block),
    treatment_block_caste = fit_feols(as.formula(paste(spec$outcome, "~", spec$treatment, "| allocation_group")),     alloc_df, spec$baseline_block)
  )

  cli_inform(
    "{spec$label}: Census N = {format(balance_row$n, big.mark = ',')} | common = {sprintf('%+.1f', 100 * coef(sample_fits$common)[[spec$treatment]])} pp -> adj = {sprintf('%+.1f', 100 * coef(mod_adj_fe)[[spec$treatment]])} pp | balance p = {sprintf('%.3f', balance_row$joint_p)}"
  )

  list(
    covariate_models  = list(mod_adj_nofe, mod_adj_fe),
    sample_comparison = tidy_treatment(sample_fits, spec),
    open_balance      = balance_row,
    allocation_check  = tidy_treatment(alloc_fits, spec)
  )
}

# 3. Run checks across all six panels ------------------------------------------

specs <- list(
  panel_spec("raj", "05_10"),
  panel_spec("raj", "10_15"),
  panel_spec("raj", "15_20"),
  panel_spec("up",  "05_10"),
  panel_spec("up",  "10_15"),
  panel_spec("up",  "15_21")
)

cli_h1("Short-term covariate, open-sample balance, and allocation checks")
panel_results <- map(specs, run_panel_checks)

all_cov_models     <- panel_results |> map("covariate_models") |> list_flatten()
sample_comparisons <- panel_results |> map("sample_comparison") |> list_rbind()
open_balance       <- panel_results |> map("open_balance") |> list_rbind()
allocation_checks  <- panel_results |> map("allocation_check") |> list_rbind()

# 4. Write CSV outputs ---------------------------------------------------------

cov_estimates <- imap(all_cov_models, \(mod, idx) {
  tidy(mod, conf.int = TRUE) |>
    mutate(model = idx, n = nobs(mod))
}) |>
  list_rbind()

write_csv(cov_estimates,      here("data/results/short_term_covariate_estimates.csv"))
write_csv(sample_comparisons, here("data/results/short_term_sample_comparisons.csv"))
write_csv(open_balance,       here("data/results/open_sample_balance.csv"))
write_csv(allocation_checks,  here("data/results/short_term_allocation_checks.csv"))

# 5. Export LaTeX tables -------------------------------------------------------

format_estimate <- function(estimate, low, high) {
  sprintf("%.1f [%.1f, %.1f]", 100 * estimate, 100 * low, 100 * high)
}

write_check_table <- function(rows, filename, headers) {
  table <- knitr::kable(
    rows,
    format    = "latex",
    booktabs  = TRUE,
    escape    = FALSE,
    col.names = headers,
    align     = paste0("l", strrep("r", ncol(rows) - 1L))
  ) |>
    pack_rows("Rajasthan", 1L, 3L) |>
    pack_rows("Uttar Pradesh", 4L, 6L)

  writeLines(table, here("tabs", filename))
  cli_alert_success("Wrote {.path tabs/{filename}}")
}

sample_table <- sample_comparisons |>
  mutate(
    value = paste0(
      "\\shortstack{",
      format_estimate(estimate, conf.low, conf.high),
      "\\\\$N=", format(n, big.mark = ",", trim = TRUE), "$}"
    )
  ) |>
  select(state, period, specification, value) |>
  pivot_wider(names_from = specification, values_from = value) |>
  mutate(elections = gsub("_", "--20", paste0("20", period))) |>
  select(elections, full, common, adjusted)

write_check_table(
  sample_table,
  "short_term_sample_comparisons.tex",
  c("Elections", "Full sample", "Census sample", "Census sample, adjusted")
)

allocation_table <- allocation_checks |>
  mutate(value = format_estimate(estimate, conf.low, conf.high)) |>
  select(state, period, n, specification, value) |>
  pivot_wider(names_from = specification, values_from = value) |>
  mutate(
    elections = gsub("_", "--20", paste0("20", period)),
    n         = format(n, big.mark = ",", trim = TRUE)
  ) |>
  select(elections, n, outcome_block, treatment_block, treatment_block_caste)

write_check_table(
  allocation_table,
  "short_term_allocation_checks.tex",
  c("Elections", "$N$", "Outcome block", "Treatment block", "Block $\\times$ caste")
)

balance_table <- open_balance |>
  mutate(
    elections = gsub("_", "--20", paste0("20", period)),
    n         = format(n, big.mark = ",", trim = TRUE),
    joint_p   = format_p_value(joint_p)
  ) |>
  select(elections, n, blocks, joint_p)

write_check_table(
  balance_table,
  "open_sample_balance.tex",
  c("Elections", "$N$", "Blocks", "Joint $p$-value")
)
