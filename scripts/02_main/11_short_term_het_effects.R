# 11_short_term_het_effects.R
# Heterogeneity of next-election quota persistence by local development
# (proximity to nearest town, infrastructure, female literacy), comparing
# mean vs. minimum village-to-town distance across all six SHRUG-matched panels.
#
# Output: tabs/heterogeneity_distance_sensitivity.tex (Table H3)

library(dplyr)
library(tidyr)
library(purrr)
library(broom)
library(arrow)
library(fixest)
library(knitr)
library(cli)
library(here)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/utils.R"))

# 1. Moderator construction ----------------------------------------------------

add_het_vars <- function(df) {
  df |>
    mutate(
      near_town = if_else(pc01_vd_dist_town <= median(pc01_vd_dist_town, na.rm = TRUE), 1, 0),
      infra_index = rowSums(
        across(
          c(pc01_vd_edu_fac, pc01_vd_medi_fac, pc01_vd_power_supl, pc01_vd_bank_fac),
          as.numeric
        ),
        na.rm = FALSE
      ),
      high_infra = if_else(infra_index > median(infra_index, na.rm = TRUE), 1, 0),
      female_lit_rate = if_else(
        pc01_pca_tot_f > pc01_pca_f_06 &
          pc01_pca_f_lit >= 0 &
          pc01_pca_f_lit <= pc01_pca_tot_f - pc01_pca_f_06,
        pc01_pca_f_lit / (pc01_pca_tot_f - pc01_pca_f_06),
        NA_real_
      ),
      high_f_literacy = if_else(female_lit_rate > median(female_lit_rate, na.rm = TRUE), 1, 0)
    )
}

# 2. Fit mean- vs. minimum-distance interaction models -------------------------

fit_panel_heterogeneity <- function(state, period) {
  years     <- paste0("20", strsplit(period, "_")[[1]])
  outcome   <- paste0("female_winner_", years[2])
  treatment <- paste0("treat_", years[1])
  current   <- paste0("treat_", years[2])
  block     <- paste0(if (state == "raj") "dist_samiti_" else "dist_block_", years[2])
  label     <- sprintf("%s %s->%s", if (state == "raj") "Raj" else "UP ", substr(years[1], 3, 4), substr(years[2], 3, 4))

  raw <- read_parquet(here("data", state, paste0("shrug_gp_", state, "_", period, "_block.parquet")))
  fml <- as.formula(paste(outcome, "~", treatment, "* (near_town + high_infra + high_f_literacy) |", block))
  req <- c(outcome, treatment, block, "near_town", "high_infra", "high_f_literacy")

  map(c("mean", "minimum"), \(distance) {
    df <- raw
    if (distance == "minimum") df$pc01_vd_dist_town <- df$pc01_vd_dist_town_min

    open_df <- add_het_vars(df) |>
      filter(.data[[current]] == 0)

    usable <- open_df |>
      drop_na(all_of(req))

    mod <- feols(
      fml,
      data     = usable,
      vcov     = as.formula(paste0("~", block)),
      ssc      = MODEL_SSC,
      fixef.rm = "none",
      notes    = FALSE
    )

    cli_inform(
      "{label} ({distance} dist): N = {format(nobs(mod), big.mark = ',')} / {format(nrow(open_df), big.mark = ',')} open (missing infra = {sum(is.na(open_df$high_infra))})"
    )

    tidy(mod, conf.int = TRUE) |>
      mutate(state = state, panel = period, distance = distance, n = nobs(mod))
  }) |>
    list_rbind()
}

panels <- list(
  list(state = "raj", period = "05_10"),
  list(state = "raj", period = "10_15"),
  list(state = "raj", period = "15_20"),
  list(state = "up",  period = "05_10"),
  list(state = "up",  period = "10_15"),
  list(state = "up",  period = "15_21")
)

cli_h1("Short-term heterogeneity by local development (mean vs. minimum town distance)")
distance_stats <- panels |>
  map(\(p) fit_panel_heterogeneity(p$state, p$period)) |>
  list_rbind()

# 3. Export Table H3 -----------------------------------------------------------

distance_stats |>
  filter(grepl(":", term)) |>
  mutate(
    State = recode(state, raj = "Rajasthan", up = "Uttar Pradesh"),
    Elections = vapply(
      strsplit(panel, "_"),
      \(years) paste0("20", years, collapse = "--"),
      character(1)
    ),
    Characteristic = recode(
      sub(".*:", "", term),
      near_town       = "Near town",
      high_infra      = "High infrastructure",
      high_f_literacy = "High female literacy"
    ),
    value = paste0(
      format_number(100 * estimate),
      " [", format_number(100 * conf.low),
      ", ", format_number(100 * conf.high), "]"
    )
  ) |>
  select(State, Elections, Characteristic, distance, value) |>
  pivot_wider(names_from = distance, values_from = value) |>
  kable(
    format    = "latex",
    booktabs  = TRUE,
    align     = c("l", "l", "l", "r", "r"),
    col.names = c("State", "Elections", "Characteristic", "Mean distance", "Minimum distance")
  ) |>
  as.character() |>
  writeLines(here("tabs/heterogeneity_distance_sensitivity.tex"))

cli_alert_success("Wrote {.path tabs/heterogeneity_distance_sensitivity.tex}")
