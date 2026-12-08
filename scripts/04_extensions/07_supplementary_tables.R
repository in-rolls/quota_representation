# 07_supplementary_tables.R
# Assembles Appendix M supplementary rural and municipal council estimates into
# one clean two-panel summary table plus the Mumbai later-transition macro.
#
# Outputs:
#   - tabs/supplementary_elections.tex
#   - tabs/mumbai_later_estimate.tex

library(dplyr)
library(readr)
library(arrow)
library(tidyr)
library(kableExtra)
library(cli)
library(here)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/binary_contrast.R"))

# 1. Load supplementary rural state estimates ----------------------------------

cli_h1("Supplementary rural and municipal election table")

read_fits <- function(state) {
  read_csv(here("data/results", paste0(state, "_inference.csv")), show_col_types = FALSE) |>
    filter(variance == "cluster")
}

rural <- bind_rows(
  read_fits("haryana")     |> filter(sample == "full", fixed_effects) |> mutate(state = "Haryana"),
  read_fits("uttarakhand") |> filter(specification == "Block FE")     |> mutate(state = "Uttarakhand"),
  read_fits("jharkhand")   |> filter(period == "All seats", specification == "Block FE")  |> mutate(state = "Jharkhand", period = "2015-2022"),
  read_fits("telangana")   |> filter(period == "All seats", specification == "Mandal FE") |> mutate(state = "Telangana", period = "2019-2025")
) |>
  transmute(state, period, n, estimate, low = bootstrap_low, high = bootstrap_high) |>
  arrange(factor(state, levels = c("Haryana", "Uttarakhand", "Jharkhand", "Telangana")), period)

haridwar <- read_csv(here("data/results/uttarakhand_haridwar_sign_test.csv"), show_col_types = FALSE) |>
  filter(null == 0)

district_row <- rural$state == "Uttarakhand" & rural$period == haridwar$period
stopifnot(
  nrow(haridwar) == 1L,
  sum(district_row) == 1L,
  abs(rural$estimate[district_row] - haridwar$estimate) < 1e-10,
  haridwar$conf_low == -Inf,
  haridwar$conf_high == Inf
)
rural$low[district_row]  <- haridwar$conf_low
rural$high[district_row] <- haridwar$conf_high

# 2. Compute municipal council comparisons (Mumbai 2007-12, Kolkata 2010-15) ---

ward_comparison <- function(city, file, prior, later) {
  wards <- read_parquet(here("data/cities", file)) |>
    filter(.data[[paste0("treat_", later)]] == 0) |>
    transmute(
      female      = .data[[paste0("female_winner_", later)]],
      prior_quota = .data[[paste0("treat_", prior)]]
    ) |>
    drop_na()

  appendix_binary(wards, city) |>
    transmute(
      state    = setting,
      period   = paste(prior, later, sep = "-"),
      n        = n,
      estimate = estimate,
      low      = conf_low,
      high     = conf_high
    )
}

wards <- bind_rows(
  ward_comparison("Mumbai",  "mum_07_12.parquet", 2007L, 2012L),
  ward_comparison("Kolkata", "kol_10_15.parquet", 2010L, 2015L)
)

stopifnot(
  setequal(rural$period[rural$state == "Haryana"], c("2000-2005", "2005-2010", "2010-2016")),
  !anyDuplicated(rural[c("state", "period")]),
  nrow(rural) == 8L,
  identical(wards$n, c(113L, 91L)),
  all(is.finite(rural$low) & is.finite(rural$high) |
        (rural$state == "Uttarakhand" & rural$period == "2010-2015"))
)

rural <- rural |>
  mutate(state = if_else(state == "Uttarakhand" & period == "2010-2015", "Uttarakhand (Haridwar)", state))

# 3. Export table and macro ----------------------------------------------------

format_panel <- function(d) {
  d |>
    transmute(
      Setting           = state,
      Elections         = sub("-", "--", period),
      `Open seats`      = format(n, big.mark = ",", trim = TRUE),
      `Difference (pp)` = sprintf("$%.1f$", 100 * estimate),
      `95\\% interval`  = if_else(
        is.finite(low) & is.finite(high),
        sprintf("$[%.2f, %.2f]$", 100 * low, 100 * high),
        "Unbounded"
      )
    )
}

display_tbl <- bind_rows(format_panel(rural), format_panel(wards))

tex <- display_tbl |>
  kbl(
    format   = "latex",
    booktabs = TRUE,
    escape   = FALSE,
    linesep  = "",
    align    = "llrrr"
  ) |>
  pack_rows(
    index = c(
      "Village council heads" = nrow(rural),
      "Municipal councilors"  = nrow(wards)
    ),
    italic = TRUE,
    bold   = FALSE,
    indent = FALSE
  )

writeLines(trimws(strsplit(as.character(tex), "\n")[[1]], which = "right"), here("tabs/supplementary_elections.tex"))
writeLines(
  sprintf("\\newcommand{\\appMumbaiLaterEstimate}{%.1f}", 100 * wards$estimate[wards$state == "Mumbai"]),
  here("tabs/mumbai_later_estimate.tex")
)

cli_alert_success("Wrote {.path tabs/supplementary_elections.tex} and {.path tabs/mumbai_later_estimate.tex}")
