# 04_balance_electoral.R
# Balance tests on prior electoral characteristics across all consecutive
# election transitions in Rajasthan and Uttar Pradesh (full electoral panels,
# without SHRUG filtering).
#
# Output: tabs/balance_electoral.tex (Table B5)

library(dplyr)
library(purrr)
library(tibble)
library(arrow)
library(kableExtra)
library(here)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/utils.R"))

# 1. Helpers -------------------------------------------------------------------

fmt <- function(x, digits = 1L) {
  ifelse(is.na(x), "--", sprintf(paste0("%.", digits, "f"), x))
}

fmt_int <- function(x) {
  format(as.integer(x), big.mark = ",")
}

compute_balance_row <- function(data, var, treat_var) {
  if (!var %in% names(data)) {
    return(list(quota = NA_real_, open = NA_real_, p = NA_real_, n = 0L))
  }

  clean <- data |>
    filter(!is.na(.data[[var]]), !is.na(.data[[treat_var]]))

  if (nrow(clean) < 10L) {
    return(list(quota = NA_real_, open = NA_real_, p = NA_real_, n = 0L))
  }

  means <- tapply(clean[[var]], clean[[treat_var]], mean, na.rm = TRUE)
  p_val <- tryCatch(
    t.test(clean[[var]] ~ clean[[treat_var]])$p.value,
    error = \(e) NA_real_
  )

  list(
    quota = unname(means["1"]),
    open  = unname(means["0"]),
    p     = p_val,
    n     = nrow(clean)
  )
}

compute_panel_balance <- function(data, prev_yr, treat_yr, sc_st_col) {
  treat_var <- paste0("treat_", treat_yr)
  list(
    n_quota       = sum(data[[treat_var]] == 1, na.rm = TRUE),
    n_open        = sum(data[[treat_var]] == 0, na.rm = TRUE),
    female_winner = compute_balance_row(data, paste0("female_winner_", prev_yr), treat_var),
    obc           = compute_balance_row(data, paste0("obc_", prev_yr), treat_var),
    sc_st         = compute_balance_row(data, sc_st_col, treat_var)
  )
}

build_state_panel <- function(bal_list) {
  metrics <- c(
    female_winner = "Prior female winner",
    obc           = "OBC reservation",
    sc_st         = "SC/ST reservation"
  )

  period_cols <- bal_list |>
    unname() |>
    imap(\(b, idx) {
      tibble(
        !!paste0("q_", idx) := c(map_chr(names(metrics), \(m) fmt(100 * b[[m]]$quota)), fmt_int(b$n_quota)),
        !!paste0("o_", idx) := c(map_chr(names(metrics), \(m) fmt(100 * b[[m]]$open)),  fmt_int(b$n_open)),
        !!paste0("p_", idx) := c(map_chr(names(metrics), \(m) format_p_value(b[[m]]$p)), "")
      )
    }) |>
    list_cbind()

  bind_cols(
    tibble(Variable = c(unname(metrics), "GPs")),
    period_cols
  )
}

# 2. Load panels and compute balance -------------------------------------------

raj_specs <- list(
  "05_10" = list(file = "raj_05_10.parquet", prev = 2005L, treat = 2010L),
  "10_15" = list(file = "raj_10_15.parquet", prev = 2010L, treat = 2015L),
  "15_20" = list(file = "raj_15_20.parquet", prev = 2015L, treat = 2020L)
)

raj_bal <- map(raj_specs, \(s) {
  sc_col <- paste0("sc_", s$prev)
  st_col <- paste0("st_", s$prev)
  df <- read_parquet(election_panel_path("raj", s$file)) |>
    mutate(sc_st_prev = .data[[sc_col]] | .data[[st_col]])
  compute_panel_balance(df, s$prev, s$treat, "sc_st_prev")
})

up_specs <- list(
  "05_10" = list(file = "up_05_10.parquet", prev = 2005L, treat = 2010L),
  "10_15" = list(file = "up_10_15.parquet", prev = 2010L, treat = 2015L),
  "15_21" = list(file = "up_15_21.parquet", prev = 2015L, treat = 2021L)
)

up_bal <- map(up_specs, \(s) {
  df <- read_parquet(here("data/up", s$file))
  compute_panel_balance(df, s$prev, s$treat, paste0("dalit_", s$prev))
})

# 3. Export combined electoral balance table (Table B5) ------------------------

display_tbl <- bind_rows(
  build_state_panel(raj_bal),
  build_state_panel(up_bal)
)

notes_text <- paste0(
  "Balance tests for quota assignment on prior electoral characteristics across all election transitions ",
  "(full electoral panels, not SHRUG-filtered). ",
  "Quota = GPs reserved for women in the later year; Open = GPs not reserved. ",
  "Prior female winner = percentage with a female sarpanch/pradhan in the prior election ",
  "(observed $N$ where lower than panel $N$: Rajasthan 2010--2015 = ", fmt_int(raj_bal[["10_15"]]$female_winner$n),
  "; UP 2005--2010 = ", fmt_int(up_bal[["05_10"]]$female_winner$n),
  ", 2010--2015 = ", fmt_int(up_bal[["10_15"]]$female_winner$n), "). ",
  "Quota and open columns report percentages; $p$-values are from Welch two-sample $t$-tests."
)

display_tbl |>
  kbl(
    format    = "latex",
    booktabs  = TRUE,
    escape    = FALSE,
    linesep   = "",
    align     = "lrrrrrrrrr",
    col.names = c("Variable", rep(c("Quota", "Open", "$p$"), 3L))
  ) |>
  add_header_above(
    c(
      " "                          = 1L,
      "2005$\\\\rightarrow$2010"   = 3L,
      "2010$\\\\rightarrow$2015"   = 3L,
      "2015$\\\\rightarrow$2020/21" = 3L
    ),
    escape = FALSE
  ) |>
  pack_rows(
    index = c(
      "Panel A: Rajasthan (final transition 2015--2020)"     = 4L,
      "Panel B: Uttar Pradesh (final transition 2015--2021)" = 4L
    ),
    italic = TRUE,
    bold   = FALSE,
    indent = FALSE
  ) |>
  row_spec(c(3L, 7L), hline_after = TRUE) |>
  footnote(
    general           = notes_text,
    general_title     = "Notes:",
    threeparttable    = TRUE,
    footnote_as_chunk = TRUE,
    escape            = FALSE
  ) |>
  save_kable(here("tabs/balance_electoral.tex"))

message("Wrote tabs/balance_electoral.tex")
