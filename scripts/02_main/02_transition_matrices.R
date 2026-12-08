# 02_transition_matrices.R
# Pairwise 2x2 quota transition matrices and chi-squared independence tests
# across all four election cycles in Rajasthan and Uttar Pradesh.

library(arrow)
library(dplyr)
library(purrr)
library(kableExtra)
library(here)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/utils.R"))

write_chi_sq_table <- function(panel, years, caption, label, out_file) {
  pairs <- list(
    c(years[1], years[2]), c(years[2], years[3]), c(years[3], years[4]),
    c(years[1], years[3]), c(years[1], years[4]), c(years[2], years[4])
  )
  names(pairs) <- map_chr(pairs, \(yr) paste(yr, collapse = "-"))

  chi_results <- imap(pairs, \(yr, name) {
    from_col <- sym(paste0("treat_", yr[1]))
    to_col <- sym(paste0("treat_", yr[2]))
    mat <- make_transition_matrix(panel, !!from_col, !!to_col)
    broom::tidy(chisq.test(mat)) |>
      mutate(Comparison = name)
  }) |>
    list_rbind() |>
    select(Comparison, statistic, p.value)

  chi_results |>
    mutate(
      statistic = format_number(statistic, 2),
      p.value = format_p_value(p.value, latex = FALSE)
    ) |>
    knitr::kable(
      format = "latex",
      booktabs = TRUE,
      col.names = c("Comparison", "Chi-Squared", "P-Value"),
      caption = caption,
      label = label
    ) |>
    kableExtra::kable_styling(latex_options = c("hold_position"), font_size = 8) |>
    save_kable(here("tabs", out_file))

  invisible(chi_results)
}

raj_panel <- read_parquet(election_panel_path("raj", "raj_05_20.parquet"))
write_chi_sq_table(
  panel = raj_panel,
  years = c(2005L, 2010L, 2015L, 2020L),
  caption = "Tests of Independence between Successive Reservation Assignments (Rajasthan)",
  label = "chi_sq_raj",
  out_file = "reserved_or_not_chi_sq_raj.tex"
)

up_panel <- read_parquet(election_panel_path("up", "up_05_21.parquet"))
write_chi_sq_table(
  panel = up_panel,
  years = c(2005L, 2010L, 2015L, 2021L),
  caption = "Tests of Independence between Successive Reservation Assignments (UP)",
  label = "chi_sq_up",
  out_file = "up_chi_squared_results.tex"
)
