# 01_descriptive_tables.R
# Compute Rajasthan and UP election-year coverage counts and next-election
# analysis sample summaries, and export tabs/gp_summary.tex and
# tabs/next_election_samples.tex.

library(here)
library(readr)
library(arrow)
library(dplyr)
library(purrr)
library(kableExtra)

source(here("scripts/lib/utils.R"))
source(here("scripts/lib/config.R"))
source(here("scripts/lib/pooled.R"))

# -----------------------------------------------------------------------------
# 1. Election-year coverage (Rajasthan 2005-2020, UP 2005-2021)
# -----------------------------------------------------------------------------

# A Rajasthan 2020-cycle seat is a general-election contest (2020-2022) or one
# of the four roster seats with no contest.
raj_seats <- pooled_heads(
  "rajasthan",
  extras = c("gram_panchayat_standardized", "source_record_id"),
  path = manuscript_pooled_path
) |>
  filter(year <= 2022L) |>
  mutate(
    cycle = coalesce(
      as.integer(sub("^source_([0-9]{4}):.*$", "\\1", source_record_id)),
      if_else(election_type == "General Election", 2020L, NA_integer_)
    ),
    gp_std = coalesce(gram_panchayat_standardized, gram_panchayat)
  ) |>
  filter(!is.na(cycle))

stopifnot(identical(as.integer(table(raj_seats$cycle)), c(9178L, 9166L, 9862L, 11314L)))

clean_identity <- function(x) {
  value <- stringr::str_to_lower(stringr::str_squish(stringi::stri_trans_nfc(as.character(x))))
  dplyr::na_if(value, "")
}

election_coverage <- function(data, state, year, district, block, gp, reservation) {
  records <- tibble(
    district = clean_identity(data[[district]]),
    block = clean_identity(data[[block]]),
    gp = clean_identity(data[[gp]]),
    reservation = reservation
  )
  stopifnot(all(is.na(records$reservation) | records$reservation %in% 0:1))

  identified <- records |>
    filter(if_all(c(district, block, gp), \(x) !is.na(x)))

  offices <- identified |>
    summarise(
      reservation_conflict = n_distinct(reservation, na.rm = TRUE) > 1L,
      reservation = if (n_distinct(reservation, na.rm = TRUE) == 1L) {
        unique(reservation[!is.na(reservation)])
      } else {
        NA_integer_
      },
      .by = c(district, block, gp)
    )

  tibble(
    state,
    year,
    source_records = nrow(records),
    identified_gps = nrow(offices),
    missing_identity_records = nrow(records) - nrow(identified),
    duplicate_identity_records = nrow(identified) - nrow(offices),
    blocks = nrow(distinct(filter(records, !is.na(district), !is.na(block)), district, block)),
    districts = n_distinct(records$district, na.rm = TRUE),
    known_reservation_gps = sum(!is.na(offices$reservation)),
    quota_gps = sum(offices$reservation == 1L, na.rm = TRUE),
    conflicting_reservation_gps = sum(offices$reservation_conflict),
    quota_share = mean(offices$reservation, na.rm = TRUE)
  )
}

raj_coverage <- map(c(2005L, 2010L, 2015L, 2020L), \(yr) {
  data <- filter(raj_seats, cycle == yr)
  election_coverage(data, "Rajasthan", yr, "district", "block", "gp_std", data$reserved_woman)
}) |>
  list_rbind()

up_records <- read_up_election_records()

up_coverage <- map(c(2005L, 2010L, 2015L, 2021L), \(yr) {
  data <- filter(up_records, election_year == yr)
  gp_id <- if (yr == 2021L) {
    if_else(
      is.na(data$gp_number_raw) | is.na(data$gp_name_hindi),
      NA_character_,
      paste(data$gp_number_raw, "-", data$gp_name_hindi)
    )
  } else {
    data$gp_name_hindi
  }
  data$gp_identity <- gp_id
  election_coverage(
    data, "Uttar Pradesh", yr,
    "district_name_hindi", "block_name_hindi", "gp_identity", data$reserved_woman
  )
}) |>
  list_rbind()

write_csv(bind_rows(raj_coverage, up_coverage), here("data/results/election_coverage.csv"))

# -----------------------------------------------------------------------------
# 2. Table: Summary of Gram Panchayats by election year (tabs/gp_summary.tex)
# -----------------------------------------------------------------------------

format_state_panel <- function(cov) {
  tibble(
    Metric = c("Identified GPs", "Blocks", "Districts", "Women reserved (\\%)"),
    Y2005 = c(format(cov$identified_gps[1], big.mark = ","), cov$blocks[1], cov$districts[1], round(100 * cov$quota_share[1], 1)),
    Y2010 = c(format(cov$identified_gps[2], big.mark = ","), cov$blocks[2], cov$districts[2], round(100 * cov$quota_share[2], 1)),
    Y2015 = c(format(cov$identified_gps[3], big.mark = ","), cov$blocks[3], cov$districts[3], round(100 * cov$quota_share[3], 1)),
    Y2020 = c(format(cov$identified_gps[4], big.mark = ","), cov$blocks[4], cov$districts[4], round(100 * cov$quota_share[4], 1))
  )
}

gp_summary_df <- bind_rows(
  format_state_panel(raj_coverage),
  format_state_panel(up_coverage)
)

gp_summary_table <- kbl(
  gp_summary_df,
  format = "latex",
  booktabs = TRUE,
  col.names = c("", "2005", "2010", "2015", "2020/2021"),
  caption = "Summary of Gram Panchayats by Election Year",
  label = "gp_summary_combined",
  align = c("l", "r", "r", "r", "r"),
  escape = FALSE
) |>
  kable_styling(latex_options = "hold_position", font_size = 8) |>
  pack_rows("Panel A: Rajasthan", 1, 4, italic = TRUE) |>
  pack_rows("Panel B: Uttar Pradesh", 5, 8, italic = TRUE) |>
  footnote(
    general = "Identified GPs are distinct complete district--block--GP names in the source files, using cleaned GP names. Missing identities are excluded from GP counts; repeated names within a block count once. Reservation shares use identified GPs with known, non-conflicting reservation. District and block counts use observed names. The last column contains Rajasthan 2020 and UP 2021. Coverage changes reflect both administrative changes and source availability.",
    threeparttable = TRUE
  )

save_kable(gp_summary_table, file = here("tabs/gp_summary.tex"))

# -----------------------------------------------------------------------------
# 3. Table: Next-election analysis samples (tabs/next_election_samples.tex)
# -----------------------------------------------------------------------------

summarize_transition_sample <- function(state, period) {
  years <- paste0("20", strsplit(period, "_")[[1]])
  treatment <- paste0("treat_", years[1])
  current <- paste0("treat_", years[2])
  prior_winner <- paste0("female_winner_", years[1])
  outcome <- paste0("female_winner_", years[2])
  block <- paste0(if (state == "raj") "dist_samiti_" else "dist_block_", years[2])

  panel <- read_analysis_parquet(election_panel_path(state, paste0(state, "_", period, ".parquet")))
  open <- filter(panel, .data[[current]] == 0)
  analysis <- open[complete.cases(open[c(treatment, outcome, block)]), ]
  control <- filter(analysis, .data[[treatment]] == 0)

  observed <- sum(!is.na(control[[prior_winner]]))
  women <- sum(control[[prior_winner]] == 1, na.rm = TRUE)
  stopifnot(observed > 0L, all(na.omit(control[[prior_winner]]) %in% 0:1))

  tibble(
    state,
    period,
    treatment_year = as.integer(years[1]),
    outcome_year = as.integer(years[2]),
    linked = nrow(panel),
    open_at_followup = nrow(open),
    analysis_n = nrow(analysis),
    quota_n = sum(analysis[[treatment]] == 1),
    control_n = nrow(control),
    control_sex_observed = observed,
    control_women = women,
    control_women_share = women / observed,
    control_followup_women_share = mean(control[[outcome]])
  )
}

transitions <- tibble(
  state = rep(c("raj", "up"), each = 3L),
  period = c("05_10", "10_15", "15_20", "05_10", "10_15", "15_21")
)

next_election_samples <- pmap(transitions, summarize_transition_sample) |>
  list_rbind()

write_csv(next_election_samples, here("data/results/next_election_samples.csv"))

next_election_display <- next_election_samples |>
  transmute(
    Elections = paste(treatment_year, outcome_year, sep = "--"),
    Linked = linked,
    Analyzed = analysis_n,
    Quota = quota_n,
    Nonquota = control_n,
    SexObserved = control_sex_observed,
    Women = sprintf("%.1f", 100 * control_women_share)
  ) |>
  mutate(across(where(is.numeric), \(x) format(x, big.mark = ",", trim = TRUE)))

next_election_table <- kbl(
  next_election_display,
  format = "latex",
  booktabs = TRUE,
  escape = FALSE,
  col.names = c("Elections", "Linked", "Analyzed", "Quota", "Non-quota", "Sex observed", "Women (\\%)"),
  align = c("l", rep("r", 6))
) |>
  add_header_above(c(" " = 1, "GP counts" = 4, "Non-quota offices in $t$" = 2), escape = FALSE) |>
  pack_rows("Rajasthan", 1, 3, italic = TRUE) |>
  pack_rows("Uttar Pradesh", 4, 6, italic = TRUE)

writeLines(as.character(next_election_table), here("tabs/next_election_samples.tex"))
