# exploratory/02_haryana_panels.R
# Haryana sarpanch panels from the pooled corpus: 2000-2005, 2005-2010, 2010-2016 and
# 2016-2022 (described only)
#
# Where inference happens. Haryana's notifications record no winner sex, so the
# outcome is the pooled `winner_woman_probability`: a probability that
# the winner is a woman, made upstream in local_elections_haryana from the printed
# name (naampy's first-name score plus fixed name markers, recalibrated on 2022
# winners, whose sex the 2020 amendment fixes). Averaged over seats it estimates a
# share of women, so the models below estimate effects on the expected share of
# women among winners, not on a recorded count. Winners printed as placeholders
# carry no probability and drop out.
#
# Why 2016-2022 is not estimated. The 2020 amendment lets only women contest the
# women's offices and only persons other than women contest the rest, so in 2022 a
# woman cannot win an open seat whatever the 2016 quota was.
#
# Drop links when either endpoint has a conflict flagged by the source audit.
# A default zero where the source does not state gender is an unknown quota.
#
# Output: one data/hr/hr_YY_YY.parquet for each consecutive pair.

library(arrow)
library(dplyr)
library(here)
library(stringr)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/pooled.R"))

heads <- pooled_heads("haryana", extras = "winner_woman_probability") |>
  mutate(
    female_winner = as.numeric(winner_woman_probability),
    dalit = as.integer(reserved_caste %in% "SC"),
    conflict = str_detect(coalesce(quality_flags, ""), "reservation_source_conflict")
  )

by_year <- function(y) {
  heads |>
    filter(year == y) |>
    transmute(
      row_id,
      district = district, block = block,
      treat = if_else(str_detect(coalesce(quality_flags, ""), "gender_not_stated"), NA_integer_, reserved_woman), dalit, female_winner, conflict
    ) |>
    rename_with(~ paste0(.x, "_", y), -row_id) |>
    rename(!!paste0("row_id_", y) := row_id)
}

links <- pooled_links("Haryana")

panel <- function(a, b) {
  links |>
    filter(from_year == a, to_year == b) |>
    transmute(!!paste0("row_id_", a) := from_row_id, !!paste0("row_id_", b) := to_row_id, name_score, link_pass) |>
    inner_join(by_year(a), by = paste0("row_id_", a), relationship = "one-to-one") |>
    inner_join(by_year(b), by = paste0("row_id_", b), relationship = "one-to-one") |>
    filter(!is.na(.data[[paste0("treat_", a)]]), !is.na(.data[[paste0("treat_", b)]])) |>
    mutate(
      gp_id = .data[[paste0("row_id_", b)]],
      !!paste0("dist_block_", b) := str_c(.data[[paste0("district_", b)]], .data[[paste0("block_", b)]], sep = "_"),
      case = str_c(.data[[paste0("treat_", a)]], .data[[paste0("treat_", b)]])
    )
}

years <- c(2000, 2005, 2010, 2016, 2022)
dir.create(here("data/hr"), showWarnings = FALSE)
for (i in seq_len(length(years) - 1L)) {
  a <- years[i]
  b <- years[i + 1L]
  linked <- panel(a, b)
  clean <- filter(linked, !.data[[paste0("conflict_", a)]], !.data[[paste0("conflict_", b)]])
  stopifnot(!anyNA(clean$gp_id), !anyDuplicated(clean$gp_id))
  write_parquet(clean, here("data/hr", sprintf("hr_%02d_%02d.parquet", a %% 100, b %% 100)))
  message(a, "-", b, ": ", nrow(clean), " linked GPs with known quotas; ",
          nrow(linked) - nrow(clean), " dropped for conflicting reservation records")
}
