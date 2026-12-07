# 01_raj_panels.R
# Rajasthan sarpanch panels from the pooled corpus: 2005-2010, 2010-2015,
# 2015-2020 and all four elections.
#
# A panel row is one panchayat that the state repository's reviewed crosswalks
# link across every election named. The pool carries those links and each
# seat's reservation, winner, reviewed district and samiti spellings, and LGD
# code.
#
# The 2020 general-election contests and their candidates come from the same
# pooled seats. `event_key` is the state repository's key for a contest, which
# the reviewed phone-survey links are keyed on; `match_key` is its panchayat
# part, the 2020 name in the panels.
#
# Output: data/raj/raj_05_10.parquet, raj_10_15.parquet, raj_15_20.parquet,
#         raj_05_20.parquet, winners_2020_events.parquet,
#         candidates_2020_events.parquet

library(arrow)
library(dplyr)
library(here)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/utils.R"))
source(here("scripts/lib/pooled.R"))

# Rajasthan's sarpanch panels, built from the pooled seats and the state's
# reviewed seat links: one row per panchayat linked across every wave named.
# Columns are in this repository's vocabulary (female_reserved_, treat_,
# female_winner_, caste_category_, dist_samiti_). The 2015 winner's sex is the
# state's manual coding of the name, which the pool keeps as a probability; the
# 2020 seat is the contest, with the result sheet's reservation.
RAJ_WAVES <- list(
  raj_05_10 = c(2005L, 2010L),
  raj_10_15 = c(2010L, 2015L),
  raj_15_20 = c(2015L, 2020L),
  raj_05_20 = c(2005L, 2010L, 2015L, 2020L)
)

raj_panel <- function(name, path = manuscript_pooled_path) {
  waves <- RAJ_WAVES[[name]]
  if (is.null(waves)) stop("Unknown Rajasthan panel: ", name)
  heads <- pooled_heads(
    "rajasthan",
    extras = c(
      "district_standardized", "block_standardized", "gram_panchayat_standardized",
      "source_record_id", "lgd_gp_code", "winner_woman", "winner_woman_probability"
    ),
    path = path
  )
  links <- pooled_links("Rajasthan", path = path)
  last <- waves[length(waves)]

  wave <- function(wave_year) {
    heads |>
      transmute(
        row_id,
        district_std = district_standardized,
        samiti_std = block_standardized,
        gp_std = gram_panchayat_standardized,
        female_reserved = reserved_woman,
        caste_category = recode(reserved_caste, NONE = "GEN", BC = "OBC"),
        female_winner = as.integer(if (wave_year == 2015L) winner_woman_probability else winner_woman),
        # the 2020 roster names no winner; female_winner_2020 is the contest's
        winner_female = if (wave_year == 2020L) NA_integer_ else female_winner,
        winner_name = na_if(winner, ""),
        treat = female_reserved,
        obc = as.integer(caste_category == "OBC"),
        sc = as.integer(caste_category == "SC"),
        st = as.integer(caste_category == "ST"),
        source_id = source_record_id,
        lgd_gp_code = as.numeric(lgd_gp_code)
      ) |>
      rename_with(\(x) paste0(x, "_", wave_year))
  }

  panel <- NULL
  for (i in seq_len(length(waves) - 1L)) {
    pair <- links |>
      filter(from_year == waves[i], to_year == waves[i + 1L]) |>
      select(from_row_id, to_row_id, link_basis = link_pass, name_score) |>
      rename_with(\(x) paste0("row_id_", waves[i]), from_row_id) |>
      rename_with(\(x) paste0("row_id_", waves[i + 1L]), to_row_id)
    if (length(waves) > 2L) pair <- select(pair, -link_basis, -name_score)
    panel <- if (is.null(panel)) pair else inner_join(panel, pair, by = paste0("row_id_", waves[i]), relationship = "one-to-one")
  }
  for (year in waves) {
    panel <- inner_join(panel, wave(year), by = paste0("row_id_", year), relationship = "one-to-one")
  }

  key <- function(year) {
    make_match_key(
      panel[[paste0("district_std_", year)]], panel[[paste0("samiti_std_", year)]],
      panel[[paste0("gp_std_", year)]]
    )
  }
  # Census covariates attach through the panchayat's LGD code, which the state
  # repository carries along its seat links: every wave of a panel row has it.
  panel$lgd_gp_code <- panel[[paste0("lgd_gp_code_", last)]]
  panel <- select(panel, -starts_with("lgd_gp_code_"))
  panel$match_key <- key(last)
  panel <- panel[!(duplicated(panel$match_key) | duplicated(panel$match_key, fromLast = TRUE)), ]
  if (last == 2020L) panel$match_key_2020 <- panel$match_key
  if (length(waves) == 2L) {
    panel$case <- paste0(panel[[paste0("treat_", waves[1])]], panel[[paste0("treat_", last)]])
  } else {
    treated <- panel[paste0("treat_", waves[-length(waves)])]
    panel$count_treated <- rowSums(treated)
    panel$never_treated <- as.integer(panel$count_treated == 0)
    panel$always_treated <- as.integer(panel$count_treated == ncol(treated))
  }
  for (year in if (length(waves) == 2L) last else waves[-1]) {
    panel[[paste0("dist_samiti_", year)]] <- paste(
      tolower(panel[[paste0("district_std_", year)]]), tolower(panel[[paste0("samiti_std_", year)]]),
      sep = "_"
    )
  }
  if (last == 2020L) {
    panel$female_winner_2020 <- contests$female_winner_2020[match(panel$row_id_2020, contests$row_id)]
  }
  select(panel, match_key, everything(), -starts_with("row_id_"))
}

contests <- pooled_heads(
  "rajasthan",
  extras = c("source_event_key", "valid_votes", "total_candidates_stated"),
  path = manuscript_pooled_path
) |>
  filter(!is.na(source_event_key)) |>
  transmute(
    row_id, election_type, election_duration, district,
    panchayat_samiti = paste(block, "PANCHAYAT SAMITI"),
    name_of_gram_panchyat = gram_panchayat,
    event_key = source_event_key,
    match_key = sub("^[^|]*[|][^|]*[|]", "", event_key),
    primary_female_reserved = reserved_woman,
    winner_candidate_name = winner,
    runnerup_candidate_name = na_if(runner_up, ""),
    vote_secure_by_winner = as.numeric(votes),
    vote_secure_by_runnerup = as.numeric(runner_up_votes),
    total_valid_votes = as.numeric(valid_votes),
    total_no_of_contesting_candidate = as.numeric(total_candidates_stated)
  ) |>
  mutate(
    winner_key_unique = !(duplicated(event_key) | duplicated(event_key, fromLast = TRUE)),
    gp_event_unique = n_distinct(event_key) == 1L, .by = match_key
  )

candidates <- read_parquet(manuscript_pooled_path("data/master/candidates_rajasthan.parquet")) |>
  inner_join(
    select(contests, row_id, event_key, match_key, primary_female_reserved, gp_event_unique),
    by = "row_id", relationship = "many-to-one"
  ) |>
  transmute(
    election_type, election_duration, event_key, match_key, primary_female_reserved, gp_event_unique,
    contesting_candidate_serial_no = as.numeric(candidate_no),
    name_of_contesting_candidate = candidate_name,
    father_husband_of_contesting_candidate = relation_name,
    gender = candidate_woman_raw,
    candidate_female = as.integer(toupper(trimws(gender)) == "F"),
    martial_status = candidate_marital_status,
    category_of_candidate = candidate_caste,
    education_status = candidate_education,
    contesting_candidate_occupation = candidate_occupation,
    age = as.numeric(candidate_age),
    total_value_of_capital_assets = as.numeric(candidate_total_assets),
    children_before27111995 = as.numeric(candidate_children_before_1995_11_27),
    children_on_or_after28111995 = as.numeric(candidate_children_after_1995_11_27)
  ) |>
  distinct() |>
  mutate(
    candidate_key_unique = n() == 1L,
    .by = c(
      event_key, contesting_candidate_serial_no, name_of_contesting_candidate,
      father_husband_of_contesting_candidate
    )
  ) |>
  mutate(candidate_name_unique = n() == 1L, .by = c(event_key, name_of_contesting_candidate))

# A winner or runner-up takes the candidate sex whenever every candidate of that
# name in the same contest has the same recorded sex.
named <- candidates |>
  filter(candidate_key_unique, !is.na(name_of_contesting_candidate)) |>
  summarise(
    n_sex = n_distinct(candidate_female),
    female = first(candidate_female),
    .by = c(event_key, name_of_contesting_candidate)
  ) |>
  filter(n_sex == 1L, !is.na(female)) |>
  select(event_key, name = name_of_contesting_candidate, female)
contests <- contests |>
  left_join(named, by = c("event_key", "winner_candidate_name" = "name"), relationship = "many-to-one") |>
  rename(female_winner_2020 = female) |>
  left_join(named, by = c("event_key", "runnerup_candidate_name" = "name"), relationship = "many-to-one") |>
  rename(female_runnerup_2020 = female)
stopifnot(!anyNA(contests$event_key), all(contests$winner_key_unique), nrow(contests) == 11300L)

write_parquet(select(contests, -row_id), here("data/raj/winners_2020_events.parquet"))
write_parquet(candidates, here("data/raj/candidates_2020_events.parquet"))
message("2020 contests: ", nrow(contests), "; candidates: ", nrow(candidates))

for (name in names(RAJ_WAVES)) {
  panel <- raj_panel(name)
  stopifnot(!anyDuplicated(panel$match_key), !anyNA(panel[grep("^treat_", names(panel))]))
  write_parquet(panel, here("data/raj", paste0(name, ".parquet")))
  message(name, ": ", nrow(panel), " panchayats")
}
