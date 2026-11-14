library(tidyverse)
library(arrow)
library(fixest)
library(here)
source(here("scripts/00_config.R"))
source(here("scripts/00_utils.R"))

candidates <- read_parquet(raj_product_path("candidates_2020_events.parquet"))
winners <- read_parquet(raj_product_path("winners_2020_events.parquet"))
candidacy <- candidates |>
  filter(gp_event_unique) |>
  summarise(
    candidate_count = if (all(candidate_key_unique)) n() else NA_integer_,
    num_women = if (all(candidate_key_unique) && !anyNA(candidate_female)) {
      sum(candidate_female)
    } else {
      NA_integer_
    },
    prop_women = num_women / candidate_count,
    women_present = case_when(
      any(candidate_female == 1 & candidate_key_unique, na.rm = TRUE) ~ 1L,
      all(candidate_key_unique) && !anyNA(candidate_female) ~ 0L
    ), .by = match_key
  )
votes <- winners |>
  filter(winner_key_unique, gp_event_unique) |>
  mutate(
    across(
      c(vote_secure_by_winner, vote_secure_by_runnerup, total_valid_votes),
      ~ parse_number(as.character(.x), na = c("", "NA", "--", "-"))
    ),
    fem_vote_share = if_else(
      total_valid_votes > 0 & vote_secure_by_winner >= 0 & vote_secure_by_runnerup >= 0 &
        vote_secure_by_winner + vote_secure_by_runnerup <= total_valid_votes,
      (female_winner_2020 * vote_secure_by_winner +
        female_runnerup_2020 * vote_secure_by_runnerup) / total_valid_votes,
      NA_real_
    )
  ) |>
  select(match_key, fem_vote_share)

panel <- read_parquet(election_panel_path("raj", "raj_05_20.parquet"))
analysis <- panel |>
  left_join(candidacy,
    by = c("match_key_2020" = "match_key"),
    relationship = "many-to-one", na_matches = "never"
  ) |>
  left_join(votes,
    by = c("match_key_2020" = "match_key"),
    relationship = "many-to-one", na_matches = "never"
  )
stopifnot(nrow(panel) == nrow(analysis))
write_parquet(analysis, here("data/raj/candidacy_analysis.parquet"))
open_seats <- analysis |> filter(treat_2020 == 0)
models <- list()
for (outcome in c("prop_women", "num_women", "women_present", "fem_vote_share")) {
  models[[paste0(outcome, "_ols")]] <- feols(
    as.formula(paste(outcome, "~ treat_2005 * treat_2010 * treat_2015")),
    data = open_seats, vcov = ~dist_samiti_2020, ssc = MODEL_SSC, fixef.rm = "none"
  )
  models[[paste0(outcome, "_fe")]] <- feols(
    as.formula(paste(outcome, "~ treat_2005 * treat_2010 * treat_2015 | dist_samiti_2020")),
    data = open_seats, vcov = ~dist_samiti_2020, ssc = MODEL_SSC, fixef.rm = "none"
  )
}
up_candidates <- read_parquet(sibling_path("data/build/gp_enriched/gp_head_candidates_2021.parquet")) |>
  mutate(female = case_when(sex == "महिला" ~ 1L, sex == "पुरुष" ~ 0L),
    is_winner = coalesce(result == "विजेता", FALSE))
stopifnot(!anyNA(up_candidates$id), !anyDuplicated(up_candidates$id), !anyNA(up_candidates$key))
up_rosters <- up_candidates |>
  summarise(
    observed_candidates = n(), declared_winners = sum(is_winner),
    names_complete = all(!is.na(candidate) & str_squish(candidate) != ""),
    sex_complete = !anyNA(female),
    roster_winner = if (sum(is_winner) == 1L) candidate[is_winner] else NA_character_,
    prop_women = if (!anyNA(female)) mean(female) else NA_real_,
    women_present = case_when(any(female == 1, na.rm = TRUE) ~ 1L, !anyNA(female) ~ 0L),
    .by = key
  )
up_panel <- read_analysis_parquet(election_panel_path("up", "up_05_21.parquet"))
up_analysis <- up_panel |>
  select(gp_id, key_2021, candidate_2021, treat_2005, treat_2010, treat_2015, treat_2021, dist_block_2021) |>
  left_join(up_candidates |> transmute(key_2021 = paste0("up2021__", id), key,
    linked_record_winner = is_winner), by = "key_2021", relationship = "one-to-one", na_matches = "never") |>
  left_join(up_rosters, by = "key", relationship = "many-to-one", na_matches = "never") |>
  mutate(roster_ok = coalesce(declared_winners == 1L & names_complete & linked_record_winner &
      str_squish(candidate_2021) == str_squish(roster_winner), FALSE),
    prop_women = if_else(roster_ok, prop_women, NA_real_),
    women_present = if_else(roster_ok, women_present, NA_integer_))
stopifnot(nrow(up_panel) == nrow(up_analysis), !anyDuplicated(na.omit(up_analysis$key)))
write_parquet(up_analysis, here("data/up/candidacy_analysis.parquet"))
up_open <- up_analysis |> filter(treat_2021 == 0)
for (outcome in c("prop_women", "women_present")) {
  for (fe in c(FALSE, TRUE)) {
    models[[paste0("up_", outcome, if (fe) "_fe" else "_ols")]] <- feols(
      as.formula(paste(outcome, "~ treat_2005 * treat_2010 * treat_2015",
        if (fe) "| dist_block_2021" else "")),
      data = up_open, vcov = ~dist_block_2021, ssc = MODEL_SSC, fixef.rm = "none")
  }
}
up_open |>
  summarise(open_panel = n(), linked = sum(!is.na(key)), valid_roster = sum(roster_ok),
    known_sex = sum(roster_ok & sex_complete), share_observed = sum(!is.na(prop_women)),
    any_woman_observed = sum(!is.na(women_present))) |>
  write_csv(here("tabs/up_candidacy_coverage.csv"))

shown <- c("prop_women_fe", "up_prop_women_fe", "women_present_fe", "up_women_present_fe",
  "num_women_fe", "fem_vote_share_fe")
aer_etable(models[shown],
  outcome_scale = c(100, 100, 100, 100, 1, 100),
  file = here("tabs/candidacy_combined.tex"),
  title = "Candidacy in Open Seats (Rajasthan 2020 and Uttar Pradesh 2021)", label = "tab:candidacy_combined",
  headers = list(c("Women (\\%)", "Women (\\%)", "Any woman (\\%)", "Any woman (\\%)", "Women (N)", "Votes (\\%)"),
    c("Rajasthan", "UP", "Rajasthan", "UP", "Rajasthan", "Rajasthan")),
  dict = DICT_RAJ,
  notes = paste(
    "Samples comprise GPs open to women and men at follow-up with observed treatment histories.",
    "All columns include block fixed effects and block-clustered standard errors.",
    "Shares and any-woman outcomes describe observed candidate rosters.",
    "UP records must identify one winner consistent with the linked panel and have complete candidate names;",
    "shares require known sex for every observed candidate, and zero for any-woman requires no unknown sex.",
    "No independent contestant total verifies UP roster completeness.",
    "Rajasthan candidate records are linked within the same general-election phase and GP.",
    "The vote outcome covers women among the top two candidates divided by all valid votes.",
    "Unresolved candidate counts or sex are unavailable where needed for the outcome."
  )
)
for (state in c("raj", "up")) {
  data <- if (state == "raj") open_seats else up_open
  block <- if (state == "raj") "dist_samiti_2020" else "dist_block_2021"
  data <- data |> filter(treat_2005 == 0, treat_2010 == 0)
  for (outcome in c("prop_women", "women_present")) {
    models[[paste0(state, "_", outcome, "_pair")]] <- feols(
      as.formula(paste(outcome, "~ treat_2015 |", block)), data = data,
      vcov = as.formula(paste("~", block)), ssc = MODEL_SSC, fixef.rm = "none")
  }
}
model_results <- imap_dfr(models, ~ broom::tidy(.x, conf.int = TRUE) |>
  mutate(model = .y, observations = nobs(.x)))
write_csv(model_results, here("tabs/candidacy_estimates.csv"))
