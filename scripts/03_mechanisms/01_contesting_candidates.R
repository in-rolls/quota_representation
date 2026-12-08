# 01_contesting_candidates.R
# Tests whether prior women's quotas increase women's candidacy in open follow-up
# seats (Rajasthan 2020 and Uttar Pradesh 2021), using GP-level candidate rosters.
#
# Outputs:
#   - tabs/candidacy_combined.tex (Table F1)
#   - data/results/candidacy_estimates.csv
#   - data/raj/candidacy_analysis.parquet
#   - data/up/candidacy_analysis.parquet

library(dplyr)
library(purrr)
library(readr)
library(stringr)
library(broom)
library(arrow)
library(fixest)
library(cli)
library(here)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/utils.R"))

# 1. Build Rajasthan 2020 GP candidacy panel -----------------------------------

cli_h1("Candidacy in open seats (Rajasthan 2020 and UP 2021)")

raj_candidates <- read_parquet(raj_product_path("candidates_2020_events.parquet"))

raj_candidacy <- raj_candidates |>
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
    ),
    .by = match_key
  )

raj_panel <- read_parquet(election_panel_path("raj", "raj_05_20.parquet"))

raj_analysis <- raj_panel |>
  left_join(
    raj_candidacy,
    by           = c("match_key_2020" = "match_key"),
    relationship = "many-to-one",
    na_matches   = "never"
  )
stopifnot(nrow(raj_panel) == nrow(raj_analysis))

write_parquet(raj_analysis, here("data/raj/candidacy_analysis.parquet"))

raj_open <- filter(raj_analysis, treat_2020 == 0)
cli_inform(
  "Rajasthan 2020 open seats: {format(nrow(raj_open), big.mark = ',')} | share observed = {format(sum(!is.na(raj_open$prop_women)), big.mark = ',')} | any-woman observed = {format(sum(!is.na(raj_open$women_present)), big.mark = ',')}"
)

# 2. Build Uttar Pradesh 2021 GP candidacy panel -------------------------------

up_candidates <- read_parquet(sibling_path("data/build/gp_enriched/gp_head_candidates_2021.parquet")) |>
  mutate(
    female    = case_when(sex == "महिला" ~ 1L, sex == "पुरुष" ~ 0L),
    is_winner = coalesce(result == "विजेता", FALSE)
  )
stopifnot(
  !anyNA(up_candidates$id),
  !anyDuplicated(up_candidates$id),
  !anyNA(up_candidates$key)
)

up_rosters <- up_candidates |>
  summarise(
    observed_candidates = n(),
    declared_winners    = sum(is_winner),
    names_complete      = all(!is.na(candidate) & str_squish(candidate) != ""),
    sex_complete        = !anyNA(female),
    roster_winner       = if (sum(is_winner) == 1L) candidate[is_winner] else NA_character_,
    prop_women          = if (!anyNA(female)) mean(female) else NA_real_,
    women_present       = case_when(
      any(female == 1, na.rm = TRUE) ~ 1L,
      !anyNA(female) ~ 0L
    ),
    .by = key
  )

up_panel <- read_analysis_parquet(election_panel_path("up", "up_05_21.parquet"))

up_analysis <- up_panel |>
  select(gp_id, key_2021, candidate_2021, treat_2005, treat_2010, treat_2015, treat_2021, dist_block_2021) |>
  left_join(
    up_candidates |>
      transmute(
        key_2021             = paste0("up2021__", id),
        key                  = key,
        linked_record_winner = is_winner
      ),
    by           = "key_2021",
    relationship = "one-to-one",
    na_matches   = "never"
  ) |>
  left_join(
    up_rosters,
    by           = "key",
    relationship = "many-to-one",
    na_matches   = "never"
  ) |>
  mutate(
    roster_ok = coalesce(
      declared_winners == 1L &
        names_complete &
        linked_record_winner &
        str_squish(candidate_2021) == str_squish(roster_winner),
      FALSE
    ),
    prop_women    = if_else(roster_ok, prop_women, NA_real_),
    women_present = if_else(roster_ok, women_present, NA_integer_)
  )
stopifnot(nrow(up_panel) == nrow(up_analysis), !anyDuplicated(na.omit(up_analysis$key)))

write_parquet(up_analysis, here("data/up/candidacy_analysis.parquet"))

up_open <- filter(up_analysis, treat_2021 == 0)
cli_inform(
  "UP 2021 open seats: {format(nrow(up_open), big.mark = ',')} | linked = {format(sum(!is.na(up_open$key)), big.mark = ',')} | valid roster = {format(sum(up_open$roster_ok), big.mark = ',')} | share observed = {format(sum(!is.na(up_open$prop_women)), big.mark = ',')} | any-woman observed = {format(sum(!is.na(up_open$women_present)), big.mark = ',')}"
)

# 3. Fit saturated 4-wave models and 001-vs-000 pair checks --------------------

fit_candidacy_models <- function(data, block, prefix = "") {
  vcov_fml <- as.formula(paste0("~", block))
  out      <- list()

  for (outcome in c("prop_women", "women_present")) {
    out[[paste0(prefix, outcome, "_ols")]] <- feols(
      as.formula(paste(outcome, "~ treat_2005 * treat_2010 * treat_2015")),
      data     = data,
      vcov     = vcov_fml,
      ssc      = MODEL_SSC,
      fixef.rm = "none",
      notes    = FALSE
    )
    out[[paste0(prefix, outcome, "_fe")]] <- feols(
      as.formula(paste(outcome, "~ treat_2005 * treat_2010 * treat_2015 |", block)),
      data     = data,
      vcov     = vcov_fml,
      ssc      = MODEL_SSC,
      fixef.rm = "none",
      notes    = FALSE
    )
  }

  out
}

fit_pair_models <- function(data, block, state) {
  pair_df  <- filter(data, treat_2005 == 0, treat_2010 == 0)
  vcov_fml <- as.formula(paste0("~", block))
  out      <- list()

  for (outcome in c("prop_women", "women_present")) {
    out[[paste0(state, "_", outcome, "_pair")]] <- feols(
      as.formula(paste(outcome, "~ treat_2015 |", block)),
      data     = pair_df,
      vcov     = vcov_fml,
      ssc      = MODEL_SSC,
      fixef.rm = "none",
      notes    = FALSE
    )
  }

  out
}

models <- c(
  fit_candidacy_models(raj_open, "dist_samiti_2020"),
  fit_candidacy_models(up_open,  "dist_block_2021", prefix = "up_"),
  fit_pair_models(raj_open, "dist_samiti_2020", "raj"),
  fit_pair_models(up_open,  "dist_block_2021",  "up")
)

# 4. Export Table F1 and full estimates CSV ------------------------------------

shown <- c("prop_women_fe", "up_prop_women_fe", "women_present_fe", "up_women_present_fe")

aer_etable(
  models[shown],
  outcome_scale = c(100, 100, 100, 100),
  file          = here("tabs/candidacy_combined.tex"),
  title         = "Candidacy in Open Seats (Rajasthan 2020 and Uttar Pradesh 2021)",
  label         = "tab:candidacy_combined",
  headers       = list(
    c("Women (\\%)", "Women (\\%)", "Any woman (\\%)", "Any woman (\\%)"),
    c("Rajasthan", "UP", "Rajasthan", "UP")
  ),
  dict          = DICT_RAJ,
  notes         = paste(
    "Samples comprise GPs open to women and men at follow-up with observed treatment histories.",
    "All columns include block fixed effects and block-clustered standard errors.",
    "Shares and any-woman outcomes describe observed candidate rosters.",
    "UP records must identify one winner consistent with the linked panel and have complete candidate names;",
    "shares require known sex for every observed candidate, and zero for any-woman requires no unknown sex.",
    "No independent contestant total verifies UP roster completeness.",
    "Rajasthan candidate records are linked within the same general-election phase and GP.",
    "Unresolved candidate counts or sex are unavailable where needed for the outcome."
  )
)

model_results <- imap(models, \(mod, mod_name) {
  tidy(mod, conf.int = TRUE) |>
    mutate(model = mod_name, observations = nobs(mod))
}) |>
  list_rbind()

write_csv(model_results, here("data/results/candidacy_estimates.csv"))
cli_alert_success("Wrote {.path tabs/candidacy_combined.tex} and {.path data/results/candidacy_estimates.csv}")
