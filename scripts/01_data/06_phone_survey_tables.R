# 06_phone_survey_tables.R
# Verify raw Rajasthan phone-audit workbooks, apply reviewed corrections, link
# rural contacts to 2020 winner sex, and export reviewed parquets and tables.

library(tidyverse)
library(readxl)
library(janitor)
library(kableExtra)
library(here)
library(arrow)

source(here("scripts/lib/config.R"))

review_dir <- here("data/phone_review")

# -----------------------------------------------------------------------------
# 1. Load raw workbooks (pinned in data/manifest.yaml) and review tables
# -----------------------------------------------------------------------------

corrections <- read_csv(file.path(review_dir, "contact_corrections.csv"), show_col_types = FALSE)
uncertainty <- read_csv(file.path(review_dir, "identity_uncertainty.csv"), show_col_types = FALSE)
stopifnot(!anyDuplicated(corrections[c("file", "excel_row", "field")]))

read_survey <- function(filename) {
  path <- local_source_path(file.path("data/raj/source/phone_survey_response", filename))
  read_excel(path, sheet = "Sheet1", col_types = "text") |>
    clean_names() |>
    mutate(
      excel_row = row_number() + 1L,
      source_file = filename,
      across(where(is.character), str_trim)
    )
}

rural_quota <- read_survey("sampled_nos_full_analysis.xlsx")

rural_open <- read_survey("sampled_mobile_nos_open_seats.xlsx") |>
  rename(respondent_gender = relative_gender)

roster <- read_csv(file.path(review_dir, "jaipur_2020_roster.csv"), show_col_types = FALSE)
stopifnot(!anyDuplicated(roster[c("corporation", "ward")]), nrow(roster) == 250L)

urban <- read_survey("jaipur_audit.xlsx") |>
  filter(!is.na(attempt_to_reach)) |>
  mutate(
    corporation = recode(x1, "jaipur" = "GREATER", "Jaipur Heritage" = "HERITAGE"),
    ward = parse_double(ward_no),
    recorded_treat_status = parse_double(treat_status),
    phone_answered = if_else(parse_double(phone_responded) == 1, "yes", "no")
  ) |>
  rename(phone_answered_by = respondent) |>
  left_join(roster, by = c("corporation", "ward"), relationship = "one-to-one") |>
  mutate(
    treat_status = new_treat,
    female_winner_2020 = as.integer(new_officeholder_sex == "Female")
  )

stopifnot(
  nrow(urban) == 248L,
  !anyNA(urban$treat_status),
  sum(urban$treat_status != urban$recorded_treat_status) == 11L
)

# -----------------------------------------------------------------------------
# 2. Link rural contacts to 2020 winner sex
# -----------------------------------------------------------------------------

# Only unique election-phase/district/samiti/winner records identify a rural seat.
winners_2020 <- read_parquet(raj_product_path("winners_2020_events.parquet"))
lookup_cols <- c("election_type", "election_duration", "district", "panchayat_samiti", "winner_candidate_name")

normalize_text <- \(x) str_to_lower(str_squish(x))

open_winner_lookup <- winners_2020 |>
  mutate(across(all_of(lookup_cols), normalize_text)) |>
  add_count(across(all_of(lookup_cols)), name = "survey_key_records") |>
  filter(survey_key_records == 1L, winner_key_unique, gp_event_unique) |>
  select(all_of(lookup_cols), event_key, female_winner_2020)

quota_winner_lookup <- winners_2020 |>
  mutate(
    survey_key = normalize_text(paste0(
      district, panchayat_samiti, name_of_gram_panchyat, winner_candidate_name
    ))
  ) |>
  add_count(election_type, election_duration, survey_key, name = "survey_key_records") |>
  filter(survey_key_records == 1L, winner_key_unique, gp_event_unique) |>
  select(election_type, election_duration, survey_key, event_key, female_winner_2020)

rural_quota <- rural_quota |>
  mutate(survey_key = normalize_text(key)) |>
  left_join(
    quota_winner_lookup,
    by = c("election_type", "election_duration", "survey_key"),
    relationship = "many-to-one",
    na_matches = "never"
  )
stopifnot(nrow(rural_quota) == 500L)

rural_open_linked <- rural_open |>
  mutate(across(all_of(lookup_cols), normalize_text)) |>
  left_join(
    open_winner_lookup,
    by = lookup_cols,
    relationship = "many-to-one",
    na_matches = "never"
  )
stopifnot(nrow(rural_open_linked) == nrow(rural_open))
rural_open <- rural_open_linked

# -----------------------------------------------------------------------------
# 3. Apply reviewed cell corrections and flag disputed identities
# -----------------------------------------------------------------------------

# Corrections patch the summary fields (`any_answered`, `any_officeholder_contact`)
# derived from the raw workbook while preserving the raw `phone_answered_by` note.
apply_contact_corrections <- function(survey, corrections) {
  file_changes <- corrections |>
    filter(file == unique(survey$source_file))

  if (nrow(file_changes) == 0L) {
    return(survey)
  }

  for (field_name in unique(file_changes$field)) {
    patch <- file_changes |>
      filter(field == field_name) |>
      select(excel_row, old, !!field_name := new)

    check <- survey |>
      select(excel_row, current_val = all_of(field_name)) |>
      inner_join(patch, by = "excel_row", relationship = "one-to-one")

    stopifnot(
      nrow(check) == nrow(patch),
      all(check$current_val == check$old)
    )

    survey <- rows_update(
      survey,
      select(patch, excel_row, all_of(field_name)),
      by = "excel_row",
      unmatched = "error"
    )
  }

  survey
}

review_contacts <- function(survey, corrections, uncertainty) {
  flagged_rows <- uncertainty |>
    filter(file == unique(survey$source_file)) |>
    pull(excel_row)

  survey |>
    mutate(
      phone_answered_by = str_replace_all(phone_answered_by, "-", "_"),
      any_answered = phone_answered,
      any_officeholder_contact = case_when(
        phone_answered_by == "member" ~ "yes",
        phone_answered_by == "non_member" ~ "no",
        .default = "unknown"
      )
    ) |>
    apply_contact_corrections(corrections) |>
    mutate(
      sex_disagrees = phone_answered_by == "member" &
        respondent_gender %in% c("male", "female") &
        (respondent_gender == "female") != female_winner_2020,
      identity_disputed = excel_row %in% flagged_rows | coalesce(sex_disagrees, FALSE),
      contact_sensitivity = if_else(identity_disputed, "unknown", any_officeholder_contact)
    ) |>
    select(-sex_disagrees)
}

rural_quota <- review_contacts(rural_quota, corrections, uncertainty)
rural_open <- review_contacts(rural_open, corrections, uncertainty)
urban <- review_contacts(urban, corrections, uncertainty)

# -----------------------------------------------------------------------------
# 4. Build and export per-survey contact breakdown tables
# -----------------------------------------------------------------------------

surveys <- list(
  phone_survey = rural_quota,
  phone_survey_openseats = rural_open,
  jaipur_urban_phone_survey_quota = filter(urban, treat_status == 1),
  jaipur_urban_phone_survey_open = filter(urban, treat_status == 0)
)

contact_categories <- c(
  "Officeholder contact recorded",
  "Male non-member only",
  "Female non-member only",
  "Non-member, sex unavailable",
  "Identity unavailable"
)

summarize_survey_contacts <- function(survey, survey_name) {
  stopifnot(nrow(survey) > 0L)

  answered <- survey |>
    filter(any_answered == "yes") |>
    mutate(
      category = case_when(
        any_officeholder_contact == "yes" ~ contact_categories[[1]],
        phone_answered_by == "non_member" & respondent_gender == "male" ~ contact_categories[[2]],
        phone_answered_by == "non_member" & respondent_gender == "female" ~ contact_categories[[3]],
        phone_answered_by == "non_member" ~ contact_categories[[4]],
        .default = contact_categories[[5]]
      )
    )

  initial <- tibble(
    category = c("Answered", "No answer recorded"),
    n = c(nrow(answered), nrow(survey) - nrow(answered)),
    denominator = nrow(survey),
    section = "Contact attempts"
  )

  contact <- answered |>
    count(category) |>
    complete(category = contact_categories, fill = list(n = 0L)) |>
    arrange(match(category, contact_categories)) |>
    mutate(denominator = nrow(answered), section = "Among answered")
  stopifnot(sum(contact$n) == nrow(answered))

  rows <- bind_rows(initial, contact)

  if (survey_name == "phone_survey") {
    male_relatives <- answered |>
      filter(phone_answered_by == "non_member", respondent_gender == "male") |>
      mutate(
        category = case_when(
          relationship == "spouse" ~ "Spouse",
          relationship == "child" ~ "Child",
          relationship %in% c("father", "family_member") ~ "Other recorded relative",
          relationship == "self" ~ "Relationship recorded as self",
          .default = "Relationship unavailable"
        )
      ) |>
      count(category) |>
      mutate(denominator = sum(n), section = "Recorded male non-members")

    transfers <- answered |>
      filter(phone_answered_by == "non_member") |>
      mutate(
        category = case_when(
          did_transfer == "yes" ~ "Transferred",
          did_transfer == "no" ~ "Did not transfer",
          did_transfer == "not_applicable" ~ "Transfer recorded as not applicable",
          .default = "Transfer status unavailable"
        )
      ) |>
      count(category) |>
      mutate(denominator = sum(n), section = "Recorded non-members")

    rows <- bind_rows(rows, male_relatives, transfers)
  }

  section_sizes <- rows |>
    count(section, name = "n_rows") |>
    slice(match(unique(rows$section), section))

  rows |>
    transmute(
      Category = category,
      `N (%)` = sprintf("%d (%.1f)", n, 100 * n / denominator)
    ) |>
    kbl(format = "latex", booktabs = TRUE, align = c("l", "r")) |>
    pack_rows(
      index = setNames(section_sizes$n_rows, section_sizes$section),
      italic = TRUE,
      bold = FALSE,
      indent = FALSE
    ) |>
    save_kable(here("tabs", paste0(survey_name, ".tex")))

  mutate(rows, survey = survey_name)
}

contact_counts <- imap(surveys, summarize_survey_contacts)
write_csv(bind_rows(contact_counts), here("data/results/phone_contact_counts.csv"))

# -----------------------------------------------------------------------------
# 5. Export main summary table, sensitivity bounds, and sex breakdown
# -----------------------------------------------------------------------------

phone_summary <- tibble(
  Outcome = c(
    "Sampled representatives",
    "Answered: N (\\% of sampled)",
    "Officeholder reached: N (\\% of answered)"
  )
)

for (survey_name in c("phone_survey", "phone_survey_openseats")) {
  counts <- contact_counts[[survey_name]]
  answered <- filter(counts, category == "Answered")
  officeholder <- filter(counts, category == "Officeholder contact recorded")
  stopifnot(nrow(answered) == 1L, nrow(officeholder) == 1L)

  column <- if (survey_name == "phone_survey") "Quota seats" else "Non-quota seats"
  phone_summary[[column]] <- c(
    as.character(answered$denominator),
    sprintf("%d (%.1f)", answered$n, 100 * answered$n / answered$denominator),
    sprintf("%d (%.1f)", officeholder$n, 100 * officeholder$n / officeholder$denominator)
  )
}

phone_summary |>
  kbl(format = "latex", booktabs = TRUE, escape = FALSE, align = c("l", "r", "r")) |>
  save_kable(here("tabs/phone_audit_main.tex"))

reviewed_cols <- c(
  "source_file", "excel_row", "survey", "key", "election_type", "election_duration",
  "district", "winner_candidate_name", "event_key", "female_winner_2020",
  "corporation", "ward", "recorded_treat_status", "treat_status",
  "phone_answered", "phone_answered_by", "respondent_gender",
  "relationship", "did_transfer", "any_answered", "any_officeholder_contact",
  "identity_disputed", "contact_sensitivity"
)

reviewed <- imap(surveys, \(df, name) mutate(df, survey = name)) |>
  bind_rows() |>
  select(any_of(reviewed_cols))

write_parquet(reviewed, here("data/raj/phone_contacts_reviewed.parquet"))

sensitivity <- reviewed |>
  filter(any_answered == "yes") |>
  summarise(
    answered = n(),
    recorded = sum(any_officeholder_contact == "yes"),
    definite = sum(contact_sensitivity == "yes"),
    unknown = sum(contact_sensitivity == "unknown"),
    .by = survey
  ) |>
  mutate(
    share = recorded / answered,
    lower = definite / answered,
    upper = (definite + unknown) / answered
  )

write_csv(sensitivity, here("data/results/phone_contact_sensitivity.csv"))

sensitivity |>
  mutate(Sample = c("Rural quota", "Rural open", "Jaipur quota", "Jaipur open")) |>
  transmute(
    Sample,
    Answered = answered,
    `Recorded contact (\\%)` = sprintf("%.1f", 100 * share),
    `Classification range (\\%)` = sprintf("[%.1f, %.1f]", 100 * lower, 100 * upper)
  ) |>
  kbl(format = "latex", booktabs = TRUE, escape = FALSE, align = c("l", "r", "r", "r")) |>
  save_kable(here("tabs/phone_contact_sensitivity.tex"))

open_linked <- rural_open |>
  mutate(survey_row = excel_row - 1L)

open_linkage_counts <- open_linked |>
  summarise(
    sampled = n(),
    answered = sum(any_answered == "yes", na.rm = TRUE),
    recorded_member = sum(any_answered == "yes" & any_officeholder_contact == "yes", na.rm = TRUE),
    recorded_member_female = sum(
      any_answered == "yes" & phone_answered_by == "member" & respondent_gender == "female",
      na.rm = TRUE
    ),
    recorded_member_male = sum(
      any_answered == "yes" & phone_answered_by == "member" & respondent_gender == "male",
      na.rm = TRUE
    ),
    .by = female_winner_2020
  )

write_csv(open_linkage_counts, here("data/results/open_seat_phone_linkage.csv"))

sex_group_order <- c(
  "Quota-seat woman",
  "Non-quota woman",
  "Non-quota man",
  "Non-quota, sex unavailable"
)

phone_by_sex <- reviewed |>
  filter(survey %in% c("phone_survey", "phone_survey_openseats")) |>
  mutate(
    group = case_when(
      survey == "phone_survey" ~ "Quota-seat woman",
      female_winner_2020 == 1 ~ "Non-quota woman",
      female_winner_2020 == 0 ~ "Non-quota man",
      .default = "Non-quota, sex unavailable"
    )
  ) |>
  summarise(
    sampled = n(),
    answered = sum(any_answered == "yes"),
    recorded = sum(any_answered == "yes" & any_officeholder_contact == "yes"),
    definite = sum(any_answered == "yes" & contact_sensitivity == "yes"),
    unknown = sum(any_answered == "yes" & contact_sensitivity == "unknown"),
    disputed_recorded = sum(any_answered == "yes" & any_officeholder_contact == "yes" & identity_disputed),
    .by = group
  ) |>
  arrange(match(group, sex_group_order)) |>
  mutate(
    share = recorded / answered,
    lower = definite / answered,
    upper = (definite + unknown) / answered
  )

write_csv(phone_by_sex, here("data/results/phone_contact_by_sex.csv"))

phone_by_sex |>
  transmute(
    Officeholder = group,
    Sampled = sampled,
    Answered = answered,
    `Contact: N (\\%)` = sprintf("%d (%.1f)", recorded, 100 * share),
    `Range (\\%)` = sprintf("[%.1f, %.1f]", 100 * lower, 100 * upper)
  ) |>
  kbl(format = "latex", booktabs = TRUE, escape = FALSE, align = c("l", "r", "r", "r", "r")) |>
  save_kable(here("tabs/phone_contact_by_sex.tex"))

open_linked |>
  select(
    survey_row,
    female_winner_2020,
    phone_answered = any_answered,
    phone_answered_by,
    respondent_gender,
    any_officeholder_contact,
    contact_sensitivity
  ) |>
  write_parquet(here("data/raj/open_seat_phone_linkage.parquet"))
