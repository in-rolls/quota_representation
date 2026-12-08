# 04_recontesting.R
# Tests whether 2015 GP winners from women-quota seats are less likely to
# recontest when the seat becomes fully open (neither women- nor caste-reserved)
# in 2020 (Rajasthan) / 2021 (Uttar Pradesh), under strict, compact, fuzzy, and
# generous winner-to-candidate roster matching rules.
#
# Outputs:
#   - tabs/recontesting.tex
#   - tabs/recontesting_coverage.tex (Table K1)
#   - tabs/recontesting_numbers.tex
#   - figs/recontesting.pdf
#   - data/recontesting_analysis.parquet
#   - data/results/recontesting_estimates.csv
#   - data/results/recontesting_women_estimates.csv

library(dplyr)
library(tidyr)
library(purrr)
library(readr)
library(tibble)
library(arrow)
library(stringi)
library(fixest)
library(ggplot2)
library(kableExtra)
library(cli)
library(here)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/names.R"))

# 1. Source paths and per-state preparation ------------------------------------

recontest_sources <- function() {
  c(
    raj_panel      = election_panel_path("raj", "raj_15_20.parquet"),
    raj_candidates = raj_product_path("candidates_2020_events.parquet"),
    raj_winners    = raj_product_path("winners_2020_events.parquet"),
    up_panel       = up_path("linkage/gp_panel_2015_2021.parquet"),
    up_candidates  = sibling_path("data/build/gp_enriched/gp_head_candidates_2021.parquet")
  )
}

prepare_raj_recontesting <- function(paths) {
  panel      <- read_parquet(paths[["raj_panel"]])
  candidates <- read_parquet(paths[["raj_candidates"]])
  winners    <- read_parquet(paths[["raj_winners"]])

  base <- panel |>
    transmute(
      id             = as.character(source_id_2015),
      gp             = match_key_2020,
      block          = paste(district_std_2015, samiti_std_2015, sep = "::"),
      quota          = treat_2015,
      caste          = caste_category_2015,
      eligible       = treat_2020 == 0 & caste_category_2020 == "GEN",
      prior_name     = winner_name_2015,
      prior_relative = NA_character_,
      prior_female   = winner_female_2015,
      next_winner    = winner_name_2020
    )

  roster <- candidates |>
    transmute(
      gp            = match_key,
      event_key     = event_key,
      candidate_id  = paste(event_key, contesting_candidate_serial_no, sep = "::"),
      name          = name_of_contesting_candidate,
      relative      = father_husband_of_contesting_candidate,
      female        = candidate_female,
      candidate_age = as.numeric(age),
      key_ok        = candidate_key_unique,
      event_ok      = gp_event_unique
    )

  winner_check <- winners |>
    summarise(
      winner_event_ok = n() == 1L && all(winner_key_unique & gp_event_unique),
      declared_n      = if (n() == 1L) total_no_of_contesting_candidate else NA_real_,
      .by             = match_key
    )

  coverage <- roster |>
    summarise(
      roster_n  = n(),
      roster_ok = all(key_ok & event_ok) &&
        n_distinct(event_key) == 1L &&
        !anyNA(normalize_person(name)),
      .by       = gp
    ) |>
    left_join(winner_check, by = c("gp" = "match_key"), relationship = "one-to-one") |>
    mutate(roster_ok = roster_ok & winner_event_ok & roster_n == declared_n)

  list(base = base, roster = roster, coverage = coverage)
}

prepare_up_recontesting <- function(paths) {
  panel      <- read_up(paths[["up_panel"]])
  candidates <- read_parquet(paths[["up_candidates"]])
  stopifnot(!anyDuplicated(candidates$id), !anyNA(candidates$id))

  winner_gp <- transmute(candidates, key_2021 = paste0("up2021__", id), gp = key)

  base <- panel |>
    left_join(winner_gp, by = "key_2021", relationship = "many-to-one") |>
    transmute(
      id             = key_2015,
      gp             = gp,
      block          = paste(district_name_2015, block_name_2015, sep = "::"),
      quota          = women_reserved_2015,
      caste          = reservation_class_2015,
      eligible       = women_reserved_2021 == 0 & reservation_class_2021 == "general",
      prior_name     = elected_sarpanch_name_2015,
      prior_relative = father_husband_2015,
      prior_female   = winner_woman_2015,
      next_winner    = candidate_2021
    )

  roster <- candidates |>
    transmute(
      gp            = key,
      candidate_id  = as.character(id),
      name          = candidate,
      relative      = father_husband,
      candidate_age = as.numeric(age),
      female        = case_when(sex == "महिला" ~ 1L, sex == "पुरुष" ~ 0L),
      is_winner     = result == "विजेता"
    )

  coverage <- roster |>
    summarise(
      roster_n        = n(),
      roster_ok       = sum(is_winner) == 1L &&
        !anyNA(normalize_person(name)) &&
        !anyNA(normalize_person(relative)),
      recorded_winner = if (sum(is_winner) == 1L) name[is_winner] else NA_character_,
      .by             = gp
    )

  base <- base |>
    left_join(select(coverage, gp, recorded_winner), by = "gp", relationship = "many-to-one") |>
    mutate(winner_agrees = normalize_person(next_winner) == normalize_person(recorded_winner))

  list(base = base, roster = roster, coverage = coverage)
}

score_recontesting_pairs <- function(eligible, roster, state) {
  min_age <- if (state == "raj") 25 else 26
  is_up   <- state == "up"

  pairs <- eligible |>
    select(id, gp, prior_name, prior_relative, prior_female) |>
    inner_join(roster, by = "gp", relationship = "one-to-many", na_matches = "never") |>
    mutate(
      name_exact       = coalesce(normalize_person(prior_name) == normalize_person(name), FALSE),
      name_compact     = coalesce(normalize_person(prior_name, TRUE) == normalize_person(name, TRUE), FALSE),
      relative_exact   = coalesce(normalize_person(prior_relative) == normalize_person(relative), FALSE),
      relative_compact = coalesce(normalize_person(prior_relative, TRUE) == normalize_person(relative, TRUE), FALSE),
      age_conflict     = !is.na(candidate_age) & candidate_age < min_age,
      name_close       = close_person(prior_name, name),
      relative_close   = close_person(prior_relative, relative, 3L, 0.25),
      sex_conflict     = !is.na(prior_female) & !is.na(female) & prior_female != female,
      primary          = if (is_up) name_exact & relative_exact else name_exact,
      compact          = if (is_up) name_compact & relative_compact else name_compact,
      fuzzy_supported  = (if (is_up) name_close & relative_close else name_close) & !sex_conflict & !age_conflict,
      generous         = name_close & !sex_conflict & !age_conflict
    )

  linked <- pairs |>
    summarise(
      primary_n         = sum(primary),
      name_n            = sum(name_exact),
      compact_n         = sum(compact),
      conflict          = any((sex_conflict | age_conflict) & if (is_up) (primary | compact) else (primary | name_exact | compact)),
      fuzzy_supported_n = sum(fuzzy_supported),
      generous_n        = sum(generous),
      .by               = id
    ) |>
    mutate(
      ambiguous       = if (is_up) (primary_n > 1 | compact_n > 1) else (primary_n > 1 | name_n > 1 | compact_n > 1),
      usable          = !conflict & !ambiguous,
      primary         = as.integer(primary_n == 1),
      name_only       = as.integer(name_n == 1),
      compact         = as.integer(compact_n == 1),
      fuzzy_supported = as.integer(fuzzy_supported_n > 0),
      generous        = as.integer(generous_n > 0)
    )

  list(pairs = pairs, linked = linked)
}

prepare_recontesting <- function(state, paths = recontest_sources()) {
  parts <- if (state == "raj") prepare_raj_recontesting(paths) else prepare_up_recontesting(paths)
  base  <- parts$base
  stopifnot(!anyNA(base$id), !anyDuplicated(base$id), !anyDuplicated(na.omit(base$gp)))

  base <- base |>
    left_join(parts$coverage, by = "gp", relationship = "one-to-one", na_matches = "never") |>
    mutate(
      roster_ok           = coalesce(roster_ok, FALSE),
      prior_name_norm     = normalize_person(prior_name),
      prior_relative_norm = normalize_person(prior_relative),
      source_ok           = !is.na(prior_name_norm) & !is.na(quota) & !is.na(caste) & !is.na(block)
    )

  if (state == "up") {
    base <- base |>
      mutate(
        roster_ok = roster_ok & coalesce(winner_agrees, FALSE),
        source_ok = source_ok & !is.na(prior_relative_norm)
      )
  }

  eligible <- filter(base, eligible, roster_ok, source_ok)
  scored   <- score_recontesting_pairs(eligible, parts$roster, state)

  base <- base |>
    left_join(scored$linked, by = "id", relationship = "one-to-one") |>
    mutate(
      state    = state,
      included = coalesce(eligible & roster_ok & source_ok & usable, FALSE)
    )

  list(base = base, pairs = scored$pairs)
}

# 2. Estimation ----------------------------------------------------------------

fit_recontesting <- function(d, rule) {
  d$y   <- d[[rule]]
  model <- feols(
    y ~ quota + i(caste) | block,
    data     = d,
    vcov     = ~block,
    ssc      = MODEL_SSC,
    fixef.rm = "none",
    notes    = FALSE
  )
  stopifnot(nobs(model) == nrow(d), "quota" %in% names(coef(model)))

  b  <- unname(coef(model)["quota"])
  se <- unname(sqrt(diag(vcov(model)))["quota"])
  df <- degrees_freedom(model, "t")

  tibble(
    state            = d$state[1L],
    rule             = rule,
    n                = nrow(d),
    quota_n          = sum(d$quota == 1),
    nonquota_n       = sum(d$quota == 0),
    quota_matches    = sum(d$y[d$quota == 1]),
    nonquota_matches = sum(d$y[d$quota == 0]),
    quota_rate       = mean(d$y[d$quota == 1]),
    nonquota_rate    = mean(d$y[d$quota == 0]),
    estimate         = b,
    standard_error   = se,
    conf_low         = b - qt(0.975, df) * se,
    conf_high        = b + qt(0.975, df) * se,
    p_value          = 2 * pt(-abs(b / se), df),
    clusters         = n_distinct(d$block),
    mixed_clusters   = sum(tapply(d$quota, d$block, n_distinct) == 2),
    df               = df
  )
}

# 3. Exhibits: LaTeX tables, macros, and figure --------------------------------

write_recontesting_tables <- function(estimates, women_estimates, coverage) {
  fmt <- function(x) sprintf("%.1f", 100 * x)
  lab <- c(raj = "Rajasthan", up = "Uttar Pradesh")

  format_panel <- function(df) {
    df |>
      transmute(
        Cohort     = unname(lab[state]),
        Quota      = paste0(quota_matches, "/", quota_n, " (", fmt(quota_rate), ")"),
        `Non-quota` = paste0(nonquota_matches, "/", nonquota_n, " (", fmt(nonquota_rate), ")"),
        Estimate   = fmt(estimate),
        `95\\% interval` = paste0("[", fmt(conf_low), ", ", fmt(conf_high), "]")
      )
  }

  main_tbl <- bind_rows(
    format_panel(filter(estimates, rule == "primary")),
    format_panel(filter(women_estimates, rule == "primary")),
    format_panel(filter(women_estimates, rule == "generous"))
  )

  main_tex <- main_tbl |>
    kbl(
      format   = "latex",
      booktabs = TRUE,
      escape   = FALSE,
      linesep  = "",
      align    = "lrrrr"
    ) |>
    add_header_above(
      c(" " = 1L, "Matched / prior winners (\\%)" = 2L, "Adjusted difference (pp)" = 2L),
      escape = FALSE
    ) |>
    pack_rows(
      index = c(
        "A. All winners: strict matching"       = 2L,
        "B. Women winners: strict matching"     = 2L,
        "C. Women winners: generous matching"   = 2L
      ),
      italic = TRUE,
      bold   = FALSE,
      indent = FALSE
    )

  writeLines(trimws(strsplit(as.character(main_tex), "\n")[[1]], which = "right"), here("tabs/recontesting.tex"))

  cov_tbl <- coverage |>
    transmute(
      Cohort          = unname(lab[state]),
      `Prior seat`    = if_else(quota == 1, "Quota", "Non-quota"),
      Linked          = linked,
      `Fully open`    = fully_open,
      `Roster checks` = roster,
      Analysis        = included
    )

  cov_tex <- cov_tbl |>
    kbl(
      format   = "latex",
      booktabs = TRUE,
      escape   = FALSE,
      linesep  = "",
      align    = "llrrrr"
    )

  writeLines(trimws(strsplit(as.character(cov_tex), "\n")[[1]], which = "right"), here("tabs/recontesting_coverage.tex"))
}

write_recontesting_macros <- function(estimates, women_estimates) {
  fmt    <- function(x) sprintf("%.1f", 100 * x)
  main   <- filter(estimates, rule == "primary")
  macros <- character()

  for (st in c("raj", "up")) {
    st_code <- if (st == "raj") "Raj" else "Up"
    r       <- filter(main, state == st)

    vals <- c(
      N            = format(r$n, big.mark = ",", trim = TRUE),
      QuotaRate    = fmt(r$quota_rate),
      NonquotaRate = fmt(r$nonquota_rate),
      Difference   = fmt(r$estimate),
      Low          = fmt(r$conf_low),
      High         = fmt(r$conf_high),
      Clusters     = as.character(r$clusters)
    )
    macros <- c(macros, paste0("\\newcommand{\\recontest", st_code, names(vals), "}{", vals, "}"))

    w <- filter(women_estimates, state == st, rule == "primary")
    w_vals <- c(
      NonquotaN         = as.character(w$nonquota_n),
      MixedBlocks       = as.character(w$mixed_clusters),
      QuotaRecordedMale = as.character(w$quota_recorded_male)
    )
    macros <- c(macros, paste0("\\newcommand{\\recontest", st_code, "Women", names(w_vals), "}{", w_vals, "}"))
  }

  for (rule in c("compact", "name_only", "fuzzy_supported", "generous")) {
    rule_code <- switch(
      rule,
      compact         = "Compact",
      name_only       = "Name",
      fuzzy_supported = "Fuzzy",
      generous        = "Generous"
    )

    for (st in unique(estimates$state[estimates$rule == rule])) {
      r      <- filter(estimates, state == st, .data$rule == .env$rule)
      prefix <- paste0("\\recontest", if (st == "raj") "Raj" else "Up", rule_code)
      vals   <- c(
        QuotaRate    = fmt(r$quota_rate),
        NonquotaRate = fmt(r$nonquota_rate),
        Difference   = fmt(r$estimate),
        Low          = fmt(r$conf_low),
        High         = fmt(r$conf_high)
      )
      macros <- c(macros, paste0("\\newcommand{", prefix, names(vals), "}{", vals, "}"))
    }
  }

  writeLines(macros, here("tabs/recontesting_numbers.tex"))
}

write_recontesting_figure <- function(estimates) {
  plot_data <- estimates |>
    filter(
      (state == "raj" & rule %in% c("primary", "compact", "generous")) |
        (state == "up" & rule %in% c("primary", "fuzzy_supported", "generous"))
    ) |>
    mutate(
      cohort = recode(state, raj = "Rajasthan: 2015 to 2020", up = "Uttar Pradesh: 2015 to 2021"),
      label  = case_when(
        rule == "primary"         ~ "Strict",
        rule == "compact"         ~ "Spaces removed",
        rule == "fuzzy_supported" ~ "Fuzzy name and relative",
        .default                  = "Generous name match"
      ),
      label  = factor(label, levels = c("Generous name match", "Fuzzy name and relative", "Spaces removed", "Strict"))
    )

  fig <- ggplot(plot_data, aes(x = 100 * estimate, y = label)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = FIG_STYLE$reference, linewidth = FIG_STYLE$reference_width) +
    geom_linerange(
      aes(xmin = 100 * conf_low, xmax = 100 * conf_high),
      orientation = "y",
      color       = FIG_STYLE$interval,
      linewidth   = FIG_STYLE$interval_width
    ) +
    geom_point(size = FIG_STYLE$point_size, color = FIG_STYLE$estimate) +
    facet_wrap(vars(cohort), ncol = 1L, scales = "free_y") +
    scale_x_continuous(labels = axis_minus) +
    labs(x = "Prior quota minus non-quota winners (percentage points)", y = NULL) +
    theme_pub() +
    theme(axis.ticks.y = element_blank())

  ggsave(here("figs/recontesting.pdf"), fig, width = FIG_WIDTH_FULL, height = 3.5, device = cairo_pdf)
}

# 4. Main build ----------------------------------------------------------------

build_recontesting <- function() {
  cli_h1("Incumbent recontesting (Rajasthan 2015->2020 and UP 2015->2021)")

  paths    <- recontest_sources()
  prepared <- set_names(map(c("raj", "up"), \(st) prepare_recontesting(st, paths)), c("raj", "up"))
  base     <- bind_rows(map(prepared, "base"))
  analysis <- filter(base, included)

  estimates <- map(c("raj", "up"), \(st) {
    rules <- if (st == "raj") {
      c("primary", "compact", "generous")
    } else {
      c("primary", "compact", "name_only", "fuzzy_supported", "generous")
    }
    map(rules, \(rule) fit_recontesting(filter(analysis, state == st), rule)) |>
      list_rbind()
  }) |>
    list_rbind()

  women_estimates <- map(c("raj", "up"), \(st) {
    cohort <- filter(analysis, state == st)
    map(c("primary", "generous"), \(rule) {
      fit_recontesting(filter(cohort, prior_female == 1), rule) |>
        mutate(
          quota_recorded_male = sum(cohort$quota == 1 & cohort$prior_female == 0, na.rm = TRUE),
          quota_sex_missing   = sum(cohort$quota == 1 & is.na(cohort$prior_female))
        )
    }) |>
      list_rbind()
  }) |>
    list_rbind()

  coverage <- base |>
    summarise(
      linked      = n(),
      fully_open  = sum(eligible, na.rm = TRUE),
      roster      = sum(eligible & roster_ok, na.rm = TRUE),
      baseline    = sum(eligible & roster_ok & source_ok, na.rm = TRUE),
      conflicting = sum(conflict, na.rm = TRUE),
      ambiguous   = sum(ambiguous, na.rm = TRUE),
      included    = sum(included),
      .by         = c(state, quota)
    )

  for (i in seq_len(nrow(coverage))) {
    c_row <- coverage[i, ]
    arm   <- if (c_row$quota == 1) "Quota" else "Non-quota"
    cli_inform(
      "{toupper(c_row$state)} {arm}: linked = {format(c_row$linked, big.mark = ',')} | open = {format(c_row$fully_open, big.mark = ',')} | roster ok = {format(c_row$roster, big.mark = ',')} | analysis = {format(c_row$included, big.mark = ',')}"
    )
  }

  write_parquet(base,            here("data/recontesting_analysis.parquet"))
  write_csv(estimates,           here("data/results/recontesting_estimates.csv"))
  write_csv(women_estimates,     here("data/results/recontesting_women_estimates.csv"))

  write_recontesting_tables(estimates, women_estimates, coverage)
  write_recontesting_macros(estimates, women_estimates)
  write_recontesting_figure(estimates)

  cli_alert_success("Wrote recontesting tables, macros, CSVs, and figs/recontesting.pdf")
  invisible(list(base = base, estimates = estimates, coverage = coverage))
}

if (sys.nframe() == 0L) build_recontesting()
