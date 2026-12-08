# 19_persistence_horizons.R
# Tracks fixed-sample GPs across up to three consecutive open elections after
# reservation ends (profiles 1000, 0100, 1100 vs. 0000 in the 4-wave panels),
# tests paired changes across horizons with Holm-adjusted wild cluster bootstrap
# p-values and stacked joint Wald tests, and checks sensitivity to sample rules.
#
# Outputs:
#   - figs/persistence_horizons.pdf (Figure E1)
#   - tabs/persistence_horizons.tex (Table E1)
#   - tabs/persistence_horizon_changes.tex (Table E2)
#   - tabs/persistence_horizon_sensitivity.tex (Table E3)
#   - tabs/persistence_horizon_numbers.tex
#   - data/results/persistence_horizons.csv
#   - data/results/persistence_horizon_changes.csv
#   - data/results/persistence_horizon_joint_tests.csv
#   - data/persistence_horizon_analysis.parquet

library(dplyr)
library(tidyr)
library(purrr)
library(readr)
library(tibble)
library(arrow)
library(fixest)
library(fwildclusterboot)
library(ggplot2)
library(kableExtra)
library(cli)
library(here)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/inference.R"))
source(here("scripts/lib/pooling.R"))

# 1. Per-profile estimation helpers --------------------------------------------

extract_analysis_records <- function(sample, y_col, state, profile, sample_name, horizon, year) {
  sample |>
    filter(!is.na(.data[[y_col]])) |>
    transmute(
      state   = state,
      profile = profile,
      sample  = sample_name,
      id,
      block,
      history,
      exposed,
      horizon = horizon,
      year    = year,
      y       = .data[[y_col]]
    )
}

fit_joint_horizon_test <- function(fixed, columns, state, profile) {
  stacked <- fixed |>
    select(id, block, exposed, all_of(columns)) |>
    pivot_longer(all_of(columns), names_to = "outcome", values_to = "y") |>
    mutate(
      horizon       = match(outcome, columns),
      block_horizon = interaction(block, horizon, drop = TRUE)
    )

  later_horizons <- seq_along(columns)[-1]
  change_names   <- paste0("change_", later_horizons)
  for (h in later_horizons) {
    stacked[[paste0("change_", h)]] <- stacked$exposed * (stacked$horizon == h)
  }

  fml <- as.formula(paste("y ~ exposed +", paste(change_names, collapse = " + "), "| block_horizon"))
  fit <- feols(fml, data = stacked, vcov = ~block, ssc = MODEL_SSC, fixef.rm = "none")

  for (h in seq_along(columns)) {
    expected <- fit_persistence(fixed, columns[h])$estimate
    actual   <- coef(fit)["exposed"] + if (h == 1L) 0 else coef(fit)[paste0("change_", h)]
    stopifnot(abs(expected - actual) < 1e-10)
  }

  jt <- wald(fit, keep = "^change_", print = FALSE)
  tibble(
    state     = state,
    profile   = profile,
    statistic = jt$stat,
    p_value   = jt$p,
    df1       = jt$df1,
    df2       = jt$df2
  )
}

fit_profile_horizons <- function(d, years, state, spec, seed_index) {
  followups <- spec$first_index:4L
  columns   <- paste0("y", followups)

  eligible <- d |>
    filter(history %in% c("0000", spec$history)) |>
    mutate(exposed = as.integer(history == spec$history))

  fixed <- eligible[complete.cases(eligible[columns]), ]

  results     <- list()
  differences <- list()
  records     <- list()

  for (j in followups) {
    h    <- j - spec$first_index + 1L
    year <- years[j]
    y    <- paste0("y", j)

    for (sample_name in c("fixed", "available")) {
      sample     <- if (sample_name == "fixed") fixed else eligible
      seed_index <- seed_index + 1L
      seed       <- if (sample_name == "fixed") seed_index else NA_integer_

      res <- fit_persistence(sample, y, seed) |>
        mutate(state = state, profile = spec$profile, sample = sample_name, horizon = h, year = year)

      if (sample_name == "fixed") {
        cli_inform(
          "{toupper(state)} {spec$profile} h={h} ({year}): N = {res$treated_n}/{res$control_n} | est = {sprintf('%+.1f', 100 * res$estimate)} pp"
        )
      }

      results[[length(results) + 1L]] <- res
      records[[length(records) + 1L]] <- extract_analysis_records(
        sample, y, state, spec$profile, sample_name, h, year
      )
    }

    if (h > 1L) {
      diff_sample <- mutate(fixed, change = .data[[y]] - .data[[columns[1]]])
      seed_index  <- seed_index + 1L
      differences[[length(differences) + 1L]] <- fit_persistence(diff_sample, "change", seed_index) |>
        mutate(state = state, profile = spec$profile, horizon = h, year = year)
    }
  }

  list(
    results     = results,
    differences = differences,
    records     = records,
    joint       = fit_joint_horizon_test(fixed, columns, state, spec$profile),
    seed_index  = seed_index
  )
}

fit_through_followup <- function(d, years, state, spec) {
  results <- list()
  records <- list()

  for (j in spec$first_index:4L) {
    prefix           <- substr(spec$history, 1L, j)
    observed_history <- substr(d$history, 1L, j)
    selected         <- observed_history %in% c(prefix, strrep("0", j))
    exposed          <- as.integer(observed_history == prefix)
    sample           <- d[selected, ] |> mutate(exposed = exposed[selected])
    h                <- j - spec$first_index + 1L
    year             <- years[j]
    y                <- paste0("y", j)

    results[[length(results) + 1L]] <- fit_persistence(sample, y) |>
      mutate(state = state, profile = spec$profile, sample = "through_followup", horizon = h, year = year)

    records[[length(records) + 1L]] <- extract_analysis_records(
      sample, y, state, spec$profile, "through_followup", h, year
    )
  }

  list(results = results, records = records)
}

# 3. Main build ----------------------------------------------------------------

build_persistence_horizons <- function() {
  cli_h1("Persistence horizons across consecutive open elections")

  results     <- list()
  differences <- list()
  records     <- list()
  joint       <- list()
  seed_index  <- 310000L

  for (state in c("raj", "up")) {
    panel <- load_persistence_panel(state)

    for (i in seq_len(nrow(persistence_specs))) {
      out        <- fit_profile_horizons(panel$data, panel$years, state, persistence_specs[i, ], seed_index)
      seed_index <- out$seed_index
      results     <- c(results, out$results)
      differences <- c(differences, out$differences)
      records     <- c(records, out$records)
      joint[[length(joint) + 1L]] <- out$joint
    }

    for (i in seq_len(nrow(persistence_specs))) {
      out     <- fit_through_followup(panel$data, panel$years, state, persistence_specs[i, ])
      results <- c(results, out$results)
      records <- c(records, out$records)
    }
  }

  results     <- bind_rows(results)
  differences <- bind_rows(differences) |> mutate(bootstrap_p_holm = p.adjust(bootstrap_p, method = "holm"))
  joint       <- bind_rows(joint)

  write_csv(results,            here("data/results/persistence_horizons.csv"))
  write_csv(differences,        here("data/results/persistence_horizon_changes.csv"))
  write_csv(joint,              here("data/results/persistence_horizon_joint_tests.csv"))
  write_parquet(bind_rows(records), here("data/persistence_horizon_analysis.parquet"))

  write_persistence_exhibits(results, differences)
  invisible(list(estimates = results, changes = differences, joint = joint))
}

# 4. Exhibits: Figure E1, Tables E1-E3, and manuscript macros ------------------

write_persistence_exhibits <- function(results, differences) {
  pp      <- function(x) sub("^-0\\.0$", "0.0", sprintf("%.1f", 100 * x))
  ci_text <- function(low, high) paste0("[", pp(low), ", ", pp(high), "]")

  save_fragment <- function(table, path) {
    table <- gsub("\\begin{table}", "", as.character(table), fixed = TRUE)
    table <- gsub("\\end{table}",   "", table,               fixed = TRUE)
    writeLines(trimws(table, which = "right"), path)
  }

  state_labels <- c(raj = "Rajasthan", up = "Uttar Pradesh")
  fixed <- results |>
    filter(sample == "fixed") |>
    mutate(
      State   = factor(state_labels[state], levels = state_labels),
      Profile = factor(profile, levels = persistence_specs$profile, labels = persistence_specs$label)
    )

  # Figure E1: forest plot across all three reservation histories
  forest_data <- fixed |>
    arrange(Profile, horizon, State) |>
    mutate(
      group   = as.character(Profile),
      label   = paste0(c("First", "Second", "Third")[horizon], ": ", State),
      display = fig_minus(paste0(pp(estimate), " ", ci_text(bootstrap_low, bootstrap_high)))
    )

  cursor   <- nrow(forest_data) + 2 * n_distinct(forest_data$group)
  headings <- list()
  forest_data$position <- NA_real_

  for (grp in unique(forest_data$group)) {
    selected                <- which(forest_data$group == grp)
    headings[[grp]]         <- tibble(label = grp, position = cursor)
    forest_data$position[selected] <- cursor - seq_along(selected)
    cursor                  <- cursor - length(selected) - 2
  }
  headings <- bind_rows(headings)

  left  <- -62
  right <- 23
  stopifnot(all(100 * forest_data$bootstrap_low > left), all(100 * forest_data$bootstrap_high < right))

  fig <- ggplot(forest_data, aes(x = 100 * estimate, y = position)) +
    geom_vline(xintercept = 0, color = FIG_STYLE$reference, linetype = "dashed", linewidth = FIG_STYLE$reference_width) +
    geom_linerange(
      aes(xmin = 100 * bootstrap_low, xmax = 100 * bootstrap_high),
      orientation = "y",
      linewidth   = FIG_STYLE$interval_width,
      color       = FIG_STYLE$interval
    ) +
    geom_point(color = FIG_STYLE$estimate, size = FIG_STYLE$point_size) +
    geom_text(aes(label = label),   x = left,  hjust = 0, size = FIG_STYLE$label_size, family = FIG_STYLE$family) +
    geom_text(aes(label = display), x = right, hjust = 0, size = FIG_STYLE$label_size, family = FIG_STYLE$family) +
    geom_text(
      data        = headings,
      aes(y = position, label = label),
      x           = left,
      inherit.aes = FALSE,
      hjust       = 0,
      fontface    = "bold",
      size        = FIG_STYLE$label_size,
      family      = FIG_STYLE$family
    ) +
    annotate("text", x = right, y = max(headings$position), label = "Estimate [95% CI]",
             hjust = 0, size = FIG_STYLE$label_size, family = FIG_STYLE$family) +
    scale_x_continuous(limits = c(-63, 55), breaks = seq(-20, 20, 10), labels = axis_minus, expand = c(0, 0)) +
    scale_y_continuous(breaks = NULL, expand = expansion(add = 0.6)) +
    labs(x = "Difference in women winning (percentage points)", y = NULL) +
    theme_pub() +
    theme(axis.ticks.y = element_blank(), plot.margin = margin(5, 3, 5, 3))

  ggsave(here("figs/persistence_horizons.pdf"), fig, width = FIG_WIDTH_FULL, height = 6.3, device = cairo_pdf)

  # Tables E1-E3
  history_label <- function(prof) {
    paste0(persistence_specs$history[match(prof, persistence_specs$profile)], "--0000")
  }

  fixed |>
    transmute(
      State,
      History             = history_label(profile),
      Election            = year,
      `N (T/C)`           = paste0(treated_n, "/", control_n),
      `Mixed blocks`      = mixed_clusters,
      `Women T/C (\\%)`   = sprintf("%.1f/%.1f", 100 * treated_mean, 100 * control_mean),
      `Estimate (pp)`     = pp(estimate),
      `95\\% interval`    = ci_text(bootstrap_low, bootstrap_high)
    ) |>
    kbl(format = "latex", booktabs = TRUE, escape = FALSE) |>
    kable_styling(font_size = 8, latex_options = "scale_down") |>
    save_fragment(here("tabs/persistence_horizons.tex"))

  differences |>
    transmute(
      State            = state_labels[state],
      History          = history_label(profile),
      Comparison       = if_else(horizon == 2L, "Second minus first", "Third minus first"),
      `Change (pp)`    = pp(estimate),
      `95\\% interval` = ci_text(bootstrap_low, bootstrap_high),
      `Bootstrap p`    = format_p_value(bootstrap_p),
      `Holm p`         = format_p_value(bootstrap_p_holm)
    ) |>
    kbl(format = "latex", booktabs = TRUE, escape = FALSE) |>
    kable_styling(font_size = 8, latex_options = "scale_down") |>
    save_fragment(here("tabs/persistence_horizon_changes.tex"))

  results |>
    filter(profile == "quota2005" | year == 2015L) |>
    arrange(
      state,
      match(profile, persistence_specs$profile),
      year,
      match(sample, c("fixed", "available", "through_followup"))
    ) |>
    transmute(
      State                    = state_labels[state],
      History                  = history_label(profile),
      Sample                   = recode(sample, fixed = "Same GPs", available = "Available outcomes", through_followup = "Open through followup"),
      Election                 = year,
      `N (T/C)`                = paste0(treated_n, "/", control_n),
      `Estimate (pp)`          = pp(estimate),
      `Cluster 95\\% interval` = ci_text(conf_low, conf_high)
    ) |>
    kbl(format = "latex", booktabs = TRUE, escape = FALSE) |>
    kable_styling(font_size = 8, latex_options = "scale_down") |>
    save_fragment(here("tabs/persistence_horizon_sensitivity.tex"))

  # LaTeX macros for manuscript inline numbers
  numbers <- character()
  for (state in names(state_labels)) {
    st_code <- if (state == "raj") "Raj" else "Up"

    for (h in 1:3) {
      row    <- fixed |> filter(.data$state == .env$state, profile == "quota2005", horizon == h)
      prefix <- paste0("persist", st_code, c("First", "Second", "Third")[h])
      numbers[prefix]                     <- pp(row$estimate)
      numbers[paste0(prefix, "Interval")] <- ci_text(row$bootstrap_low, row$bootstrap_high)
      numbers[paste0(prefix, "N")]        <- format(row$n, big.mark = ",", trim = TRUE)
    }

    for (prof in c("quota2010", "quota2005and2010")) {
      profile_name <- if (prof == "quota2010") "Later" else "Double"

      for (h in 1:2) {
        row    <- fixed |> filter(.data$state == .env$state, profile == prof, horizon == h)
        prefix <- paste0("persist", st_code, profile_name, c("First", "Second")[h])
        numbers[prefix]                     <- pp(row$estimate)
        numbers[paste0(prefix, "Interval")] <- ci_text(row$bootstrap_low, row$bootstrap_high)
      }

      for (sampling in c("available", "through_followup")) {
        s_row    <- results |> filter(.data$state == .env$state, profile == prof, sample == sampling, year == 2015L)
        s_prefix <- paste0("persist", st_code, profile_name, if (sampling == "available") "Available" else "Through")
        numbers[s_prefix]                     <- pp(s_row$estimate)
        numbers[paste0(s_prefix, "Interval")] <- ci_text(s_row$conf_low, s_row$conf_high)
      }

      row    <- differences |> filter(.data$state == .env$state, profile == prof)
      prefix <- paste0("persist", st_code, profile_name, "Change")
      numbers[prefix]                     <- pp(row$estimate)
      numbers[paste0(prefix, "Interval")] <- ci_text(row$bootstrap_low, row$bootstrap_high)
    }

    row    <- differences |> filter(.data$state == .env$state, profile == "quota2005", horizon == 3L)
    prefix <- paste0("persist", st_code, "Change")
    numbers[prefix]                     <- pp(row$estimate)
    numbers[paste0(prefix, "Interval")] <- ci_text(row$bootstrap_low, row$bootstrap_high)
    numbers[paste0(prefix, "P")]        <- format_p_value(row$bootstrap_p, latex = FALSE)
  }

  stopifnot(!anyNA(numbers))
  writeLines(paste0("\\newcommand{\\", names(numbers), "}{", numbers, "}"), here("tabs/persistence_horizon_numbers.tex"))
  cli_alert_success("Wrote Appendix E exhibits and persistence_horizon_numbers.tex")
}

if (sys.nframe() == 0L) {
  if ("--exhibits-only" %in% commandArgs(trailingOnly = TRUE)) {
    write_persistence_exhibits(
      read_csv(here("data/results/persistence_horizons.csv"), show_col_types = FALSE),
      read_csv(here("data/results/persistence_horizon_changes.csv"), show_col_types = FALSE)
    )
  } else {
    build_persistence_horizons()
  }
}
