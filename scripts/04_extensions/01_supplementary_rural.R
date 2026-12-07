# Supplementary rural state extensions: Bihar, Haryana, Uttarakhand, Tamil Nadu,
# Jharkhand, and Telangana. Replaces six copy-pasted scripts with one runner.

library(arrow)
library(dplyr)
library(fixest)
library(fwildclusterboot)
library(ggplot2)
library(here)
library(kableExtra)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/utils.R"))
source(here("scripts/lib/inference.R"))
source(here("scripts/lib/state_suite.R"))
setFixest_nthreads(1)

default_caste_plot <- function(inference) {
  plot_data <- inference |>
    filter(variance == "cluster") |>
    mutate(
      label = paste0(period, ", ", specification, "\n(", left_n, " prior-quota vs ", right_n, " no-quota open seats)"),
      low = coalesce(bootstrap_low, conf_low), high = coalesce(bootstrap_high, conf_high)
    )
  ggplot(plot_data, aes(x = estimate, y = label)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
    geom_errorbar(aes(xmin = low, xmax = high), orientation = "y", width = 0.2, color = COLORS_PUB[1]) +
    geom_point(size = 2, color = COLORS_PUB[1]) +
    labs(x = "Effect of prior quota on the share of women winning the open seat", y = NULL) +
    theme_pub()
}

# 1. Bihar --------------------------------------------------------------------
bh_11_16_all <- as.data.frame(read_parquet(here("data/bh/bh_11_16.parquet")))
bh_16_21 <- as.data.frame(read_parquet(here("data/bh/bh_16_21.parquet")))
bh_11_16 <- filter(bh_11_16_all, !is.na(treat_2011))
bh_11_16_inclusive <- mutate(bh_11_16_all, treat_2011 = treat_2011_inclusive)

run_eligible_district_state(list(
  title = "Bihar Mukhiya",
  prefix = "bihar",
  state_code = "bh",
  panels = list(
    `2011-2016` = list(data = bh_11_16, prior = "treat_2011", current = "treat_2016", year = "2016"),
    `2016-2021` = list(data = bh_16_21, prior = "treat_2016", current = "treat_2021", year = "2021")
  ),
  estimated = "2011-2016",
  dict = c(
    "treat_2011" = "$\\text{Quota}_{2011}$", "treat_2016" = "$\\text{Quota}_{2016}$",
    "dist_block_2016" = "(District, Block)", "dist_block_2021" = "(District, Block)"
  ),
  chi_caption = "Chi-Squared Tests for Treatment Rotation (Bihar)",
  chi_label = "chi_sq_bh",
  rotation_notes = "Linear probability models of the current women's quota on the previous one, all linked GPs. Standard errors clustered by district-block.",
  balance_vars = c("female_winner", "obc", "dalit"),
  extra_samples_fn = function(samples, panels, with_sample) {
    inclusive_open <- filter(bh_11_16_inclusive, treat_2016 == 0, !is.na(female_winner_2016))
    samples[["2011-2016 inclusive"]] <- with_sample(panels[["2011-2016"]], inclusive_open, "inclusive_2011_labels")
    samples
  },
  seed_fn = function(id, s, use_fe, test_index) 130000L + test_index,
  short_term_notes = paste(
    "Outcome: woman elected Mukhiya in the later election, among seats not reserved for women in that election. Effects are estimated for 2011-2016 only; quotas carried over from 2016 to 2021.",
    "Restricted samples keep districts whose descriptive independence test for consecutive quotas has p > 0.05.",
    "Inclusive reads bare 2011 category labels as not reserved for women. Standard errors clustered by district-block."
  ),
  placebo_notes = "Outcome: woman elected in the earlier election, among seats open in that election, on the later quota. Standard errors clustered by district-block.",
  plot_label_fn = function(period, sample, left_n) {
    paste0(period, " ", sub("_2011_labels", " 2011 labels", sample), "\n(", left_n, " GPs with prior quota)")
  },
  plot_xlab = "Effect of prior quota on a woman winning the open seat"
))

# 2. Haryana ------------------------------------------------------------------
hr_years <- c(2000, 2005, 2010, 2016, 2022)
hr_periods <- paste(head(hr_years, -1), tail(hr_years, -1), sep = "-")
hr_panels <- setNames(lapply(seq_along(hr_periods), function(i) {
  a <- hr_years[i]
  b <- hr_years[i + 1L]
  file <- sprintf("hr_%02d_%02d.parquet", a %% 100, b %% 100)
  list(
    data = as.data.frame(read_parquet(here("data/hr", file))),
    prior = paste0("treat_", a), current = paste0("treat_", b), year = b
  )
}), hr_periods)
hr_seed_base <- c("2010-2016" = 140000L, "2000-2005" = 140010L, "2005-2010" = 140020L)

run_eligible_district_state(list(
  title = "Haryana sarpanch",
  prefix = "haryana",
  state_code = "hr",
  panels = hr_panels,
  estimated = c("2000-2005", "2005-2010", "2010-2016"),
  open_mask_fn = function(p) p$year < 2022 & p$data[[p$current]] == 0,
  dict = c(
    setNames(paste0("$\\text{Quota}_{", hr_years, "}$"), paste0("treat_", hr_years)),
    setNames(rep("(District, Block)", length(hr_years)), paste0("dist_block_", hr_years))
  ),
  chi_caption = "Association Between Consecutive Quotas (Haryana)",
  chi_label = "chi_sq_hr",
  rotation_notes = "Linear probability models of the current women's quota on the previous one, all linked GPs. Standard errors clustered by district-block.",
  balance_vars = c("female_winner", "dalit"),
  seed_fn = function(id, s, use_fe, test_index) {
    unname(hr_seed_base[sub(" .*", "", id)]) + 2L * (s$sample == "restricted") + 1L + use_fe
  },
  short_term_notes = paste(
    "Outcome: the probability that the later sarpanch is a woman, inferred from the printed name, among seats open to women and men.",
    "We exclude links with conflicting source reservations in either election. The 2020 amendment made women ineligible for seats without a women's quota in 2022.",
    "Restricted samples keep districts whose descriptive independence test for consecutive quotas has p > 0.05. Standard errors clustered by district-block."
  ),
  placebo_notes = "Outcome: the name-based probability that the earlier sarpanch is a woman, among seats open in that election, on the later quota. Standard errors clustered by district-block.",
  plot_label_fn = function(period, sample, left_n) {
    paste0(period, " ", sample, "\n(", left_n, " GPs with prior quota)")
  },
  plot_xlab = "Effect of prior quota on the expected share of women winning the open seat"
))

# 3. Uttarakhand --------------------------------------------------------------
uk_dict <- c(
  "treat_2010" = "$\\text{Quota}_{2010}$", "treat_2015" = "$\\text{Quota}_{2015}$",
  "treat_2008" = "$\\text{Quota}_{2008}$", "treat_2014" = "$\\text{Quota}_{2014}$",
  "treat_2019" = "$\\text{Quota}_{2019}$", cluster_id = "(District, Block)",
  caste_transition = "Caste category transition", transition_id = "Caste category transition"
)
uk_specs <- list(
  `No FE` = NULL,
  `Block FE` = "cluster_id",
  `Block + caste transition FE` = c("cluster_id", "transition_id")
)
uk_seed_base <- c("2008-2014" = 150000L, "2014-2019" = 150003L, "2010-2015" = 150006L)

run_caste_transition_state(list(
  title = "Uttarakhand pradhan",
  prefix = "uttarakhand",
  state_code = "uk",
  panels = list(
    `2008-2014` = list(data = as.data.frame(read_parquet(here("data/uk/uk_08_14.parquet"))), prior = "treat_2008", current = "treat_2014", year = "2014", prior_year = "2008"),
    `2014-2019` = list(data = as.data.frame(read_parquet(here("data/uk/uk_14_19.parquet"))), prior = "treat_2014", current = "treat_2019", year = "2019", prior_year = "2014"),
    `2010-2015` = list(data = as.data.frame(read_parquet(here("data/uk/uk_10_15.parquet"))), prior = "treat_2010", current = "treat_2015", year = "2015", prior_year = "2010")
  ),
  specs = uk_specs,
  dict = uk_dict,
  placebo_dict = c(uk_dict, dist_block_2014 = "(District, Block)", dist_block_2015 = "(District, Block)", dist_block_2019 = "(District, Block)"),
  chi_caption = "Association Between Consecutive Quotas (Uttarakhand)",
  chi_label = "chi_sq_uk",
  rotation_notes = "Linear probability models of the current women's quota on the previous one, all linked GPs. Standard errors clustered by district-block.",
  balance_vars = c("female_winner", "dalit"),
  extra_open_hook = function(panels, open_seats) {
    block_support <- bind_rows(lapply(names(panels), function(name) {
      p <- panels[[name]]
      open_seats[[name]] |>
        group_by(district = .data[[paste0("district_", p$year)]], block = .data[[paste0("block_", p$year)]]) |>
        summarise(prior_reserved = sum(.data[[p$prior]] == 1), prior_open = sum(.data[[p$prior]] == 0), .groups = "drop") |>
        mutate(period = name, both_arms = prior_reserved > 0 & prior_open > 0, .before = 1)
    }))
    write.csv(block_support, here("data/results/uttarakhand_block_support.csv"), row.names = FALSE)

    haridwar_scores <- open_seats[["2010-2015"]] |>
      group_by(block_2015) |>
      summarise(
        xy = sum((treat_2010 - mean(treat_2010)) * (female_winner_2015 - mean(female_winner_2015))),
        xx = sum((treat_2010 - mean(treat_2010))^2), .groups = "drop"
      ) |>
      filter(xx > 0)
    g <- nrow(haridwar_scores)
    signs <- as.matrix(expand.grid(rep(list(c(-1, 1)), g)))
    sign_floor <- 2 / nrow(signs)
    stopifnot(g == 5L, sign_floor > 0.05)
    haridwar_estimate <- sum(haridwar_scores$xy) / sum(haridwar_scores$xx)
    sign_results <- bind_rows(lapply(c(-1, 0, 1), function(null) {
      scores <- haridwar_scores$xy - null * haridwar_scores$xx
      draws <- abs(drop(signs %*% scores))
      observed <- draws[nrow(signs)]
      tolerance <- 8 * .Machine$double.eps * sum(abs(scores))
      extreme <- sum(draws >= observed - tolerance)
      stopifnot(extreme >= 2L)
      data.frame(
        period = "2010-2015", specification = "Block FE", null = null,
        estimate = haridwar_estimate, informative_blocks = g,
        sign_assignments = nrow(signs), extreme_or_tied = extreme,
        p_value = extreme / nrow(signs), minimum_possible_p = sign_floor,
        conf_low = -Inf, conf_high = Inf
      )
    }))
    write.csv(sign_results, here("data/results/uttarakhand_haridwar_sign_test.csv"), row.names = FALSE)
    haridwar_estimate
  },
  post_inference_check = function(inference, haridwar_estimate) {
    stopifnot(abs(haridwar_estimate - inference$estimate[
      inference$period == "2010-2015" & inference$specification == "Block FE" & inference$variance == "cluster"
    ]) < 1e-10)
  },
  seed_fn = function(name, spec, test_index) unname(uk_seed_base[name]) + match(spec, names(uk_specs)),
  short_term_headers = function(nms) list(sub(" (No FE|Block.*)$", "", nms), sub("^[0-9-]+ ", "", nms)),
  short_term_notes = paste(
    "Outcome: the name-based probability that the pradhan is a woman (an expected share, inferred from the Devanagari name; the portal records no winner sex), among seats not reserved for women in the later election.",
    "Haridwar held separate elections in 2010 and 2015. Caste transition records the GP's caste category in the earlier and later elections. Standard errors clustered by district-block."
  ),
  placebo_notes = "Outcome: the name-based probability that the earlier pradhan is a woman, among seats open in that election, on the later quota, with block and caste-transition fixed effects. Standard errors clustered by district-block.",
  build_plot = function(inference) {
    plot_data <- inference |>
      filter(variance == "cluster") |>
      mutate(
        label = paste0(if_else(period == "2010-2015", "Haridwar ", ""), period, ", ", specification, "\n(", left_n, " prior-quota vs ", right_n, " no-quota open seats)"),
        sign_test = period == "2010-2015" & specification == "Block FE",
        label = if_else(sign_test, paste0(label, "\n95% sign-test set: all real values"), label),
        low = if_else(specification == "No FE", conf_low, bootstrap_low),
        high = if_else(specification == "No FE", conf_high, bootstrap_high)
      )
    ggplot(plot_data, aes(x = estimate, y = label)) +
      geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
      geom_errorbar(data = filter(plot_data, !sign_test), aes(xmin = low, xmax = high), orientation = "y", width = 0.2, color = COLORS_PUB[1]) +
      geom_point(size = 2, color = COLORS_PUB[1]) +
      labs(x = "Effect of prior quota on the share of women winning the open seat", y = NULL) +
      theme_pub()
  },
  fig_width = FIG_WIDTH_FULL * 1.15,
  fig_height = FIG_HEIGHT * 1.25
))

# 4. Tamil Nadu ---------------------------------------------------------------
tn <- as.data.frame(read_parquet(here("data/tn/tn_11_later.parquet")))
run_caste_transition_state(list(
  title = "Tamil Nadu village panchayat president",
  prefix = "tamil_nadu",
  state_code = "tn",
  panels = list(`2011-2019/21` = list(data = tn, prior = "treat_2011", current = "treat_later", year = "later", prior_year = "2011")),
  specs = uk_specs,
  dict = c(
    "treat_2011" = "$\\text{Quota}_{2011}$", "treat_later" = "$\\text{Quota}_{2019/21}$",
    cluster_id = "(District, Union)", dist_block_later = "(District, Union)",
    caste_transition = "Caste category transition", transition_id = "Caste category transition"
  ),
  chi_caption = "Chi-Squared Tests for Treatment Rotation (Tamil Nadu)",
  chi_label = "chi_sq_tn",
  rotation_notes = "Linear probability models of the later women's quota on the 2011 one, all linked seats. Standard errors clustered by district-union.",
  balance_vars = c("female_winner", "dalit"),
  seed_fn = function(name, spec, test_index) 160000L + test_index,
  short_term_headers = function(nms) list(sub(" (No FE|Block.*)$", "", nms), sub("^[0-9-]+ ", "", nms)),
  short_term_notes = paste(
    "Outcome: the winner is a woman (recorded sex on the SEC result sheet), among seats not reserved for women in the later election (2019, or 2021 in the nine new districts).",
    "Caste transition: the GP's caste category in the earlier and later elections. Standard errors clustered by district-block."
  ),
  placebo_notes = "Outcome: the 2011 winner is a woman (recorded sex), among seats open in 2011, on the later quota, with union and caste-transition fixed effects. Standard errors clustered by district-union.",
  build_plot = default_caste_plot,
  fig_width = FIG_WIDTH_FULL * 1.15,
  fig_height = FIG_HEIGHT * 0.9
))

# 5. Jharkhand ----------------------------------------------------------------
jh <- as.data.frame(read_parquet(here("data/jh/jh_15_22.parquet")))
RECALL_ST <- c(`2015` = 0.876, `2022` = 0.888)
rescale_st <- function(p, caste, year) ifelse(caste %in% "ST", pmin(1, p / RECALL_ST[[year]]), p)
jh_rescaled <- jh |>
  mutate(
    female_winner_2015 = rescale_st(female_winner_2015, caste_2015, "2015"),
    female_winner_2022 = rescale_st(female_winner_2022, caste_2022, "2022")
  )
jh_panel <- function(data) list(data = data, prior = "treat_2015", current = "treat_2022", year = "2022", prior_year = "2015")

run_caste_transition_state(list(
  title = "Jharkhand mukhiya",
  prefix = "jharkhand",
  state_code = "jh",
  panels = list(
    `All seats` = jh_panel(jh),
    `Non-ST seats` = jh_panel(jh |> filter(caste_2022 != "ST", caste_2015 != "ST")),
    `ST rescaled` = jh_panel(jh_rescaled)
  ),
  specs = uk_specs,
  dict = c(
    "treat_2015" = "$\\text{Quota}_{2015}$", "treat_2022" = "$\\text{Quota}_{2022}$",
    cluster_id = "(District, Block)", dist_block_2022 = "(District, Block)",
    caste_transition = "Caste category transition", transition_id = "Caste category transition"
  ),
  chi_caption = "Chi-Squared Tests for Treatment Rotation (Jharkhand)",
  chi_label = "chi_sq_jh",
  rotation_notes = "Linear probability models of the 2022 women's quota on the 2015 one, all linked seats. Standard errors clustered by district-block.",
  balance_vars = c("female_winner", "st"),
  seed_fn = function(name, spec, test_index) 170000L + test_index,
  short_term_headers = function(nms) list(sub(" (No FE|Block.*)$", "", nms), sub("^[0-9-]+ ", "", nms)),
  short_term_notes = paste(
    "Outcome: the name-based probability that the 2022 mukhiya is a woman (an expected share; Form 23 records no winner sex), among seats not reserved for women in 2022. Non-ST: seats not reserved for ST in either year. ST rescaled: ST seats' probability divided by the model's ST women's-seat recall.",
    "Caste transition: the GP's caste category in the earlier and later elections. Standard errors clustered by district-block."
  ),
  placebo_notes = "Outcome: the name-based probability that the 2015 mukhiya is a woman, among seats open in 2015, on the 2022 quota, with block and caste-transition fixed effects. Standard errors clustered by district-block.",
  build_plot = default_caste_plot,
  fig_width = FIG_WIDTH_FULL * 1.15,
  fig_height = FIG_HEIGHT * 0.9
))

# 6. Telangana ----------------------------------------------------------------
tg <- as.data.frame(read_parquet(here("data/tg/tg_19_25.parquet")))
tg_threshold <- tg |>
  mutate(
    female_winner_2019 = as.numeric(female_winner_2019 >= 0.5),
    female_winner_2025 = as.numeric(female_winner_2025 >= 0.5)
  )
tg_panel <- function(data) list(data = data, prior = "treat_2019", current = "treat_2025", year = "2025", prior_year = "2019")

run_caste_transition_state(list(
  title = "Telangana sarpanch",
  prefix = "telangana",
  state_code = "tg",
  panels = list(
    `All seats` = tg_panel(tg),
    `Both routes` = tg_panel(tg |> filter(link_pass == "code_and_name")),
    `Thresholded at 0.5` = tg_panel(tg_threshold)
  ),
  specs = list(
    `No FE` = NULL,
    `Mandal FE` = "cluster_id",
    `Mandal + caste transition FE` = c("cluster_id", "transition_id")
  ),
  dict = c(
    "treat_2019" = "$\\text{Quota}_{2019}$", "treat_2025" = "$\\text{Quota}_{2025}$",
    cluster_id = "(District, Mandal)", dist_block_2025 = "(District, Mandal)",
    caste_transition = "Caste category transition", transition_id = "Caste category transition"
  ),
  chi_caption = "Chi-Squared Tests for Treatment Rotation (Telangana)",
  chi_label = "chi_sq_tg",
  rotation_notes = "Linear probability models of the 2025 women's quota on the 2019 one, all linked seats. Standard errors clustered by district-mandal.",
  balance_vars = c("female_winner"),
  seed_fn = function(name, spec, test_index) 180000L + test_index,
  short_term_headers = function(nms) list(sub(" (No FE|Mandal.*)$", "", nms), sub("^[0-9-]+ ", "", nms)),
  short_term_notes = paste(
    "Outcome: the name-based probability that the 2025 sarpanch is a woman (an expected share; neither source records the winner's sex), among seats not reserved for women in 2025. Both routes: seat pairs linked by both the commission's GP code and the GP name. Thresholded: the probability set to 1 at or above 0.5 and 0 below.",
    "Caste transition: the GP's caste category in the earlier and later elections. Standard errors clustered by district-mandal."
  ),
  placebo_notes = "Outcome: the name-based probability that the 2019 sarpanch is a woman, among seats open in 2019, on the 2025 quota, with mandal and caste-transition fixed effects. Standard errors clustered by district-mandal.",
  build_plot = default_caste_plot,
  fig_width = FIG_WIDTH_FULL * 1.15,
  fig_height = FIG_HEIGHT * 0.9
))
