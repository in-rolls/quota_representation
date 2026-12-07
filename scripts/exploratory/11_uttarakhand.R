# exploratory/11_uttarakhand.R
# Uttarakhand pradhan extension: quota dependence across elections and the short-term models
# Tests: Does a women's quota in one election raise the expected share of women
#   winning the seat when it is open in the next (including Haridwar on its separate 2010-2015 cycle)?
# Outcome: the name-based probability that the winner is a woman (see 02f). Effects
#   are on an expected share, estimated from names, not on recorded winner sex.
#
# Why a caste-transition specification. Uttarakhand rotates women's seats almost
# strictly within a caste category, and most GPs that are open (or reserved) twice
# running changed caste category in between. So seats open now with and without a
# prior quota differ in their caste history. Comparing within (previous category,
# current category) cells, as well as within blocks, removes that difference.
#
# Output: data/results/uttarakhand_transitions.csv, data/results/uttarakhand_chi_sq.tex,
#   data/results/uttarakhand_treatment_reg.tex, data/results/uttarakhand_balance_electoral.csv,
#   data/results/uttarakhand_support.csv, data/results/uttarakhand_short_term.tex,
#   data/results/uttarakhand_placebo.tex, data/results/uttarakhand_inference.csv,
#   figs/uttarakhand_short_term_coefplot.pdf

library(arrow)
library(dplyr)
library(fixest)
library(fwildclusterboot)
library(ggplot2)
library(here)
library(kableExtra)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/utils.R"))
setFixest_nthreads(1)

message("=== Uttarakhand pradhan ===")

uk_08_14 <- as.data.frame(read_parquet(here("data/uk/uk_08_14.parquet")))
uk_14_19 <- as.data.frame(read_parquet(here("data/uk/uk_14_19.parquet")))

uk_10_15 <- as.data.frame(read_parquet(here("data/uk/uk_10_15.parquet")))

DICT_UK <- c(
  "treat_2010" = "$\\text{Quota}_{2010}$", "treat_2015" = "$\\text{Quota}_{2015}$",
  "treat_2008" = "$\\text{Quota}_{2008}$", "treat_2014" = "$\\text{Quota}_{2014}$",
  "treat_2019" = "$\\text{Quota}_{2019}$", cluster_id = "(District, Block)",
  caste_transition = "Caste category transition", transition_id = "Caste category transition"
)
panels <- list(
  `2008-2014` = list(data = uk_08_14, prior = "treat_2008", current = "treat_2014", year = "2014", prior_year = "2008"),
  `2014-2019` = list(data = uk_14_19, prior = "treat_2014", current = "treat_2019", year = "2019", prior_year = "2014"),
  `2010-2015` = list(data = uk_10_15, prior = "treat_2010", current = "treat_2015", year = "2015", prior_year = "2010")
)

# =============================================================================
# Quota dependence: transition matrices, chi-squared and rotation regressions
# =============================================================================

transitions <- bind_rows(lapply(names(panels), function(name) {
  p <- panels[[name]]
  p$data |>
    count(prior = .data[[p$prior]], current = .data[[p$current]]) |>
    group_by(prior) |>
    mutate(share_of_prior = n / sum(n)) |>
    ungroup() |>
    mutate(period = name, .before = 1)
}))
write.csv(transitions, here("data/results/uttarakhand_transitions.csv"), row.names = FALSE)
print(transitions)

chi <- bind_rows(lapply(names(panels), function(name) {
  p <- panels[[name]]
  mat <- table(factor(p$data[[p$prior]], 0:1), factor(p$data[[p$current]], 0:1))
  test <- chisq.test(mat)
  data.frame(Comparison = name, statistic = unname(test$statistic), p.value = test$p.value, n = sum(mat))
}))
chi |>
  mutate(statistic = round(statistic, 2), p.value = signif(p.value, 2)) |>
  knitr::kable(
    format = "latex", booktabs = TRUE,
    col.names = c("Comparison", "Chi-Squared", "P-Value", "GPs"),
    caption = "Association Between Consecutive Quotas (Uttarakhand)", label = "chi_sq_uk"
  ) |>
  kableExtra::kable_styling(latex_options = c("hold_position"), font_size = 8) |>
  save_kable(here("data/results/uttarakhand_chi_sq.tex"))

rotation <- lapply(panels, function(p) {
  feols(as.formula(paste(p$current, "~", p$prior)),
    data = p$data, vcov = as.formula(paste0("~dist_block_", p$year)), ssc = MODEL_SSC, fixef.rm = "none"
  )
})
aer_etable(rotation,
  file = here("data/results/uttarakhand_treatment_reg.tex"), dict = DICT_UK,
  headers = list(names(panels)),
  notes = "Linear probability models of the current women's quota on the previous one, all linked GPs. Standard errors clustered by district-block."
)

# =============================================================================
# Electoral balance: earlier-election characteristics by current quota
# =============================================================================

balance <- bind_rows(lapply(names(panels), function(name) {
  p <- panels[[name]]
  bind_rows(lapply(c("female_winner", "dalit"), function(v) {
    var <- paste0(v, "_", p$prior_year)
    d <- p$data[!is.na(p$data[[var]]), ]
    test <- t.test(d[[var]] ~ d[[p$current]])
    data.frame(
      period = name, variable = var, quota_mean = mean(d[[var]][d[[p$current]] == 1]),
      open_mean = mean(d[[var]][d[[p$current]] == 0]), p_value = test$p.value, n = nrow(d)
    )
  }))
}))
write.csv(balance, here("data/results/uttarakhand_balance_electoral.csv"), row.names = FALSE)
print(balance)

# =============================================================================
# Support: open seats with and without a prior quota, by caste transition
# =============================================================================

open_seats <- lapply(panels, function(p) {
  d <- p$data[p$data[[p$current]] == 0 & !is.na(p$data[[paste0("female_winner_", p$year)]]), ]
  # fwildclusterboot reads fixed effects through a numeric model frame
  d$cluster_id <- as.integer(factor(d[[paste0("dist_block_", p$year)]]))
  d$transition_id <- as.integer(factor(d$caste_transition))
  d
})
support <- bind_rows(lapply(names(panels), function(name) {
  p <- panels[[name]]
  open_seats[[name]] |>
    group_by(caste_transition) |>
    summarise(
      open_seats = n(), prior_quota = sum(.data[[p$prior]] == 1), no_prior_quota = sum(.data[[p$prior]] == 0),
      .groups = "drop"
    ) |>
    mutate(period = name, .before = 1)
}))
write.csv(support, here("data/results/uttarakhand_support.csv"), row.names = FALSE)
print(support, n = Inf)

block_support <- bind_rows(lapply(names(panels), function(name) {
  p <- panels[[name]]
  open_seats[[name]] |>
    group_by(district = .data[[paste0("district_", p$year)]],
             block = .data[[paste0("block_", p$year)]]) |>
    summarise(prior_reserved = sum(.data[[p$prior]] == 1),
              prior_open = sum(.data[[p$prior]] == 0), .groups = "drop") |>
    mutate(period = name, both_arms = prior_reserved > 0 & prior_open > 0, .before = 1)
}))
write.csv(block_support, here("data/results/uttarakhand_block_support.csv"), row.names = FALSE)

# Sign-flip inference assumes independent blocks and sign symmetry of their
# null scores. After subtracting block means, a block with constant treatment
# contributes zero for every hypothesized effect.
haridwar_scores <- open_seats[["2010-2015"]] |>
  group_by(block_2015) |>
  summarise(
    xy = sum((treat_2010 - mean(treat_2010)) *
               (female_winner_2015 - mean(female_winner_2015))),
    xx = sum((treat_2010 - mean(treat_2010))^2), .groups = "drop"
  ) |>
  filter(xx > 0)
g <- nrow(haridwar_scores)
signs <- as.matrix(expand.grid(rep(list(c(-1, 1)), g)))
sign_floor <- 2 / nrow(signs)
stopifnot(g == 5L, sign_floor > 0.05)
haridwar_estimate <- sum(haridwar_scores$xy) / sum(haridwar_scores$xx)

# Under every null, the all-plus and all-minus assignments tie the observed
# absolute score. With five blocks that alone gives p >= 2/32. Thus the
# inverted two-sided 5% test accepts every real coefficient.
sign_results <- bind_rows(lapply(c(-1, 0, 1), function(null) {
  scores <- haridwar_scores$xy - null * haridwar_scores$xx
  draws <- abs(drop(signs %*% scores))
  observed <- draws[nrow(signs)]
  tolerance <- 8 * .Machine$double.eps * sum(abs(scores))
  extreme <- sum(draws >= observed - tolerance)
  stopifnot(extreme >= 2L)
  data.frame(period = "2010-2015", specification = "Block FE", null = null,
             estimate = haridwar_estimate, informative_blocks = g,
             sign_assignments = nrow(signs), extreme_or_tied = extreme,
             p_value = extreme / nrow(signs), minimum_possible_p = sign_floor,
             conf_low = -Inf, conf_high = Inf)
}))
write.csv(sign_results, here("data/results/uttarakhand_haridwar_sign_test.csv"), row.names = FALSE)

# =============================================================================
# Short-term models, with cluster, HC1 and wild cluster bootstrap inference
# =============================================================================

SPECS <- list(
  `No FE` = NULL,
  `Block FE` = "cluster_id",
  `Block + caste transition FE` = c("cluster_id", "transition_id")
)
models <- list()
rows <- list()
seed_base <- c("2008-2014" = 150000L, "2014-2019" = 150003L, "2010-2015" = 150006L)
for (name in names(panels)) {
  p <- panels[[name]]
  data <- open_seats[[name]]
  outcome <- paste0("female_winner_", p$year)
  for (spec in names(SPECS)) {
    fe <- SPECS[[spec]]
    formula <- as.formula(paste(outcome, "~", p$prior, if (length(fe)) paste("|", paste(fe, collapse = " + ")) else ""))
    model <- feols(formula, data = data, vcov = ~cluster_id, ssc = MODEL_SSC, fixef.rm = "none")
    stopifnot(nobs(model) == nrow(data))
    models[[paste(name, spec)]] <- model
    seed <- unname(seed_base[name]) + match(spec, names(SPECS))
    boot <- NULL
    if (length(fe)) {
      set.seed(seed)
      dqrng::dqset.seed(seed)
      boot <- boottest(model,
        param = p$prior, B = 9999, clustid = "cluster_id", fe = "cluster_id",
        type = "rademacher", impose_null = TRUE, p_val_type = "two-tailed", conf_int = TRUE,
        sign_level = 0.05, engine = "R", sampling = "dqrng", nthreads = 1, maxiter = 100,
        ssc = boot_ssc(adj = TRUE, fixef.K = "none", cluster.adj = TRUE, cluster.df = "conventional")
      )
      stopifnot(boot$N == nobs(model), abs(boot$point_estimate - coef(model)[[p$prior]]) < 1e-10)
    }
    treated <- data[[p$prior]] == 1
    for (variance in c("cluster", "HC1")) {
      fitted <- summary(model, vcov = if (variance == "cluster") ~cluster_id else "hetero", ssc = MODEL_SSC)
      rows[[length(rows) + 1L]] <- data.frame(
        state = "uk", period = name, specification = spec, outcome, contrast = p$prior, variance,
        n = nobs(model), clusters = n_distinct(data$cluster_id), left_n = sum(treated), right_n = sum(!treated),
        left_mean = mean(data[[outcome]][treated]), right_mean = mean(data[[outcome]][!treated]),
        estimate = coef(fitted)[[p$prior]], standard_error = se(fitted)[[p$prior]],
        p_value = pvalue(fitted)[[p$prior]],
        conf_low = confint(fitted)[p$prior, 1], conf_high = confint(fitted)[p$prior, 2],
        bootstrap_seed = if (is.null(boot)) NA_integer_ else seed,
        bootstrap_B = if (is.null(boot)) NA_integer_ else boot$boot_iter,
        bootstrap_p = if (is.null(boot)) NA_real_ else boot$p_val,
        bootstrap_low = if (is.null(boot)) NA_real_ else boot$conf_int[1],
        bootstrap_high = if (is.null(boot)) NA_real_ else boot$conf_int[2]
      )
    }
  }
}
inference <- bind_rows(rows)
stopifnot(abs(haridwar_estimate - inference$estimate[inference$period == "2010-2015" &
  inference$specification == "Block FE" & inference$variance == "cluster"]) < 1e-10)
write.csv(inference, here("data/results/uttarakhand_inference.csv"), row.names = FALSE)
print(filter(inference, variance == "cluster") |>
  select(period, specification, n, left_n, right_n, left_mean, right_mean, estimate, standard_error, bootstrap_p))

aer_etable(models,
  file = here("data/results/uttarakhand_short_term.tex"), dict = DICT_UK,
  keep = "%treat_",
  headers = list(sub(" (No FE|Block.*)$", "", names(models)), sub("^[0-9-]+ ", "", names(models))),
  notes = paste(
    "Outcome: the name-based probability that the pradhan is a woman (an expected share, inferred from the Devanagari name; the portal records no winner sex), among seats not reserved for women in the later election.",
    "Haridwar held separate elections in 2010 and 2015. Caste transition records the GP's caste category in the earlier and later elections. Standard errors clustered by district-block."
  )
)

# =============================================================================
# Placebo: does the later quota predict a woman's earlier win on open seats? (as in 05d)
# =============================================================================

placebo <- lapply(panels, function(p) {
  outcome <- paste0("female_winner_", p$prior_year)
  d <- p$data[p$data[[p$prior]] == 0 & !is.na(p$data[[outcome]]), ]
  block <- paste0("dist_block_", p$year)
  feols(as.formula(paste0(outcome, " ~ ", p$current, " | ", block, " + caste_transition")),
    data = d, vcov = as.formula(paste("~", block)), ssc = MODEL_SSC, fixef.rm = "none"
  )
})
aer_etable(placebo,
  file = here("data/results/uttarakhand_placebo.tex"),
  dict = c(DICT_UK, dist_block_2014 = "(District, Block)", dist_block_2015 = "(District, Block)", dist_block_2019 = "(District, Block)"),
  headers = list(names(panels)),
  notes = "Outcome: the name-based probability that the earlier pradhan is a woman, among seats open in that election, on the later quota, with block and caste-transition fixed effects. Standard errors clustered by district-block."
)

# =============================================================================
# Figure
# =============================================================================

plot_data <- inference |>
  filter(variance == "cluster") |>
  mutate(
    label = paste0(if_else(period == "2010-2015", "Haridwar ", ""), period, ", ", specification, "\n(", left_n, " prior-quota vs ", right_n, " no-quota open seats)"),
    sign_test = period == "2010-2015" & specification == "Block FE",
    label = if_else(sign_test, paste0(label, "\n95% sign-test set: all real values"), label),
    low = if_else(specification == "No FE", conf_low, bootstrap_low),
    high = if_else(specification == "No FE", conf_high, bootstrap_high)
  )
fig <- ggplot(plot_data, aes(x = estimate, y = label)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_errorbar(data = filter(plot_data, !sign_test), aes(xmin = low, xmax = high), orientation = "y", width = 0.2, color = COLORS_PUB[1]) +
  geom_point(size = 2, color = COLORS_PUB[1]) +
  labs(x = "Effect of prior quota on the share of women winning the open seat", y = NULL) +
  theme_pub()
ggsave(here("figs/uttarakhand_short_term_coefplot.pdf"), fig,
  width = FIG_WIDTH_FULL * 1.15, height = FIG_HEIGHT * 1.25, device = cairo_pdf
)
message("Uttarakhand outputs written to data/results/uttarakhand_* and figs/uttarakhand_short_term_coefplot.pdf")
