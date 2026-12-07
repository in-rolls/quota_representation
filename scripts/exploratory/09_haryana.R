# exploratory/09_haryana.R
# Haryana sarpanch extension: quota dependence across elections and the short-term models
# Tests: How does a prior women's quota relate to the expected share of women
#   winning an open seat in 2005, 2010 or 2016?
# Outcome: the name-based probability that the winner is a woman (see 02d). Effects
#   are on an expected share, estimated from names, not on recorded winner sex.
# Output: data/results/haryana_transitions.csv, data/results/haryana_chi_sq.tex,
#   data/results/haryana_treatment_reg.tex, data/results/haryana_balance_electoral.csv,
#   data/results/haryana_restriction_support.csv, data/results/haryana_short_term.tex,
#   data/results/haryana_placebo.tex, data/results/haryana_inference.csv,
#   figs/haryana_short_term_coefplot.pdf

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

message("=== Haryana sarpanch ===")

years <- c(2000, 2005, 2010, 2016, 2022)
periods <- paste(head(years, -1), tail(years, -1), sep = "-")
panels <- setNames(lapply(seq_along(periods), function(i) {
  a <- years[i]
  b <- years[i + 1L]
  file <- sprintf("hr_%02d_%02d.parquet", a %% 100, b %% 100)
  list(data = as.data.frame(read_parquet(here("data/hr", file))),
       prior = paste0("treat_", a), current = paste0("treat_", b), year = b)
}), periods)
DICT_HR <- c(
  setNames(paste0("$\\text{Quota}_{", years, "}$"), paste0("treat_", years)),
  setNames(rep("(District, Block)", length(years)), paste0("dist_block_", years))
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
write.csv(transitions, here("data/results/haryana_transitions.csv"), row.names = FALSE)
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
    caption = "Association Between Consecutive Quotas (Haryana)", label = "chi_sq_hr"
  ) |>
  kableExtra::kable_styling(latex_options = c("hold_position"), font_size = 8) |>
  save_kable(here("data/results/haryana_chi_sq.tex"))

rotation <- lapply(panels, function(p) {
  feols(as.formula(paste(p$current, "~", p$prior)),
    data = p$data, vcov = as.formula(paste0("~dist_block_", p$year)), ssc = MODEL_SSC, fixef.rm = "none"
  )
})
aer_etable(rotation,
  file = here("data/results/haryana_treatment_reg.tex"), dict = DICT_HR,
  headers = list(names(panels)),
  notes = "Linear probability models of the current women's quota on the previous one, all linked GPs. Standard errors clustered by district-block."
)

# =============================================================================
# Electoral balance: earlier-election characteristics by current quota
# =============================================================================

balance <- bind_rows(lapply(names(panels), function(name) {
  p <- panels[[name]]
  prior_year <- sub("treat_", "", p$prior)
  bind_rows(lapply(c("female_winner", "dalit"), function(v) {
    var <- paste0(v, "_", prior_year)
    d <- p$data[!is.na(p$data[[var]]), ]
    test <- t.test(d[[var]] ~ d[[p$current]])
    data.frame(
      period = name, variable = var, quota_mean = mean(d[[var]][d[[p$current]] == 1]),
      open_mean = mean(d[[var]][d[[p$current]] == 0]), p_value = test$p.value, n = nrow(d)
    )
  }))
}))
write.csv(balance, here("data/results/haryana_balance_electoral.csv"), row.names = FALSE)
print(balance)

# =============================================================================
# Districts where consecutive quotas look independent (as in 05b)
# =============================================================================

eligible_districts <- function(data, first, second, district) {
  p <- vapply(split(data, data[[district]]), function(d) {
    tab <- table(factor(d[[first]], levels = 0:1), factor(d[[second]], levels = 0:1))
    if (any(rowSums(tab) == 0) || any(colSums(tab) == 0)) {
      return(NA_real_)
    }
    suppressWarnings(chisq.test(tab, correct = FALSE)$p.value)
  }, numeric(1))
  list(selected = names(p)[!is.na(p) & p > 0.05], tested = sum(!is.na(p)), districts = length(p))
}

with_sample <- function(panel, data, sample) {
  panel$data <- data
  panel$sample <- sample
  panel
}

# The 2020 amendment restricted 2022 seats without a women's quota to people
# other than women. Assignment diagnostics still cover all linked seats.
estimated <- c("2000-2005", "2005-2010", "2010-2016")
samples <- list()
support <- list()
for (name in names(panels)) {
  p <- panels[[name]]
  open_to_both <- p$year < 2022 & p$data[[p$current]] == 0
  open <- p$data[open_to_both & !is.na(p$data[[paste0("female_winner_", p$year)]]), ]
  if (name %in% estimated) samples[[paste(name, "full")]] <- with_sample(p, open, "full")
  e <- eligible_districts(p$data, p$prior, p$current, paste0("district_", p$year))
  restricted <- open[open[[paste0("district_", p$year)]] %in% e$selected, ]
  support[[name]] <- data.frame(
    period = name, districts = e$districts, tested = e$tested,
    retained = length(e$selected), open_n = nrow(open), restricted_n = nrow(restricted)
  )
  if (name %in% estimated && nrow(restricted) > 0 && length(unique(restricted[[p$prior]])) == 2) {
    samples[[paste(name, "restricted")]] <- with_sample(p, restricted, "restricted")
  }
}
write.csv(bind_rows(support), here("data/results/haryana_restriction_support.csv"), row.names = FALSE)
print(bind_rows(support))

# =============================================================================
# Short-term models, with cluster, HC1 and wild cluster bootstrap inference
# =============================================================================

models <- list()
rows <- list()
# Reserve the published 2010-2016 seeds, independent of which samples qualify.
seed_base <- c("2010-2016" = 140000L, "2000-2005" = 140010L, "2005-2010" = 140020L)
for (id in names(samples)) {
  s <- samples[[id]]
  outcome <- paste0("female_winner_", s$year)
  block <- paste0("dist_block_", s$year)
  data <- s$data
  # fwildclusterboot extracts cluster labels through a numeric model frame.
  data$cluster_id <- as.integer(factor(data[[block]]))
  for (use_fe in c(FALSE, TRUE)) {
    formula <- as.formula(paste(outcome, "~", s$prior, if (use_fe) "| cluster_id" else ""))
    model <- feols(formula, data = data, vcov = ~cluster_id, ssc = MODEL_SSC, fixef.rm = "none")
    stopifnot(nobs(model) == nrow(data))
    models[[paste(id, if (use_fe) "FE" else "No FE")]] <- model
    seed <- unname(seed_base[sub(" .*", "", id)]) + 2L * (s$sample == "restricted") + 1L + use_fe
    boot <- NULL
    if (use_fe) {
      set.seed(seed)
      dqrng::dqset.seed(seed)
      boot <- boottest(model,
        param = s$prior, B = 9999, clustid = "cluster_id", fe = "cluster_id",
        type = "rademacher", impose_null = TRUE, p_val_type = "two-tailed", conf_int = TRUE,
        sign_level = 0.05, engine = "R", sampling = "dqrng", nthreads = 1, maxiter = 100,
        ssc = boot_ssc(adj = TRUE, fixef.K = "none", cluster.adj = TRUE, cluster.df = "conventional")
      )
      stopifnot(boot$N == nobs(model), abs(boot$point_estimate - coef(model)[[s$prior]]) < 1e-10)
    }
    treated <- data[[s$prior]] == 1
    for (variance in c("cluster", "HC1")) {
      fitted <- summary(model, vcov = if (variance == "cluster") ~cluster_id else "hetero", ssc = MODEL_SSC)
      rows[[length(rows) + 1L]] <- data.frame(
        state = "hr", period = sub(" .*", "", id), sample = s$sample, fixed_effects = use_fe,
        outcome, contrast = s$prior, variance, n = nobs(model),
        clusters = n_distinct(data$cluster_id), left_n = sum(treated), right_n = sum(!treated),
        left_mean = mean(data[[outcome]][treated]), right_mean = mean(data[[outcome]][!treated]),
        estimate = coef(fitted)[[s$prior]], standard_error = se(fitted)[[s$prior]],
        p_value = pvalue(fitted)[[s$prior]],
        conf_low = confint(fitted)[s$prior, 1], conf_high = confint(fitted)[s$prior, 2],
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
write.csv(inference, here("data/results/haryana_inference.csv"), row.names = FALSE)
print(filter(inference, variance == "cluster") |>
  select(period, sample, fixed_effects, n, left_n, left_mean, right_mean, estimate, standard_error, bootstrap_p))

aer_etable(models,
  file = here("data/results/haryana_short_term.tex"), dict = c(DICT_HR, cluster_id = "(District, Block)"),
  keep = "%treat_",
  headers = list(sub(" (No FE|FE)$", "", names(models)), sub(".* ", "", sub(" No FE$", " NoFE", names(models)))),
  notes = paste(
    "Outcome: the probability that the later sarpanch is a woman, inferred from the printed name, among seats open to women and men.",
    "We exclude links with conflicting source reservations in either election. The 2020 amendment made women ineligible for seats without a women's quota in 2022.",
    "Restricted samples keep districts whose descriptive independence test for consecutive quotas has p > 0.05. Standard errors clustered by district-block."
  )
)

# =============================================================================
# Placebo: does the later quota predict a woman's earlier win on open seats? (as in 05d)
# =============================================================================

placebo <- lapply(panels[estimated], function(p) {
  prior_year <- sub("treat_", "", p$prior)
  d <- p$data[p$data[[p$prior]] == 0 & !is.na(p$data[[paste0("female_winner_", prior_year)]]), ]
  block <- paste0("dist_block_", p$year)
  feols(as.formula(paste0("female_winner_", prior_year, " ~ ", p$current, " | ", block)),
    data = d, vcov = as.formula(paste("~", block)), ssc = MODEL_SSC, fixef.rm = "none"
  )
})
aer_etable(placebo,
  file = here("data/results/haryana_placebo.tex"),
  dict = DICT_HR, headers = list(estimated),
  notes = "Outcome: the name-based probability that the earlier sarpanch is a woman, among seats open in that election, on the later quota. Standard errors clustered by district-block."
)

# =============================================================================
# Figure
# =============================================================================

plot_data <- inference |>
  filter(variance == "cluster", fixed_effects) |>
  mutate(
    label = paste0(period, " ", sample, "\n(", left_n, " GPs with prior quota)"),
    low = coalesce(bootstrap_low, conf_low), high = coalesce(bootstrap_high, conf_high)
  )
fig <- ggplot(plot_data, aes(x = estimate, y = reorder(label, estimate))) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_errorbar(aes(xmin = low, xmax = high), orientation = "y", width = 0.2, color = COLORS_PUB[1]) +
  geom_point(size = 2, color = COLORS_PUB[1]) +
  labs(x = "Effect of prior quota on the expected share of women winning the open seat", y = NULL) +
  theme_pub()
ggsave(here("figs/haryana_short_term_coefplot.pdf"), fig,
  width = FIG_WIDTH_FULL, height = FIG_HEIGHT * 0.6, device = cairo_pdf
)
message("Haryana outputs written to data/results/haryana_* and figs/haryana_short_term_coefplot.pdf")
