# Unadjusted contrasts use the same estimator as the other municipal comparisons.
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})
source(here::here("scripts/lib/config.R"))
source(here::here("scripts/lib/binary_contrast.R"))

panel <- read_csv(pooled_path("data/maharashtra/release/mumbai/ward_transitions.csv"),
  show_col_types = FALSE)
citywide <- read_csv(pooled_path("data/maharashtra/release/mumbai/ward_crosswalk_2017_2026.csv"),
  col_select = c(ward_no, prior_ward_no, prior_quota, current_quota, prior_caste,
                 current_caste, female_reviewed, female_sec), show_col_types = FALSE)
stopifnot(nrow(citywide) == 227L, !anyDuplicated(citywide$ward_no), !anyDuplicated(citywide$prior_ward_no))
citywide <- citywide |>
  tidyr::pivot_longer(c(female_reviewed, female_sec), names_to = "outcome_source", values_to = "female") |>
  mutate(prior_year = 2017L, year = 2026L,
    geography = "all wards; best matching official boundary description",
    outcome_source = recode(outcome_source, female_reviewed = "reviewed winner",
                            female_sec = "SEC Statement 7 as reported"))
panel <- bind_rows(panel, citywide)
stopifnot(!anyDuplicated(panel[c("year", "ward_no", "geography", "outcome_source")]))
results <- here::here("data/results")
estimates <- panel |>
  filter(current_quota == 0, !is.na(female)) |>
  group_by(prior_year, year, geography, outcome_source) |>
  group_modify(function(d, key) {
    fit <- appendix_binary(d, "Mumbai")
    fit |> transmute(
      n, prior_reserved_n = sum(d$prior_quota == 1),
      prior_reserved_women = sum(d$female[d$prior_quota == 1]),
      prior_open_n = sum(d$prior_quota == 0),
      prior_open_women = sum(d$female[d$prior_quota == 0]),
      estimate, conf_low, conf_high
    )
  }) |> ungroup()
write_csv(estimates, file.path(results, "mumbai_transitions.csv"))

# Assignment is observed even when winner sex is missing or the later ward is reserved.
assignments <- panel |>
  distinct(prior_year, year, ward_no, geography, prior_quota, current_quota, current_caste)
stopifnot(!anyDuplicated(assignments[c("year", "geography", "ward_no")]))
assignment_tests <- assignments |>
  group_by(prior_year, year, geography) |>
  group_modify(function(d, key) {
    counts <- with(d, table(prior_quota, current_quota))
    chi <- chisq.test(counts) # Same continuity correction as 10_cities.R.
    stratified_p <- NA_real_
    if (!anyNA(d$current_caste)) {
      strata <- with(d, table(prior_quota, current_quota, current_caste))
      informative <- apply(strata, 3, function(m) all(rowSums(m) > 0, colSums(m) > 0))
      strata <- strata[, , informative, drop = FALSE]
      if (sum(informative) > 1) stratified_p <- mantelhaen.test(strata)$p.value
    }
    tibble(n = nrow(d),
      open_to_open = as.integer(counts["0","0"]), open_to_reserved = as.integer(counts["0","1"]),
      reserved_to_open = as.integer(counts["1","0"]), reserved_to_reserved = as.integer(counts["1","1"]),
      chi_squared = unname(chi$statistic), p_value = chi$p.value,
      p_within_later_caste = stratified_p)
  }) |> ungroup()
write_csv(assignment_tests, file.path(results, "mumbai_assignment_checks.csv"))

# Compare wards subject to the same caste reservation in the earlier (treatment) election.
adjusted <- panel |>
  filter(current_quota == 0, !is.na(female), !is.na(prior_caste)) |>
  group_by(prior_year, year, geography, outcome_source, prior_caste) |>
  filter(n_distinct(prior_quota) == 2) |>
  group_by(prior_year, year, geography, outcome_source) |>
  group_modify(function(d, key) {
    fit <- fixest::feols(female ~ prior_quota | prior_caste, data = d, vcov = "hetero", ssc = MODEL_SSC)
    ci <- confint(fit, "prior_quota")
    tibble(n = nrow(d), caste_groups = paste(sort(unique(d$prior_caste)), collapse = ", "),
      unadjusted_same_wards = mean(d$female[d$prior_quota == 1]) - mean(d$female[d$prior_quota == 0]),
      estimate = unname(coef(fit)["prior_quota"]), conf_low = as.numeric(ci[1, 1]), conf_high = as.numeric(ci[1, 2]))
  }) |> ungroup()
write_csv(adjusted, file.path(results, "mumbai_prior_caste_sensitivity.csv"))

# Repeated ward numbers identify clusters; historical boundary continuity varies by year.
primary <- panel |>
  filter(current_quota == 0, !is.na(female),
    outcome_source %in% c("replication data", "winner matched to 2011 profile",
      "2013 councilor profile", "winner matched to 2018 profile") |
      (outcome_source == "reviewed winner" & !is.na(prior_ward_no)))
stopifnot(!anyDuplicated(primary[c("year", "ward_no")]),
  all(primary$prior_ward_no[primary$year == 2026] == primary$ward_no[primary$year == 2026]))

pool_mumbai <- function(d, sample_label) {
  d$period <- factor(d$year)
  # Sum contrasts make the main quota coefficient the arithmetic mean of the election slopes.
  contrasts(d$period) <- contr.sum(nlevels(d$period))
  pooled <- lm(female ~ period * prior_quota, data = d)
  by_year <- d |> group_by(year) |>
    summarise(gap = mean(female[prior_quota == 1]) - mean(female[prior_quota == 0]))
  gap <- unname(coef(pooled)["prior_quota"])
  stopifnot(isTRUE(all.equal(gap, mean(by_year$gap))))
  cluster_count <- n_distinct(d$ward_no)
  se <- sqrt(sandwich::vcovCL(pooled, cluster = d$ward_no, type = "HC1")["prior_quota", "prior_quota"])
  set.seed(2026)
  dqrng::dqset.seed(2026)
  boot <- fwildclusterboot::boottest(pooled, param = "prior_quota", clustid = "ward_no",
    B = 9999, engine = "R", nthreads = 1, conf_int = TRUE)
  # Singletons have no within-ward variation. Report the actual fixed-effects sample.
  repeated <- d |> group_by(ward_no) |> filter(n() > 1) |> ungroup()
  within <- fixest::feols(female ~ prior_quota | year + ward_no, data = repeated,
    vcov = ~ward_no, ssc = MODEL_SSC)
  ci <- as.numeric(unlist(confint(within, "prior_quota")))
  boot_ci <- as.numeric(unlist(boot$conf_int))
  stopifnot(length(ci) == 2L, length(boot_ci) == 2L, all(is.finite(c(ci, boot_ci, se))))
  switchers <- repeated |> group_by(ward_no) |> summarise(switches = n_distinct(prior_quota) == 2)
  tibble(sample = sample_label,
    model = c("equal election weights", "equal election weights", "ward and election fixed effects"),
    inference = c("ward-clustered t", "ward wild bootstrap", "ward-clustered t"),
    observations = c(nrow(d), nrow(d), nobs(within)),
    wards = c(cluster_count, cluster_count, nrow(switchers)), switching_wards = sum(switchers$switches),
    estimate = c(gap, gap, unname(coef(within)["prior_quota"])),
    conf_low = c(gap - qt(.975, cluster_count - 1) * se, boot_ci[1], ci[1]),
    conf_high = c(gap + qt(.975, cluster_count - 1) * se, boot_ci[2], ci[2]))
}
pooled_estimates <- bind_rows(pool_mumbai(primary, "all five transitions"),
  pool_mumbai(filter(primary, year > 2002), "four later transitions"))
write_csv(pooled_estimates, file.path(results, "mumbai_pooled_transitions.csv"))
