# One estimate per city; repeated elections contribute to their city's average.
source(here::here("scripts/31_additional_evidence.R"), local = TRUE)
results <- here::here("data/results")
read_result <- function(filename) read_csv(file.path(results, filename), show_col_types = FALSE)

inputs <- read_result("additional_meta_inputs.csv") |>
  filter(setting %in% urban_settings)
mumbai <- read_result("mumbai_pooled_transitions.csv") |>
  filter(sample == "all five transitions", inference == "ward-clustered t") |>
  transmute(setting = "Mumbai", period = "five-transition average", estimate,
    standard_error = ward_cluster_se)
kolkata <- read_result("cities_inference.csv") |>
  filter(city == "Kolkata 2010-2015", sample == "main") |>
  transmute(setting = "Kolkata", period = "2010--2015", estimate, standard_error)
stopifnot(nrow(mumbai) == 1, nrow(kolkata) == 1, nrow(inputs) == 5)
updated <- bind_rows(filter(inputs, setting != "Mumbai"), mumbai)
specifications <- list(
  "Four cities, five Mumbai transitions" = updated,
  "Add Kolkata name-classified winners" = bind_rows(updated, kolkata),
  "Four cities, original Mumbai transition" = inputs
)
pooled <- bind_rows(lapply(specifications, function(d) appendix_meta(d)$summary),
  .id = "specification")
write_csv(pooled, file.path(results, "urban_ward_synthesis.csv"))

# The city-election table displays the same primary ward comparisons used above.
arms <- read_result("additional_urban_persistence_counts.csv") |>
  mutate(arm = if_else(prior_quota == 1, "prior_reserved", "prior_open")) |>
  select(setting, arm, n, women) |>
  tidyr::pivot_wider(names_from = arm, values_from = c(n, women), names_glue = "{arm}_{.value}")
other <- read_result("additional_urban_persistence.csv") |>
  filter(specification == "Unadjusted", !startsWith(setting, "Mumbai")) |>
  inner_join(arms, by = "setting", relationship = "one-to-one") |>
  tidyr::separate_wider_delim(setting, " ", names = c("city", "period"))
mumbai_rows <- read_result("mumbai_transitions.csv") |>
  filter(outcome_source %in% c("replication data", "winner matched to 2011 profile",
    "2013 councilor profile", "winner matched to 2018 profile") |
    (outcome_source == "reviewed winner" & startsWith(geography, "all wards"))) |>
  mutate(city = "Mumbai", period = paste(prior_year, year, sep = "--"))
kolkata_row <- read_result("cities_inference.csv") |>
  filter(city == "Kolkata 2010-2015", sample == "main") |>
  transmute(city = "Kolkata", period = "2010--2015", n, prior_reserved_n = left_n,
    prior_reserved_women = left_women, prior_open_n = right_n, prior_open_women = right_women,
    estimate, conf_low, conf_high)
table <- bind_rows(other, mumbai_rows, kolkata_row) |>
  select(city, period, n, prior_reserved_n, prior_reserved_women, prior_open_n,
    prior_open_women, estimate, conf_low, conf_high) |> arrange(city, period)
stopifnot(!anyDuplicated(table[c("city", "period")]), nrow(table) == 10L,
  all(table$n == table$prior_reserved_n + table$prior_open_n),
  all(abs(table$estimate - (table$prior_reserved_women / table$prior_reserved_n -
      table$prior_open_women / table$prior_open_n)) < 1e-10))
write_csv(table, file.path(results, "urban_ward_elections.csv"))
