# One estimate per city; repeated elections contribute to their city's average.
source(here::here("scripts/04_extensions/06_additional_evidence.R"), local = TRUE)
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
heads <- read_result("up_urban_estimates.csv") |>
  filter(specification == "All linked heads") |>
  transmute(setting = "Urban UP council chairpersons", period = "2012--2017",
    estimate, standard_error)
stopifnot(nrow(heads) == 1)
later_delhi <- read_result("delhi_reserved_land_share.csv") |>
  filter(coverage_tolerance == .05) |>
  transmute(setting = "Delhi", period = paste(prior_year, year, sep = "--"), estimate, standard_error)
stopifnot(nrow(later_delhi) == 2L)
specifications <- list(
  "All six settings, also including redrawn Delhi land-share slopes" =
    bind_rows(updated, kolkata, heads, later_delhi),
  "All observed settings, including Kolkata and UP chairpersons" = bind_rows(updated, kolkata, heads),
  "Recorded or reviewed winners, including UP chairpersons" = bind_rows(updated, heads),
  "Four cities, five Mumbai transitions" = updated,
  "Add Kolkata name-classified winners" = bind_rows(updated, kolkata),
  "Four cities, original Mumbai transition" = inputs
)
pooled <- bind_rows(lapply(specifications, function(d) appendix_meta(d)$summary),
  .id = "specification")
write_csv(pooled, file.path(results, "urban_ward_synthesis.csv"))

# Keep the appendix's two comparisons tied to the rows in the public results file.
manuscript <- pooled |>
  filter(specification %in% c("Four cities, five Mumbai transitions",
    "All observed settings, including Kolkata and UP chairpersons")) |>
  mutate(label = if_else(settings == 4, "FourCity", "AllUrban"))
stopifnot(nrow(manuscript) == 2L, !anyDuplicated(manuscript$label))
numbers <- with(manuscript, c(
  sprintf("\\newcommand{\\%sDifference}{%.1f}", label, 100 * estimate),
  sprintf("\\newcommand{\\%sInterval}{$[%.1f, %.1f]$}", label, 100 * conf_low, 100 * conf_high)
))
writeLines(tex_minus(numbers), here::here("tabs/urban_synthesis_numbers.tex"))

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

# Boundary schedules identify a single predecessor for four open Chandigarh wards.
chandigarh <- function(file) pooled_path(file.path("data/chandigarh/release", file))
outcomes <- read_csv(chandigarh("winner_outcomes_2021.csv"), show_col_types = FALSE)
links <- read_csv(chandigarh("ward_links_2016_2021.csv"), show_col_types = FALSE) |>
  filter(relation %in% c("same listed extent", "contained"))
prior <- arrow::read_parquet(chandigarh("ward_panel_2011_2016.parquet")) |>
  transmute(ward_2016 = as.integer(ward_no), prior_reserved = as.integer(reserved_woman_2016))
reviewed <- outcomes |> filter(woman_reserved == 0) |>
  inner_join(links, by = c("ward_no" = "ward_2021"), relationship = "one-to-one") |>
  left_join(prior, by = "ward_2016", relationship = "many-to-one") |>
  select(ward_no, winner_name, winner_woman, ward_2016, prior_reserved, relation)
stopifnot(nrow(reviewed) == 4L, !anyNA(reviewed), sum(reviewed$prior_reserved) == 1L)
write_csv(reviewed, file.path(results, "chandigarh_2021_linked_open_wards.csv"))
