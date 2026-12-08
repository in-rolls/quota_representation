# 08_urban_ward_synthesis.R
# Synthesizes urban municipal ward and council-chairperson comparisons (one
# estimate per city; repeated elections averaged within city before meta-analysis)
# and exports the Chandigarh 2021 linked open-ward check.
#
# Outputs:
#   - tabs/urban_synthesis_numbers.tex
#   - data/results/urban_ward_synthesis.csv
#   - data/results/urban_ward_elections.csv
#   - data/results/chandigarh_2021_linked_open_wards.csv

library(dplyr)
library(tidyr)
library(readr)
library(arrow)
library(cli)
library(here)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/meta.R"))

results_dir <- here("data/results")
read_result <- function(filename) read_csv(file.path(results_dir, filename), show_col_types = FALSE)

# 1. Assemble city-level inputs and run urban meta-analysis --------------------

cli_h1("Urban ward and chairperson synthesis")

inputs <- read_result("additional_meta_inputs.csv") |>
  filter(setting %in% urban_settings)

mumbai <- read_result("mumbai_pooled_transitions.csv") |>
  filter(sample == "all five transitions", inference == "ward-clustered t") |>
  transmute(
    setting        = "Mumbai",
    period         = "five-transition average",
    estimate       = estimate,
    standard_error = ward_cluster_se
  )

kolkata <- read_result("cities_inference.csv") |>
  filter(city == "Kolkata 2010-2015", sample == "main") |>
  transmute(
    setting        = "Kolkata",
    period         = "2010--2015",
    estimate       = estimate,
    standard_error = standard_error
  )

heads <- read_result("up_urban_estimates.csv") |>
  filter(specification == "All linked heads") |>
  transmute(
    setting        = "Urban UP council chairpersons",
    period         = "2012--2017",
    estimate       = estimate,
    standard_error = standard_error
  )

later_delhi <- read_result("delhi_reserved_land_share.csv") |>
  filter(coverage_tolerance == 0.05) |>
  transmute(
    setting        = "Delhi",
    period         = paste(prior_year, year, sep = "--"),
    estimate       = estimate,
    standard_error = standard_error
  )

stopifnot(nrow(mumbai) == 1L, nrow(kolkata) == 1L, nrow(inputs) == 5L, nrow(heads) == 1L, nrow(later_delhi) == 2L)

updated <- bind_rows(filter(inputs, setting != "Mumbai"), mumbai)

specifications <- list(
  "All six settings, also including redrawn Delhi land-share slopes" = bind_rows(updated, kolkata, heads, later_delhi),
  "All observed settings, including Kolkata and UP chairpersons"     = bind_rows(updated, kolkata, heads),
  "Recorded or reviewed winners, including UP chairpersons"          = bind_rows(updated, heads),
  "Four cities, five Mumbai transitions"                             = updated,
  "Add Kolkata name-classified winners"                              = bind_rows(updated, kolkata),
  "Four cities, original Mumbai transition"                          = inputs
)

pooled <- bind_rows(lapply(specifications, \(d) appendix_meta(d)$summary), .id = "specification")
write_csv(pooled, file.path(results_dir, "urban_ward_synthesis.csv"))

# 2. Export manuscript macros --------------------------------------------------

manuscript <- pooled |>
  filter(
    specification %in% c(
      "Four cities, five Mumbai transitions",
      "All observed settings, including Kolkata and UP chairpersons"
    )
  ) |>
  mutate(label = if_else(settings == 4, "FourCity", "AllUrban"))

stopifnot(nrow(manuscript) == 2L, !anyDuplicated(manuscript$label))

numbers <- with(manuscript, c(
  sprintf("\\newcommand{\\%sDifference}{%.1f}",      label, 100 * estimate),
  sprintf("\\newcommand{\\%sInterval}{$[%.1f, %.1f]$}", label, 100 * conf_low, 100 * conf_high)
))
writeLines(tex_minus(numbers), here("tabs/urban_synthesis_numbers.tex"))

for (i in seq_len(nrow(manuscript))) {
  r <- manuscript[i, ]
  cli_inform("{r$label}: {sprintf('%+.1f', 100 * r$estimate)} pp [{sprintf('%.1f', 100 * r$conf_low)}, {sprintf('%.1f', 100 * r$conf_high)}]")
}

# 3. Export city-election table ------------------------------------------------

arms <- read_result("additional_urban_persistence_counts.csv") |>
  mutate(arm = if_else(prior_quota == 1, "prior_reserved", "prior_open")) |>
  select(setting, arm, n, women) |>
  pivot_wider(names_from = arm, values_from = c(n, women), names_glue = "{arm}_{.value}")

other <- read_result("additional_urban_persistence.csv") |>
  filter(specification == "Unadjusted", !startsWith(setting, "Mumbai")) |>
  inner_join(arms, by = "setting", relationship = "one-to-one") |>
  separate_wider_delim(setting, " ", names = c("city", "period"))

mumbai_rows <- read_result("mumbai_transitions.csv") |>
  filter(
    outcome_source %in% c(
      "replication data", "winner matched to 2011 profile",
      "2013 councilor profile", "winner matched to 2018 profile"
    ) | (outcome_source == "reviewed winner" & startsWith(geography, "all wards"))
  ) |>
  mutate(city = "Mumbai", period = paste(prior_year, year, sep = "--"))

kolkata_row <- read_result("cities_inference.csv") |>
  filter(city == "Kolkata 2010-2015", sample == "main") |>
  transmute(
    city                 = "Kolkata",
    period               = "2010--2015",
    n                    = n,
    prior_reserved_n     = left_n,
    prior_reserved_women = left_women,
    prior_open_n         = right_n,
    prior_open_women     = right_women,
    estimate             = estimate,
    conf_low             = conf_low,
    conf_high            = conf_high
  )

city_table <- bind_rows(other, mumbai_rows, kolkata_row) |>
  select(
    city, period, n,
    prior_reserved_n, prior_reserved_women,
    prior_open_n, prior_open_women,
    estimate, conf_low, conf_high
  ) |>
  arrange(city, period)

stopifnot(
  !anyDuplicated(city_table[c("city", "period")]),
  nrow(city_table) == 10L,
  all(city_table$n == city_table$prior_reserved_n + city_table$prior_open_n),
  all(abs(city_table$estimate - (
    city_table$prior_reserved_women / city_table$prior_reserved_n -
      city_table$prior_open_women / city_table$prior_open_n
  )) < 1e-10)
)
write_csv(city_table, file.path(results_dir, "urban_ward_elections.csv"))

# 4. Chandigarh 2021 linked open wards -----------------------------------------

chandigarh <- function(file) pooled_path(file.path("data/chandigarh/release", file))

outcomes <- read_csv(chandigarh("winner_outcomes_2021.csv"), show_col_types = FALSE)
links    <- read_csv(chandigarh("ward_links_2016_2021.csv"), show_col_types = FALSE) |>
  filter(relation %in% c("same listed extent", "contained"))
prior    <- read_parquet(chandigarh("ward_panel_2011_2016.parquet")) |>
  transmute(ward_2016 = as.integer(ward_no), prior_reserved = as.integer(reserved_woman_2016))

reviewed <- outcomes |>
  filter(woman_reserved == 0) |>
  inner_join(links, by = c("ward_no" = "ward_2021"), relationship = "one-to-one") |>
  left_join(prior,  by = "ward_2016",               relationship = "many-to-one") |>
  select(ward_no, winner_name, winner_woman, ward_2016, prior_reserved, relation)

stopifnot(nrow(reviewed) == 4L, !anyNA(reviewed), sum(reviewed$prior_reserved) == 1L)
write_csv(reviewed, file.path(results_dir, "chandigarh_2021_linked_open_wards.csv"))

cli_alert_success("Wrote urban synthesis CSVs, macros, and Chandigarh check")
