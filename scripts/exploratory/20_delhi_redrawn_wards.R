# Compare women's wins in open Delhi wards against prior reservation of the mapped land.
# Mixed predecessor histories give a continuous exposure. Each later ward counts once.
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})
source(here::here("scripts/lib/config.R"))

wards <- bind_rows(lapply(c(2012L, 2017L, 2022L), function(year) {
  path <- sprintf("data/delhi/release/%d/winners.parquet", year)
  arrow::read_parquet(pooled_path(path)) |>
    transmute(year, ward = as.character(ward), quota = as.integer(quota), sex)
}))
stopifnot(!anyDuplicated(wards[c("year", "ward")]), !anyNA(wards$quota))
areas <- read_csv(pooled_path("data/delhi/release/ward_area_overlaps.csv"),
  col_types = cols(ward = col_character(), prior_ward = col_character()))
mapped <- areas |>
  left_join(wards |> select(prior_year = year, prior_ward = ward, prior_quota = quota),
    by = c("prior_year", "prior_ward"), relationship = "many-to-one")
stopifnot(!anyNA(mapped$prior_quota), all(mapped$overlap_m2 > 0))
open <- mapped |>
  summarise(coverage = sum(share_of_later),
    reserved_share = sum(overlap_m2 * prior_quota) / sum(overlap_m2),
    .by = c(prior_year, year, ward)) |>
  left_join(wards, by = c("year", "ward"), relationship = "one-to-one")
stopifnot(!anyNA(open$quota), all(open$sex %in% c("M", "F")),
  all(count(open, year)$n == c(272L, 250L)))
open <- open |> filter(quota == 0) |> mutate(female = as.integer(sex == "F"))

# Coverage is summed mapped area / later area. Gaps and overlapping polygons can move it
# below or above one. Show how tightening the allowable discrepancy changes the result.
fit_share <- function(d, tolerance) {
  kept <- filter(d, abs(coverage - 1) <= tolerance)
  fit <- lm(female ~ reserved_share, data = kept)
  slope <- unname(coef(fit)["reserved_share"])
  se <- sqrt(sandwich::vcovHC(fit, type = "HC2")["reserved_share", "reserved_share"])
  margin <- qt(.975, df.residual(fit)) * se
  tibble(coverage_tolerance = tolerance, open_wards = nrow(d), analyzed = nrow(kept),
    women = sum(kept$female), min_exposure = min(kept$reserved_share),
    max_exposure = max(kept$reserved_share), estimate = slope, standard_error = se,
    conf_low = slope - margin, conf_high = slope + margin)
}
comparisons <- open |> group_by(prior_year, year) |>
  group_modify(function(d, key) bind_rows(lapply(c(.05, .01, .10), function(t) fit_share(d, t)))) |>
  ungroup()
write_csv(comparisons, here::here("data/results/delhi_reserved_land_share.csv"))
