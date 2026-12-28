source(here::here("scripts/lib/config.R"))
library(readr)
library(testthat)

raw_path <- here("../local_elections_up/data/raw/2005/up_gp_sarpanch_2005.csv")
if (!file.exists(raw_path)) {
  # run_all.R launches a separate Rscript, but make test shares one R process.
  if (sys.nframe() > 0L) skip("UP 2005 sibling raw CSV not present")
  message("Skipping UP 2005 raw reservation audit: sibling raw CSV not present.")
  quit(save = "no")
}
records <- read_parquet(up_path("linkage/gp_head_election_records.parquet")) |>
  filter(election_year == 2005)
panel <- read_parquet(election_panel_path("up", "up_05_10.parquet"))
catalog <- jsonlite::fromJSON(here("../local_elections_up/data/manual/catalogs/gp_enrichment.json"))
raw_hash <- digest::digest(file = raw_path, algo = "sha256")
stopifnot(identical(raw_hash, catalog$files[["data/raw/2005/up_gp_sarpanch_2005.csv"]]$sha256))
raw <- read_csv(raw_path, col_types = cols(.default = col_character()))
stopifnot(nrow(raw) == nrow(records))
raw <- raw[records$source_row_number, ]

clean <- function(x) {
  na_if(stringr::str_to_lower(stringr::str_squish(stringi::stri_trans_nfc(x))), "")
}
identified <- records |>
  transmute(district = clean(district_name_hindi), block = clean(block_name_hindi),
    gp = clean(gp_name_hindi), reserved_woman) |>
  filter(if_all(c(district, block, gp), ~ !is.na(.x)))
groups <- split(identified$reserved_woman,
  paste(identified$district, identified$block, identified$gp, sep = "\r"))
status <- vapply(groups, function(x) {
  values <- unique(na.omit(x))
  if (length(values) == 1L) as.integer(values) else NA_integer_
}, integer(1))

categories <- records |>
  count(reserved_raw, reserved_raw_english, reserved_caste, reserved_woman, name = "records")
caste <- records |>
  summarize(records = n(), known = sum(!is.na(reserved_woman)),
    women_reserved = sum(reserved_woman, na.rm = TRUE),
    share = mean(reserved_woman, na.rm = TRUE), .by = reserved_caste)
district <- records |>
  summarize(records = n(), known = sum(!is.na(reserved_woman)),
    women_reserved = sum(reserved_woman, na.rm = TRUE),
    share = mean(reserved_woman, na.rm = TRUE), .by = district_name_eng)
raw_woman <- grepl("महिल", raw$gp_reservation_status)
raw_labels <- tibble(raw_label = raw$gp_reservation_status, raw_woman,
  cleaned_label = records$reserved_raw, reserved_woman = records$reserved_woman) |>
  count(raw_label, raw_woman, cleaned_label, reserved_woman, name = "records")
rate <- function(label, values) {
  tibble(sample = label, n = length(values), known = sum(!is.na(values)),
    women_reserved = sum(values, na.rm = TRUE), share = mean(values, na.rm = TRUE))
}
analysis <- panel |>
  filter(treat_2010 == 0, !is.na(treat_2005), !is.na(female_winner_2010), !is.na(dist_block_2010))
stages <- bind_rows(
  rate("Standardized source records", records$reserved_woman),
  rate("Identified GPs with conflicts left unknown", status),
  rate("Linked 2005-2010 records", panel$treat_2005),
  rate("2010 open-election analysis", analysis$treat_2005))

test_that("Hindi labels, English labels, and analytical treatment agree", {
  known <- !is.na(records$reserved_woman)
  expect_equal(as.integer(grepl("महिल", records$reserved_raw[known])), records$reserved_woman[known])
  expect_equal(as.integer(grepl("Female", records$reserved_raw_english[known])), records$reserved_woman[known])
  expect_equal(panel$treat_2005,
    as.numeric(records$reserved_woman[match(panel$key_2005, records$election_gp_key)]))
  expect_equal(sum(records$reserved_woman, na.rm = TRUE), 23517)
  expect_equal(sum(!is.na(records$reserved_woman)), 50572)
  expect_equal(sum(raw_woman), 24020)
  expect_equal(sum(raw_woman & records$reserved_woman == 0, na.rm = TRUE), 0)
  expect_equal(sum(!raw_woman & records$reserved_woman == 1, na.rm = TRUE), 4)
})
test_that("the manuscript denominator and selected-sample count reproduce independently", {
  published <- read_csv(here("data/results/election_coverage.csv"), show_col_types = FALSE) |>
    filter(state == "Uttar Pradesh", year == 2005)
  expect_equal(length(status), published$identified_gps)
  expect_equal(sum(!is.na(status)), published$known_reservation_gps)
  expect_equal(sum(status, na.rm = TRUE), published$quota_gps)
  expect_equal(mean(status, na.rm = TRUE), published$quota_share)
  expect_equal(nrow(analysis), 28002)
  expect_equal(sum(analysis$treat_2005), 13343)
})

write_csv(categories, here("data/results/up_2005_reservation_labels.csv"))
write_csv(caste, here("data/results/up_2005_reservation_by_caste.csv"))
write_csv(district, here("data/results/up_2005_reservation_by_district.csv"))
write_csv(raw_labels, here("data/results/up_2005_reservation_cleaning.csv"))
write_csv(stages, here("data/results/up_2005_reservation_samples.csv"))
print(stages)
print(caste)

# These retrospective observations remain provisional and do not replace assignments.
etah_path <- here(paste0("../local_elections_up/data/extracted/",
  "etah_reservations_2010_normalized_v1/reservation_name_groups.parquet"))
stopifnot(identical(digest::digest(file = etah_path, algo = "sha256"),
  "7b665a7324ff79d7e27cee5a6da847ca2b1beceff1cea599e965dfaf96268fc8"))
etah <- read_parquet(etah_path) |>
  filter(year == 2005) |>
  mutate(key = paste(clean(block_unicode_candidate), clean(gp_name_unicode_candidate), sep = "\r")) |>
  add_count(key) |>
  filter(n == 1, !conflicting_nonblank_readings) |>
  select(-n)
local <- records |>
  filter(district_name_eng == "Etah") |>
  mutate(key = paste(clean(block_name_hindi), clean(gp_name_hindi), sep = "\r")) |>
  add_count(key) |>
  filter(n == 1) |>
  select(-n)
matched <- inner_join(etah, local, by = "key") |>
  mutate(agreement = as.integer(woman_reserved_candidate) == reserved_woman,
    winner_list_page = raw$page[source_row_number],
    retrospective_pages = vapply(source_pages, paste, character(1), collapse = ";")) |>
  select(election_gp_key, block_unicode_candidate, gp_name_unicode_candidate,
    reservation_raw_agreed, woman_reserved_candidate, reserved_raw, reserved_woman,
    agreement, winner_list_page, retrospective_pages, source_sha256, source_url,
    archive_capture, reservation_code_review_status, reservation_assignment_usable)
test_that("the independent Etah comparison preserves unique links and provisional status", {
  expect_equal(nrow(matched), 269)
  expect_equal(n_distinct(matched$election_gp_key), nrow(matched))
  expect_equal(sum(matched$agreement), 264)
  expect_equal(sum(matched$woman_reserved_candidate), 144)
  expect_equal(sum(matched$reserved_woman), 147)
  expect_true(all(!matched$reservation_assignment_usable))
})
write_csv(matched, here("data/results/up_2005_etah_source_comparison.csv"))
provenance <- tibble(
  path = c(raw_path, etah_path,
    here("../local_elections_up/data/raw/2005/g_pradhan.pdf"),
    up_path("linkage/gp_head_election_records.parquet")),
  role = c("Legacy extraction", "Provisional retrospective reservation observations",
    "Original winner-list PDF", "Pinned standardized election records")) |>
  mutate(sha256 = vapply(path, function(x) digest::digest(file = x, algo = "sha256"), character(1)),
    path = sub(paste0(here(), "/"), "", path, fixed = TRUE))
write_csv(provenance, here("data/results/up_2005_reservation_sources.csv"))
