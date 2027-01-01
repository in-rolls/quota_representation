# Run in quota_representation with the path to the unzipped SHRUG 2.0 Stata file.
path <- commandArgs(TRUE)[1]
stopifnot(digest::digest(file = path, algo = "sha256") ==
  "95d2e08288d228f1e0f0686b4da18caf48c2335ab8dacafeda3e34aac5aca037")
# Stop before the production script writes tables for both states.
source_lines <- readLines("scripts/02_main/10_short_term_covariates.R")
end <- grep("^# 3. Run checks", source_lines)
stopifnot(length(end) == 1)
eval(parse(text = source_lines[seq_len(end - 1)]))
source("scripts/lib/census.R")
fields <- CENSUS_AVAILABILITY
vd <- haven::read_dta(path, col_select = all_of(c("shrid2", fields))) |> haven::zap_labels()
links <- read_csv(local_source_path("data/shrug_gp_xwalk/data/shrug_LGD_matched.csv"),
                  show_col_types = FALSE) |>
  filter(tolower(state_name) == "uttar pradesh", !is.na(LGD_code)) |>
  select(LGD_code, shrid2)
stopifnot(!anyDuplicated(vd$shrid2), !anyDuplicated(links$shrid2))
facilities <- links |>
  left_join(vd, by = "shrid2") |>
  group_by(LGD_code) |>
  summarize(across(all_of(fields), census_availability), .groups = "drop")
archive <- read_csv("data/results/short_term_sample_comparisons.csv", show_col_types = FALSE)
results <- list()
for (period_id in c("05_10", "10_15", "15_21")) {
  spec <- panel_spec("up", period_id)
  original <- run_panel_checks(spec)$sample_comparison
  saved <- filter(archive, state == "up", period == period_id)
  stopifnot(isTRUE(all.equal(as.data.frame(original), as.data.frame(saved),
                             tolerance = 1e-8, check.attributes = FALSE)))
  panel <- read_parquet(spec$path)
  alt <- panel |> select(-all_of(fields)) |>
    left_join(facilities, by = c("lgd_gp_code" = "LGD_code"), relationship = "many-to-one")
  for (field in fields) {
    a <- panel[[field]]
    b <- alt[[field]]
    stopifnot(all(is.na(a) | (!is.na(b) & a == b)))
    cat(period_id, field, "filled", sum(is.na(a) & !is.na(b)), "lost",
        sum(!is.na(a) & is.na(b)), "flipped", sum(a != b, na.rm = TRUE), "\n")
  }
  balance <- setdiff(fields, "pc01_vd_edu_fac")
  cat(period_id, "balance complete", sum(complete.cases(panel[balance])),
      sum(complete.cases(alt[balance])), "\n")
  spec$path <- tempfile(fileext = ".parquet")
  write_parquet(alt, spec$path)
  alternative <- run_panel_checks(spec)$sample_comparison
  stopifnot(identical(original[1, ], alternative[1, ]))
  results[[period_id]] <- bind_rows(archive = original, stata = alternative, .id = "source") |>
    select(source, period, specification, n, estimate, std.error, p.value)
}
comparison <- bind_rows(results)
print(comparison, n = Inf)
file <- "audits/facilities/comparison.csv"
if ("--write" %in% commandArgs(TRUE)) {
  write_csv(comparison, file)
} else {
  saved <- read_csv(file, show_col_types = FALSE)
  stopifnot(isTRUE(all.equal(as.data.frame(comparison), as.data.frame(saved),
                            tolerance = 1e-8, check.attributes = FALSE)))
}
