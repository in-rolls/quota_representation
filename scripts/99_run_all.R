library(here)
options(warn = 1)
for (directory in c("data/up", "data/raj", "data/results", "tabs", "figs")) {
  dir.create(here(directory), recursive = TRUE, showWarnings = FALSE)
}

scripts <- c(
  "01_raj_panels.R",
  "02_up_recode.R",
  "03_audit_crosswalk_provenance.R",
  "04_raj_shrug_match.R",
  "05_up_shrug_match.R",
  "06_phone_survey_tables.R",
  "07_descriptive_tables.R",
  "08_transition_matrices.R",
  "09_balance.R",
  "10_balance_electoral.R",
  "11_balance_fe.R",
  "12_short_term_main.R",
  "13_short_term_random_rotation.R",
  "14_short_term_treatment_rotation.R",
  "15_short_term_placebo.R",
  "16_short_term_covariates.R",
  "17_short_term_het_effects.R",
  "18_long_term_main.R",
  "19_long_term_treatment_rotation.R",
  "20_long_term_random_rotation.R",
  "21_model_validation.R",
  "22_history_pairs.R",
  "23_short_term_pooling.R",
  "24_power_analysis.R",
  "25_contesting_candidates.R",
  "26_candidate_quality.R",
  "27_weaver_replication.R",
  "28_tamil_nadu_panels.R",
  "29_tamil_nadu.R",
  "30_up_urban.R",
  "31_additional_evidence.R",
  "32_persistence_horizons.R",
  "33_election_windows.R",
  "34_recontesting.R",
  "35_bihar_recontesting.R",
  "36_raj_name_sex_sensitivity.R",
  "37_up_allocation_sensitivity.R",
  "38_manuscript_numbers.R",
  "39_typeset_minus.R",
  "40_validate.R",
  "41_validate_additional_evidence.R",
  "42_validate_persistence.R",
  "43_validate_recontesting.R",
  "44_validate_pooling.R",
  "45_validate_characteristics.R",
  "46_validate_descriptives.R",
  "47_validate_up_urban.R",
  "48_validate_bihar_recontesting.R",
  "49_validate_history_pairs.R",
  "50_validate_name_sex.R",
  "51_validate_up_allocation.R"
)
args <- commandArgs(trailingOnly = TRUE)
stopifnot(all(args %in% "--from-panels"))
if ("--from-panels" %in% args) {
  scripts <- scripts[!scripts %in% c("01_raj_panels.R", "02_up_recode.R",
    "03_audit_crosswalk_provenance.R", "04_raj_shrug_match.R", "05_up_shrug_match.R",
    "06_phone_survey_tables.R", "28_tamil_nadu_panels.R")]
  message("Using committed analysis panels and survey tables.")
}
for (script in scripts) {
  message("Running ", script)
  env <- new.env(parent = globalenv())
  source(here("scripts", script), local = env)
  if (script == "22_history_pairs.R") env$build_history_pairs()
  if (script == "23_short_term_pooling.R") env$build_short_term_pooling()
  if (script == "31_additional_evidence.R") {
    source(here("data/west_bengal/run.R"), local = env)
    env$build_wb(here("data/west_bengal"))
    source(here("data/west_bengal/tests/run_tests.R"), local = env)
    env$run_wb_tests(here("data/west_bengal"))
    env$build_additional_evidence()
  }
  if (script == "32_persistence_horizons.R") env$build_persistence_horizons()
  if (script == "34_recontesting.R") env$build_recontesting()
  if (script == "30_up_urban.R") env$build_up_urban()
  if (script == "35_bihar_recontesting.R") env$build_bihar_recontesting()
  if (script == "36_raj_name_sex_sensitivity.R") env$build_name_sex_sensitivity()
  if (script == "37_up_allocation_sensitivity.R") env$build_up_allocation()
}
message("Analysis and validation complete.")
