#!/usr/bin/env Rscript
# Unified pipeline runner for quota_representation.
# Usage:
#   Rscript --vanilla scripts/run_all.R                      # full pipeline + tests
#   Rscript --vanilla scripts/run_all.R --from-panels        # skip raw panel builders
#   Rscript --vanilla scripts/run_all.R --stage=main         # run one stage:
#     data | main | mechanisms | extensions | manuscript | test

args <- commandArgs(trailingOnly = TRUE)
from_panels <- "--from-panels" %in% args
stage_arg <- grep("^--stage=", args, value = TRUE)
stage <- if (length(stage_arg)) sub("^--stage=", "", stage_arg[1]) else "all"

stages <- list(
  data = c(
    "scripts/01_data/01_raj_panels.R",
    "scripts/01_data/02_up_recode.R",
    "scripts/01_data/03_audit_crosswalk_provenance.R",
    "scripts/01_data/04_raj_shrug_match.R",
    "scripts/01_data/05_up_shrug_match.R",
    "scripts/01_data/06_phone_survey_tables.R",
    "scripts/01_data/supplementary/bihar_panels.R",
    "scripts/01_data/supplementary/haryana_panels.R",
    "scripts/01_data/supplementary/city_panels.R",
    "scripts/01_data/supplementary/uttarakhand_panels.R",
    "scripts/01_data/supplementary/tamil_nadu_panels.R",
    "scripts/01_data/supplementary/jharkhand_panels.R",
    "scripts/01_data/supplementary/telangana_panels.R"
  ),
  main = c(
    "scripts/02_main/01_descriptive_tables.R",
    "scripts/02_main/02_transition_matrices.R",
    "scripts/02_main/03_balance.R",
    "scripts/02_main/04_balance_electoral.R",
    "scripts/02_main/05_balance_fe.R",
    "scripts/02_main/06_short_term_main.R",
    "scripts/02_main/07_short_term_random_rotation.R",
    "scripts/02_main/08_short_term_treatment_rotation.R",
    "scripts/02_main/09_short_term_placebo.R",
    "scripts/02_main/10_short_term_covariates.R",
    "scripts/02_main/11_short_term_het_effects.R",
    "scripts/02_main/12_long_term_main.R",
    "scripts/02_main/13_long_term_treatment_rotation.R",
    "scripts/02_main/14_long_term_random_rotation.R",
    "scripts/02_main/15_model_validation.R",
    "scripts/02_main/16_history_pairs.R",
    "scripts/02_main/17_short_term_pooling.R",
    "scripts/02_main/18_power_analysis.R",
    "scripts/02_main/19_persistence_horizons.R",
    "scripts/02_main/20_election_windows.R"
  ),
  mechanisms = c(
    "scripts/03_mechanisms/01_contesting_candidates.R",
    "scripts/03_mechanisms/02_candidate_quality.R",
    "scripts/03_mechanisms/03_weaver_replication.R",
    "scripts/03_mechanisms/04_recontesting.R",
    "scripts/03_mechanisms/05_bihar_recontesting.R",
    "scripts/03_mechanisms/06_raj_name_sex_sensitivity.R",
    "scripts/03_mechanisms/07_up_allocation_sensitivity.R"
  ),
  extensions = c(
    "scripts/04_extensions/01_supplementary_rural.R",
    "scripts/04_extensions/02_cities.R",
    "scripts/04_extensions/03_mumbai_transitions.R",
    "scripts/04_extensions/04_delhi_redrawn_wards.R",
    "scripts/04_extensions/05_up_urban.R",
    "scripts/04_extensions/06_additional_evidence.R",
    "scripts/04_extensions/07_supplementary_tables.R",
    "scripts/04_extensions/08_urban_ward_synthesis.R"
  ),
  manuscript = c(
    "scripts/05_manuscript/01_manuscript_numbers.R",
    "scripts/05_manuscript/02_typeset_minus.R"
  )
)

run_script <- function(path) {
  message("\n>>> ", path)
  status <- system2("Rscript", c("--vanilla", path))
  if (status != 0L) stop("Script failed (", status, "): ", path, call. = FALSE)
}

run_stages <- if (stage == "all") {
  if (from_panels) c("main", "mechanisms", "extensions", "manuscript", "test") else c("data", "main", "mechanisms", "extensions", "manuscript", "test")
} else {
  stopifnot(stage %in% c(names(stages), "test"))
  stage
}

for (s in run_stages) {
  if (s == "test") {
    message("\n>>> Running tests/testthat/")
    test_files <- sort(list.files("tests/testthat", pattern = "^test-.*\\.R$", full.names = TRUE))
    for (tf in test_files) run_script(tf)
  } else {
    for (path in stages[[s]]) run_script(path)
  }
}

message("\nAll requested stages completed cleanly.")
