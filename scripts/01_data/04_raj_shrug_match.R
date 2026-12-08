# Attach study-specific Census covariates to the canonical Rajasthan election panels.
library(arrow)
library(dplyr)
library(readr)
library(here)
source(here("scripts/lib/config.R"))
source(here("scripts/lib/census.R"))
source(here("scripts/lib/inference.R"))

shrug_covars <- load_shrug_gp_covariates("rajasthan")
message("SHRUG covariates aggregated to ", n_distinct(shrug_covars$LGD_code), " LGD GPs")

for (period in c("05_10", "10_15", "15_20", "05_20")) {
  panel <- read_parquet(election_panel_path("raj", paste0("raj_", period, ".parquet")))
  result <- panel |>
    left_join(shrug_covars, by = c("lgd_gp_code" = "LGD_code"), relationship = "many-to-one")
  stopifnot(nrow(result) == nrow(panel))
  write_parquet(result, here("data/raj", paste0("shrug_gp_raj_", period, "_block.parquet")))
  message(period, ": ", nrow(result), " election rows; ",
    sum(!is.na(result$lgd_gp_code)), " with LGD; ", sum(!is.na(result$shrid2)), " with SHRUG"
  )
}
