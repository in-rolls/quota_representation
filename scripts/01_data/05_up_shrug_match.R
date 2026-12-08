# Join the canonical UP election-to-LGD bridge to study SHRUG covariates.
# Election identities and geographic matching are produced in local_elections_up.

library(tidyverse)
library(arrow)
library(here)
source(here("scripts/lib/config.R"))
source(here("scripts/lib/census.R"))
source(here("scripts/lib/inference.R"))

bridge <- read_up(up_path("linkage/gp_lgd_bridge.parquet"))
stopifnot(!anyNA(bridge[c("panel", "anchor_key")]), !anyDuplicated(bridge[c("panel", "anchor_key")]))

shrug_covars <- load_shrug_gp_covariates("uttar pradesh")
message("SHRUG covariates aggregated to ", n_distinct(shrug_covars$LGD_code), " LGD GPs")


process_panel <- function(period, panel_id, anchor) {
  panel <- read_parquet(here("data/up", paste0("up_", period, ".parquet")))
  geography <- bridge |>
    filter(.data$panel == panel_id) |>
    select(anchor_key, lgd_gp_code, lgd_gp_name, lgd_block_code, lgd_block_name,
      block_match_type, gp_match_type, match_distance, match_confidence, mapping_review_id)
  stopifnot(!anyNA(panel[[anchor]]), !anyDuplicated(panel[[anchor]]),
    setequal(panel[[anchor]], geography$anchor_key))
  panel_final <- panel |>
    left_join(geography, by = setNames("anchor_key", anchor),
      relationship = "one-to-one", na_matches = "never") |>
    left_join(shrug_covars, by = c("lgd_gp_code" = "LGD_code"), relationship = "many-to-one")
  stopifnot(nrow(panel_final) == nrow(panel), identical(panel_final[names(panel)], panel))
  write_parquet(panel_final, here("data/up", paste0("shrug_gp_up_", period, "_block.parquet")))
  message(period, ": ", nrow(panel_final), " election rows; ",
    sum(!is.na(panel_final$lgd_gp_code)), " LGD links; ",
    sum(!is.na(panel_final$shrid2)), " SHRUG links")
  invisible(panel_final)
}

process_panel("05_10", "2005_2010", "key_2010")
process_panel("10_15", "2010_2015", "key_2010")
process_panel("15_21", "2015_2021", "key_2015")
process_panel("05_21", "2005_2010_2015_2021", "key_2010")
