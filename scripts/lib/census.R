# Definitions follow the SHRUG 2001 Village Directory metadata.
# https://docs.devdatalab.org/SHRUG-Metadata/Population%20Census/Tables/vd01-metadata/
CENSUS_AVAILABILITY <- c(
  "pc01_vd_edu_fac", "pc01_vd_medi_fac", "pc01_vd_power_supl",
  "pc01_vd_bank_fac", "pc01_vd_app_mr"
)

census_availability <- function(x) {
  stopifnot(all(is.na(x) | x %in% 0:1))
  if (any(x == 1, na.rm = TRUE)) return(1L)
  if (anyNA(x)) return(NA_integer_)
  0L
}

CENSUS_BALANCE <- c(
  pc01_vd_t_p = "Population", female_share = "Female (\\%)",
  sc_share = "SC (\\%)", st_share = "ST (\\%)",
  medical_available = "Medical facility (\\%)", m_home_per1k = "Maternity homes/1k",
  mcw_per1k = "Maternal/child centers/1k", p_sch_per1k = "Primary schools/1k",
  m_sch_per1k = "Middle schools/1k", banking_available = "Banking (\\%)",
  power_available = "Power supply (\\%)", road_available = "Mud road (\\%)"
)
CENSUS_BALANCE_PERCENT <- c(
  "female_share", "sc_share", "st_share", "medical_available",
  "banking_available", "power_available", "road_available"
)

census_balance_covariates <- function(data) {
  dplyr::mutate(data,
    female_share = dplyr::if_else(pc01_vd_t_p > 0, pc01_vd_t_f / pc01_vd_t_p, NA_real_),
    sc_share = dplyr::if_else(pc01_vd_t_p > 0, pc01_vd_sc_p / pc01_vd_t_p, NA_real_),
    st_share = dplyr::if_else(pc01_vd_t_p > 0, pc01_vd_st_p / pc01_vd_t_p, NA_real_),
    medical_available = pc01_vd_medi_fac,
    m_home_per1k = dplyr::if_else(pc01_vd_t_p > 0, 1000 * pc01_vd_m_home / pc01_vd_t_p, NA_real_),
    mcw_per1k = dplyr::if_else(pc01_vd_t_p > 0, 1000 * pc01_vd_mcw_cntr / pc01_vd_t_p, NA_real_),
    p_sch_per1k = dplyr::if_else(pc01_vd_t_p > 0, 1000 * pc01_vd_p_sch / pc01_vd_t_p, NA_real_),
    m_sch_per1k = dplyr::if_else(pc01_vd_t_p > 0, 1000 * pc01_vd_m_sch / pc01_vd_t_p, NA_real_),
    banking_available = pc01_vd_bank_fac, power_available = pc01_vd_power_supl,
    road_available = pc01_vd_app_mr
  )
}

# Aggregate village-level SHRUG 2001 PCA + Village Directory covariates to LGD GP level
# for any state in shrug_LGD_matched.csv.
load_shrug_gp_covariates <- function(state_name) {
  shrug_pca <- readr::read_csv(shrug_path("shrug-pca01-csv/pc01_pca_clean_shrid.csv.zip"), show_col_types = FALSE)
  shrug_vd <- readr::read_csv(shrug_path("shrug-vd01-csv/pc01_vd_clean_shrid.csv.zip"), show_col_types = FALSE)
  shrug_lgd <- readr::read_csv(local_source_path("data/shrug_gp_xwalk/data/shrug_LGD_matched.csv"), show_col_types = FALSE) |>
    dplyr::filter(tolower(.data$state_name) == tolower(.env$state_name))
  stopifnot(
    nrow(shrug_lgd) > 0L,
    !anyDuplicated(shrug_lgd$shrid2),
    !anyDuplicated(shrug_pca$shrid2),
    !anyDuplicated(shrug_vd$shrid2)
  )
  facility_fields <- CENSUS_AVAILABILITY
  shrug_lgd |>
    dplyr::left_join(shrug_pca, by = "shrid2") |>
    dplyr::left_join(shrug_vd, by = "shrid2") |>
    dplyr::filter(!is.na(LGD_code)) |>
    dplyr::group_by(LGD_code) |>
    dplyr::summarize(
      shrid2 = min(shrid2),
      n_villages = dplyr::n(),
      dplyr::across(dplyr::starts_with("pc01_pca_"), sum_or_na),
      dplyr::across(dplyr::starts_with("pc01_vd_") & !dplyr::all_of(c(facility_fields, "pc01_vd_dist_town")), sum_or_na),
      dplyr::across(dplyr::all_of(facility_fields), \(x) sum(!is.na(x)), .names = "{.col}_n_observed"),
      dplyr::across(dplyr::all_of(facility_fields), census_availability),
      n_distance_observed = sum(!is.na(pc01_vd_dist_town)),
      pc01_vd_dist_town_sum = sum_or_na(pc01_vd_dist_town),
      pc01_vd_dist_town_min = if (all(is.na(pc01_vd_dist_town))) NA_real_ else min(pc01_vd_dist_town, na.rm = TRUE),
      pc01_vd_dist_town = if (all(is.na(pc01_vd_dist_town))) NA_real_ else mean(pc01_vd_dist_town, na.rm = TRUE),
      .groups = "drop"
    )
}
