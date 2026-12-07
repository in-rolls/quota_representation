library(here)
options(warn = 1)
scripts <- c(
  "exploratory/01_bihar_panels.R", "exploratory/02_haryana_panels.R", "exploratory/03_city_panels.R",
  "exploratory/04_uttarakhand_panels.R", "28_tamil_nadu_panels.R", "exploratory/06_jharkhand_panels.R",
  "exploratory/07_telangana_panels.R", "exploratory/08_bihar.R", "exploratory/09_haryana.R", "exploratory/10_cities.R",
  "exploratory/11_uttarakhand.R", "29_tamil_nadu.R", "exploratory/13_jharkhand.R", "exploratory/14_telangana.R",
  "exploratory/15_validate_exploratory.R", "exploratory/16_appendix_tables.R",
  "exploratory/19_mumbai_transitions.R", "exploratory/20_delhi_redrawn_wards.R",
  "exploratory/21_urban_ward_synthesis.R"
)
for (script in scripts) {
  message("Running ", script)
  source(here("scripts", script), local = new.env(parent = globalenv()))
}
