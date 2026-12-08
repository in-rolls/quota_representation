# 03_weaver_replication.R
# Independent replication of short-term (2010->2015, 2015->2021) and long-term
# (2010 * 2015 -> 2021) open-seat quota effects in Uttar Pradesh using the
# Weaver dataset (where the 2021 wave is coded 2020 in the source).
#
# Outputs:
#   - tabs/weaver_short_term.tex
#   - tabs/weaver_long_term.tex
#   - data/results/weaver_estimates.csv

library(arrow)
library(dplyr)
library(purrr)
library(readr)
library(broom)
library(fixest)
library(haven)
library(cli)
library(here)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/utils.R"))

# 1. Load Weaver UP panel ------------------------------------------------------

cli_h1("Weaver UP replication (2010-2021)")

jw <- read_up(up_path("linkage/weaver_20250317_wide.parquet")) |>
  mutate(
    across(where(is.labelled), as.numeric),
    census_block = interaction(anchor_pc11_district_id, anchor_pc11_cdblock_id, drop = TRUE)
  )

cli_inform(
  "Loaded Weaver panel: {format(nrow(jw), big.mark = ',')} GPs | {nlevels(jw$census_block)} anchor Census blocks"
)

jw_open_2015 <- filter(jw, reservation_female_2015 == 0)
jw_open_2020 <- filter(jw, reservation_female_2020 == 0)

fit_weaver_pair <- function(formula_nofe, formula_fe, data) {
  list(
    nofe = feols(formula_nofe, data = data, vcov = ~census_block, ssc = MODEL_SSC, fixef.rm = "none"),
    fe   = feols(formula_fe,   data = data, vcov = ~census_block, ssc = MODEL_SSC, fixef.rm = "none")
  )
}

# 2. Short-term effects (2010->2015 and 2015->2021) ----------------------------

st_10_15 <- fit_weaver_pair(
  winner_female_2015 ~ reservation_female_2010,
  winner_female_2015 ~ reservation_female_2010 | census_block,
  jw_open_2015
)

st_15_20 <- fit_weaver_pair(
  winner_female_2020 ~ reservation_female_2015,
  winner_female_2020 ~ reservation_female_2015 | census_block,
  jw_open_2020
)

cli_inform(
  "2010->2015 (N = {format(nobs(st_10_15$fe), big.mark = ',')}): No FE = {sprintf('%+.1f', 100 * coef(st_10_15$nofe)[['reservation_female_2010']])} pp | FE = {sprintf('%+.1f', 100 * coef(st_10_15$fe)[['reservation_female_2010']])} pp"
)
cli_inform(
  "2015->2021 (N = {format(nobs(st_15_20$fe), big.mark = ',')}): No FE = {sprintf('%+.1f', 100 * coef(st_15_20$nofe)[['reservation_female_2015']])} pp | FE = {sprintf('%+.1f', 100 * coef(st_15_20$fe)[['reservation_female_2015']])} pp"
)

models_short_term <- list(st_10_15$nofe, st_10_15$fe, st_15_20$nofe, st_15_20$fe)

aer_etable(
  models_short_term,
  title     = "Short-Term Effects: Weaver UP Replication",
  label     = "tab:weaver_short",
  notes     = "$^{***}$p$<$0.01; $^{**}$p$<$0.05; $^{*}$p$<$0.1. The dependent variable is whether a woman was elected in an open seat in the subsequent election. Columns [i]-[ii] show effects of 2010 quota on 2015 outcomes; columns [iii]-[iv] show effects of 2015 quota on 2021 outcomes (coded 2020 in the source). Models [i] and [iii] use 2011 Census district--block clustered SE; the fixed-effects models use the same clustering. Models [ii] and [iv] add 2011 Census district--block FE.",
  placement = "htbp",
  headers   = c("2015", "2015 (FE)", "2021", "2021 (FE)"),
  dict      = c(
    "winner_female_2015"      = "Woman Elected",
    "winner_female_2020"      = "Woman Elected",
    "reservation_female_2010" = "$\\text{Quota}_{t-1}$",
    "reservation_female_2015" = "$\\text{Quota}_{t-1}$",
    "census_block"            = "2011 Census block"
  ),
  file      = here("tabs/weaver_short_term.tex")
)

# 3. Long-term interaction effects (2010 * 2015 -> 2021) -----------------------

lt <- fit_weaver_pair(
  winner_female_2020 ~ reservation_female_2010 * reservation_female_2015,
  winner_female_2020 ~ reservation_female_2010 * reservation_female_2015 | census_block,
  jw_open_2020
)

cli_inform("Long-term 2010*2015 -> 2021: N = {format(nobs(lt$fe), big.mark = ',')}")

models_long_term <- list(lt$nofe, lt$fe)

aer_etable(
  models_long_term,
  title     = "Long-Term Effects: Weaver UP Replication",
  label     = "tab:weaver_long",
  notes     = "$^{***}$p$<$0.01; $^{**}$p$<$0.05; $^{*}$p$<$0.1. The dependent variable is whether a woman was elected in an open seat in 2021 (coded 2020 in the source). All models include 2010 quota, 2015 quota, and their interaction. Model [i] uses 2011 Census district--block clustered SE; the fixed-effects model uses the same clustering. Model [ii] adds 2011 Census district--block FE.",
  placement = "htbp",
  headers   = c("No FE", "FE"),
  dict      = c(
    "winner_female_2020"                              = "Woman Elected",
    "reservation_female_2010"                         = "$\\text{Quota}_{2010}$",
    "reservation_female_2015"                         = "$\\text{Quota}_{2015}$",
    "reservation_female_2010:reservation_female_2015" = "$\\text{Quota}_{2010} \\times \\text{Quota}_{2015}$",
    "census_block"                                    = "2011 Census block"
  ),
  file      = here("tabs/weaver_long_term.tex")
)

# 4. Save combined estimates CSV -----------------------------------------------

weaver_estimates <- imap(c(models_short_term, models_long_term), \(mod, idx) {
  tidy(mod, conf.int = TRUE) |>
    mutate(model = idx, n = nobs(mod))
}) |>
  list_rbind()

write_csv(weaver_estimates, here("data/results/weaver_estimates.csv"))
cli_alert_success("Wrote {.path tabs/weaver_short_term.tex}, {.path tabs/weaver_long_term.tex}, and {.path data/results/weaver_estimates.csv}")
