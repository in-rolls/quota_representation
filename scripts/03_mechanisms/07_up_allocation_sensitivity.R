suppressPackageStartupMessages({
  library(dplyr)
  library(arrow)
  library(readr)
  library(haven)
  library(fixest)
  library(here)
})
source(here("scripts/lib/config.R"))

allocation_name <- function(x) {
  x <- stringi::stri_trans_nfc(as.character(x))
  x <- tolower(trimws(gsub("\\s+", " ", x, perl = TRUE)))
  x[x == ""] <- NA_character_
  x
}

allocation_inputs <- function() {
  path <- sibling_path("data/final election caste sbm.dta", "quota_sanitation")
  d <- read_dta(path, col_select = c(eleid, district, block, districtname, blockname,
    grampanchayatname, womenreservation, femaleinstrument, women_reserv_pred,
    caste_reserved, st_prop, sc_prop, obc_prop, gen_pop, tot, runningvar2_norm_std))
  # The stored strings contain UTF-8 bytes decoded as Latin-1.
  repaired <- iconv(d$grampanchayatname, from = "UTF-8", to = "latin1")
  Encoding(repaired) <- "UTF-8"
  stopifnot(all(is.na(repaired) | validUTF8(repaired)))
  d$gp_hindi <- sub("^\\s*[0-9]+\\s*-\\s*", "", repaired, perl = TRUE)
  d$gp_number <- suppressWarnings(as.integer(sub("-.*", "", repaired)))
  d$block_id <- ifelse(is.na(d$district) | is.na(d$block), NA_character_,
    paste(d$district, d$block, sep = "_"))
  d$score <- as.numeric(d$runningvar2_norm_std)
  general_population <- ifelse(d$gen_pop >= 0, d$gen_pop, NA_real_)
  d$allocation_value <- case_when(
    d$caste_reserved == "SC" ~ d$sc_prop,
    d$caste_reserved == "ST" ~ d$st_prop,
    d$caste_reserved == "OBC" ~ d$obc_prop,
    d$caste_reserved == "Unreserved" ~ log1p(general_population),
    TRUE ~ NA_real_)
  stopifnot(!anyDuplicated(d$eleid), all(is.finite(d$score) | is.na(d$score)))
  d
}

allocation_links <- function(d) {
  aliases <- read_csv(sibling_path("data/manual/crosswalks/active/up_district_name_aliases.csv"),
    show_col_types = FALSE)
  district <- function(x) {
    x <- allocation_name(x)
    i <- match(x, allocation_name(aliases$district_name_eng_raw))
    replace(x, !is.na(i), allocation_name(aliases$district_name_eng_canonical[i[!is.na(i)]]))
  }
  xwalk <- read_csv(sibling_path("data/manual/crosswalks/active/up_block_xwalk.csv"),
    show_col_types = FALSE)
  block_names <- bind_rows(
    transmute(xwalk, district = district(elex_district),
      block = allocation_name(elex_block), canonical = allocation_name(lgd_block_name)),
    transmute(xwalk, district = district(lgd_district),
      block = allocation_name(lgd_block_name), canonical = allocation_name(lgd_block_name))
  ) |> distinct() |> group_by(district, block) |> filter(n() == 1L) |> ungroup()
  block_key <- paste(block_names$district, block_names$block, sep = "\r")
  stopifnot(!anyDuplicated(block_key))
  key <- function(dist, block, gp, harmonize = TRUE) {
    dist <- if (harmonize) district(dist) else allocation_name(dist)
    block <- allocation_name(block)
    if (harmonize) {
      i <- match(paste(dist, block, sep = "\r"), block_key)
      block[!is.na(i)] <- block_names$canonical[i[!is.na(i)]]
    }
    gp <- allocation_name(gp)
    ifelse(is.na(dist) | is.na(block) | is.na(gp), NA_character_, paste(dist, block, gp, sep = "\r"))
  }
  records <- read_up_election_records() |> filter(election_year == 2015)
  stopifnot(!anyDuplicated(records$election_gp_key))
  records$key <- key(records$district_name_eng, records$block_name_eng, records$gp_name_hindi)
  d$key <- key(d$districtname, d$blockname, d$gp_hindi)
  records$strict_key <- key(records$district_name_eng, records$block_name_eng, records$gp_name_hindi, FALSE)
  d$strict_key <- key(d$districtname, d$blockname, d$gp_hindi, FALSE)
  unique_key <- function(x) !is.na(x) & !duplicated(x) & !duplicated(x, fromLast = TRUE)
  available <- unique_key(records$key)
  index <- match(d$key, records$key[available])
  index <- which(available)[index]
  index[!unique_key(d$key)] <- NA_integer_
  d$election_gp_key <- records$election_gp_key[index]
  d$strict_name_match <- !is.na(index) & d$strict_key == records$strict_key[index]
  d$recorded_quota <- records$reserved_woman[index]
  d$recorded_caste <- records$reserved_caste[index]
  d$recorded_gp_number <- suppressWarnings(as.integer(records$gp_number_raw[index]))
  d$gp_number_agrees <- d$gp_number == d$recorded_gp_number
  stopifnot(!anyDuplicated(na.omit(d$election_gp_key)))
  panel <- read_parquet(election_panel_path("up", "up_15_21.parquet"))
  stopifnot(!anyDuplicated(panel$key_2015))
  j <- match(d$election_gp_key, panel$key_2015)
  d$matched_2015 <- as.integer(!is.na(index))
  d$linked_2021 <- as.integer(!is.na(j))
  d$quota_2015 <- panel$treat_2015[j]
  d$open_2021 <- as.integer(panel$treat_2021[j] == 0)
  d$woman_2021 <- panel$female_winner_2021[j]
  d$analysis_available <- as.integer(!is.na(j) & d$open_2021 == 1 &
    !is.na(d$woman_2021) & !is.na(d$quota_2015) & !is.na(panel$dist_block_2021[j]))
  d$analysis_available[is.na(d$analysis_available)] <- 0L
  d$stratum <- ifelse(is.na(d$block_id) | is.na(d$caste_reserved) | d$caste_reserved == "",
    NA_character_, paste(d$block_id, d$caste_reserved, sep = "_"))
  d$key <- d$strict_key <- NULL
  list(source = d, panel = panel)
}

allocation_fit <- function(d, rhs, fe = "block_id", outcome = "woman_2021") {
  feols(as.formula(paste(outcome, "~", rhs, "|", fe)), data = d,
    vcov = ~block_id, ssc = MODEL_SSC, fixef.rm = "none", notes = FALSE)
}

allocation_result <- function(m, label, term = "quota_2015") {
  ci <- unlist(confint(m)[term, ])
  tibble(specification = label, n = nobs(m), estimate = unname(coef(m)[term]),
    standard_error = unname(se(m)[term]), conf_low = unname(ci[1]), conf_high = unname(ci[2]))
}

allocation_models <- function(d, panel) {
  full <- panel |> filter(treat_2021 == 0, !is.na(treat_2015), !is.na(female_winner_2021),
    !is.na(dist_block_2021)) |>
    transmute(woman_2021 = female_winner_2021, quota_2015 = treat_2015, block_id = dist_block_2021)
  a <- d |> filter(analysis_available == 1, !is.na(allocation_value),
    !is.na(block_id), caste_reserved != "")
  stopifnot(all(a$quota_2015 == a$womenreservation))
  models <- list(
    full = allocation_fit(full, "quota_2015"),
    matched = allocation_fit(a, "quota_2015"),
    strata = allocation_fit(a, "quota_2015", "stratum"),
    linear = allocation_fit(a, "quota_2015 + i(caste_reserved, allocation_value)", "stratum"))
  # Four spline basis terms per caste category; knots use the full allocation source.
  for (category in unique(a$caste_reserved)) {
    universe <- d$allocation_value[d$caste_reserved == category & !is.na(d$allocation_value)]
    basis <- splines::ns(universe, df = 4)
    selected <- a$caste_reserved == category
    values <- predict(basis, a$allocation_value[selected])
    for (k in 1:4) {
      name <- paste0("spline_", category, "_", k)
      a[[name]] <- 0
      a[[name]][selected] <- values[, k]
    }
  }
  flexible <- paste(names(a)[startsWith(names(a), "spline_")], collapse = " + ")
  models$flexible <- allocation_fit(a, paste("quota_2015 +", flexible), "stratum")
  models$strict <- allocation_fit(filter(a, strict_name_match),
    paste("quota_2015 +", flexible), "stratum")
  labels <- c(full = "Original full sample", matched = "Linked sample, original model",
    strata = "Linked sample, block by caste", linear = "Linked sample, linear allocation controls",
    flexible = "Linked sample, flexible allocation controls", strict = "Exact-name subset, flexible controls")
  estimates <- bind_rows(lapply(names(models), function(k) allocation_result(models[[k]], labels[[k]])))
  base <- allocation_fit(a, "1", "stratum", "quota_2015")
  adjusted <- allocation_fit(a, flexible, "stratum", "quota_2015")
  support <- tibble(n = nrow(a), blocks = n_distinct(a$block_id), strata = n_distinct(a$stratum),
    strata_both = a |> group_by(stratum) |> summarise(both = n_distinct(quota_2015) == 2) |>
      summarise(n = sum(both)) |> pull(n),
    residual_treatment_variation_fraction = sum(residuals(adjusted)^2) / sum(residuals(base)^2))
  list(estimates = estimates, sample = a, models = models, support = support)
}

allocation_cutoffs <- function(d) {
  eligible <- d |> filter(!is.na(block_id), !is.na(score), !is.na(womenreservation))
  sets <- list(
    quota_2015 = list(data = eligible, y = "womenreservation"),
    matched_2015 = list(data = eligible, y = "matched_2015"),
    linked_2021 = list(data = filter(eligible, matched_2015 == 1), y = "linked_2021"),
    open_2021 = list(data = filter(eligible, linked_2021 == 1), y = "open_2021"),
    analysis_available = list(data = eligible, y = "analysis_available"))
  results <- list()
  for (name in names(sets)) {
    z <- sets[[name]]$data
    y <- z[[sets[[name]]$y]]
    stopifnot(!anyNA(y))
    primary <- rdrobust::rdrobust(y, z$score, cluster = as.integer(factor(z$block_id)),
      p = 1, q = 2, kernel = "tri", vce = "cr1", bwselect = "mserd", masspoints = "adjust")
    for (multiplier in c(.5, 1, 2)) {
      fit <- if (multiplier == 1) primary else rdrobust::rdrobust(y, z$score,
        cluster = as.integer(factor(z$block_id)), p = 1, q = 2, kernel = "tri", vce = "cr1",
        h = primary$bws[1, ] * multiplier, b = primary$bws[2, ] * multiplier,
        masspoints = "adjust")
      results[[length(results) + 1L]] <- tibble(outcome = name, bandwidth_multiplier = multiplier,
        n = nrow(z), n_left = fit$N_h[1], n_right = fit$N_h[2],
        h_left = fit$bws[1, 1], h_right = fit$bws[1, 2],
        b_left = fit$bws[2, 1], b_right = fit$bws[2, 2],
        conventional = fit$coef[1, 1], estimate = fit$coef[3, 1],
        standard_error = fit$se[3, 1], conf_low = fit$ci[3, 1], conf_high = fit$ci[3, 2],
        p_value = fit$pv[3, 1])
    }
  }
  bind_rows(results) |> group_by(bandwidth_multiplier) |>
    mutate(p_holm_selection = ifelse(outcome == "quota_2015", NA_real_,
      p.adjust(replace(p_value, outcome == "quota_2015", NA_real_), "holm"))) |> ungroup()
}

allocation_tex <- function(d, path, labels = d$specification) {
  rows <- paste0(labels, " & ", format(d$n, big.mark = ",", scientific = FALSE, trim = TRUE),
    " & ", format_number(100 * d$estimate), " & [", format_number(100 * d$conf_low),
    ", ", format_number(100 * d$conf_high), "] \\\\")
  writeLines(c("\\begin{tabular}{lrrr}", "\\toprule",
    "Comparison & $N$ & Estimate & 95\\% interval \\\\", "\\midrule", rows,
    "\\bottomrule", "\\end{tabular}"), path)
}

allocation_dictionary <- function(d) {
  definitions <- c(
    eleid = "Unique GP identifier in the CDM replication file; defines the output universe.",
    district = "CDM election district code.", block = "CDM election block code; nested in district.",
    districtname = "District name as stored by CDM.", blockname = "Block name as stored by CDM.",
    grampanchayatname = "Original CDM GP name, including number prefix and stored encoding.",
    womenreservation = "CDM observed 2015 women-reservation indicator: 1 yes, 0 no, missing unknown.",
    femaleinstrument = "CDM supplied primary predicted 2015 reservation: 1 predicted reserved, 0 otherwise.",
    women_reserv_pred = "CDM alternative prediction field; retained separately, not used as the instrument.",
    caste_reserved = "CDM observed 2015 office caste category: SC, ST, OBC, Unreserved; blank unknown.",
    st_prop = "CDM ST population share, in proportions.",
    sc_prop = "CDM SC population share, in proportions.",
    obc_prop = "CDM OBC population share, in proportions.",
    gen_pop = "CDM general-category population count; original negative values retained.",
    tot = "CDM total population count.",
    runningvar2_norm_std = "CDM supplied standardized population distance from its category/block cutoff.",
    gp_hindi = "Decoded Hindi GP name after removing the printed numeric prefix.",
    gp_number = "Numeric prefix extracted from the CDM GP name.",
    block_id = "CDM district and block codes combined; missing if either code is unknown.",
    score = "Numeric copy of runningvar2_norm_std; positive side predicts women's reservation.",
    allocation_value = "Relevant caste population share for SC/ST/OBC; log(1+gen_pop) for Unreserved. Negative general population becomes missing only in this transform.",
    election_gp_key = "Unique matched upstream 2015 election-record identifier; missing if unmatched or ambiguous.",
    strict_name_match = "Exact district/block/GP names without harmonization, after whitespace/case/NFC normalization; 0 if unmatched.",
    recorded_quota = "Matched upstream 2015 reserved_woman; missing if unmatched.",
    recorded_caste = "Matched upstream 2015 office caste category; missing if unmatched.",
    recorded_gp_number = "Matched upstream 2015 GP number; missing if unmatched.",
    gp_number_agrees = "Agreement of independently recorded GP numbers; unknown when either number is missing.",
    matched_2015 = "1 if linked uniquely to upstream 2015 records, otherwise 0.",
    linked_2021 = "1 if the matched 2015 record enters the study's linked 2015-2021 panel, otherwise 0.",
    quota_2015 = "Study-panel 2015 women's reservation; missing without a panel link.",
    open_2021 = "1 if the linked 2021 seat has no women's reservation, 0 if reserved, missing without a link.",
    woman_2021 = "Study-panel woman-winner indicator in 2021; missing without a measured linked outcome.",
    analysis_available = "1 if linked and eligible for the original open-election model; 0 otherwise, including unlinked rows.",
    stratum = "CDM block_id crossed with observed 2015 office caste category; models require known block and category.")
  stopifnot(setequal(names(d), names(definitions)))
  tibble(column = names(d), type = vapply(d, typeof, character(1)),
    missing_n = vapply(d, function(x) sum(is.na(x)), integer(1)),
    definition = unname(definitions[names(d)]))
}

build_up_allocation <- function() {
  linked <- allocation_links(allocation_inputs())
  d <- linked$source
  write_parquet(d, here("data/up/allocation_linkage.parquet"))
  write_csv(allocation_dictionary(d), here("data/up/allocation_linkage_dictionary.csv"))
  coverage <- d |> group_by(womenreservation) |> summarise(n = n(),
    matched_2015 = sum(matched_2015), linked_2021 = sum(linked_2021),
    analysis_available = sum(analysis_available), .groups = "drop")
  write_csv(coverage, here("data/results/up_allocation_coverage.csv"))
  models <- allocation_models(d, linked$panel)
  write_csv(models$estimates, here("data/results/up_allocation_sensitivity.csv"))
  write_csv(models$support, here("data/results/up_allocation_support.csv"))
  allocation_tex(models$estimates, here("tabs/up_allocation_sensitivity.tex"))
  cutoffs <- allocation_cutoffs(d)
  write_csv(cutoffs, here("data/results/up_allocation_cutoffs.csv"))
  primary <- filter(cutoffs, bandwidth_multiplier == 1)
  allocation_tex(mutate(primary, n = n_left + n_right), here("tabs/up_allocation_cutoffs.tex"),
    c("Reserved in 2015", "Linked to 2015 election records", "Linked to 2021, among 2015 matches",
      "Open in 2021, among 2021 links", "Included in the open-election analysis"))
  summary <- c(upAllocationMatched = nrow(models$sample),
    upAllocationSource = sum(!is.na(d$womenreservation) & !is.na(d$block_id) & !is.na(d$score)))
  summary["upAllocationMatchedPct"] <- format_number(100 * nrow(models$sample) / nobs(models$models$full))
  summary["upAllocationLinked"] <- sum(d$linked_2021)
  summary["upAllocationFirstMatch"] <- sum(d$matched_2015)
  count_names <- c("upAllocationMatched", "upAllocationSource",
    "upAllocationLinked", "upAllocationFirstMatch")
  summary[count_names] <- vapply(summary[count_names], function(n) {
    format(as.numeric(n), big.mark = ",", scientific = FALSE, trim = TRUE)
  }, character(1))
  summary["upAllocationRemainingVariation"] <- format_number(
    100 * models$support$residual_treatment_variation_fraction)
  for (id in c("matched", "linear", "flexible")) {
    row <- models$estimates[match(id, names(models$models)), ]
    prefix <- paste0("upAllocation", tools::toTitleCase(id))
    summary[paste0(prefix, "Estimate")] <- format_number(100 * row$estimate)
    summary[paste0(prefix, "Low")] <- format_number(100 * row$conf_low)
    summary[paste0(prefix, "High")] <- format_number(100 * row$conf_high)
  }
  for (id in c("open_2021", "analysis_available")) {
    row <- primary |> filter(outcome == id)
    prefix <- if (id == "open_2021") "upAllocationOpen" else "upAllocationSelected"
    summary[paste0(prefix, "Estimate")] <- format_number(100 * row$estimate)
    summary[paste0(prefix, "Low")] <- format_number(100 * row$conf_low)
    summary[paste0(prefix, "High")] <- format_number(100 * row$conf_high)
    variants <- cutoffs |> filter(outcome == id)
    summary[paste0(prefix, "Min")] <- format_number(100 * min(variants$estimate))
    summary[paste0(prefix, "Max")] <- format_number(100 * max(variants$estimate))
  }
  writeLines(paste0("\\newcommand{\\", names(summary), "}{", summary, "}"),
    here("tabs/up_allocation_numbers.tex"))
  jsonlite::write_json(list(
    inputs = list(
      allocation = digest::digest(sibling_path("data/final election caste sbm.dta", "quota_sanitation"),
        algo = "sha256", file = TRUE),
      election_records = digest::digest(up_path("linkage/gp_head_election_records.parquet"),
        algo = "sha256", file = TRUE),
      panel = digest::digest(election_panel_path("up", "up_15_21.parquet"), algo = "sha256", file = TRUE)),
    output_sha256 = digest::digest(here("data/up/allocation_linkage.parquet"), algo = "sha256", file = TRUE),
    packages = lapply(c("haven", "fixest", "rdrobust", "arrow"), function(p) {
      list(package = p, version = as.character(packageVersion(p)))
    }),
    linkage = "Unique exact Hindi GP names within districts and blocks harmonized by existing upstream crosswalks. No outcome or reservation fields used to link.",
    model = "Retrospective sensitivity; original model, block by caste, category-specific linear terms, then four-df natural splines with knots from the full allocation source.",
    cutoff = "Supplied normalized score; local linear with quadratic bias correction, triangular kernel, MSE bandwidth, block CR1 variance, mass-point adjustment; half/double h and b."),
    here("data/up/allocation_linkage.manifest.json"), pretty = TRUE, auto_unbox = TRUE)
  invisible(list(data = d, models = models, cutoffs = cutoffs))
}

if (sys.nframe() == 0L) build_up_allocation()
