# Explore sample selection, binary-outcome bounds and adjustment choices.

wb_selection_frame <- function(gp03) {
  wb_assert_key(gp03, "gp_id")
  x <- gp03[c(
    "gp_id", "gp", "block", "q98", "q03", "sc98", "st98", "sc03", "st03",
    "explicit03", "history_strict", "survey_observed", "id_consistent",
    "survey_year_valid", "sex_conflict", "female_followup", "strict_history03"
  )]
  x$history_eligible <- x$explicit03 & x$history_strict &
    !is.na(x$q98) & !is.na(x$q03)
  x$measurement_valid <- x$survey_observed & !is.na(x$id_consistent) &
    x$id_consistent & x$survey_year_valid & !is.na(x$female_followup)
  x$measurement_valid[is.na(x$measurement_valid)] <- FALSE
  x$audited_outcome <- ifelse(x$measurement_valid, x$female_followup, NA_real_)
  x$exclusion_reason <- ifelse(!x$history_eligible, "history_not_verified",
    ifelse(!x$survey_observed, "no_current_interview",
      ifelse(is.na(x$id_consistent) | !x$id_consistent, "interview_id_unresolved",
        ifelse(!x$survey_year_valid, "visit_year_unresolved",
          ifelse(is.na(x$female_followup), "sex_unresolved", "observed")
        )
      )
    )
  )
  stopifnot(nrow(x) == nrow(gp03), !anyNA(x$history_eligible))
  x
}

wb_binary_bounds <- function(x) {
  stopifnot(all(x$q98 %in% 0:1), all(x$audited_outcome %in% c(0, 1, NA)))
  arms <- dplyr::bind_rows(lapply(0:1, function(a) {
    y <- x$audited_outcome[x$q98 == a]
    stopifnot(length(y) > 0L)
    observed <- sum(!is.na(y))
    women <- sum(y == 1, na.rm = TRUE)
    data.frame(
      q98 = a, frame_gps = length(y), observed_gps = observed,
      missing_gps = sum(is.na(y)), observed_women = women,
      observed_share = if (observed > 0) women / observed else NA_real_,
      lower_share = women / length(y),
      upper_share = (women + sum(is.na(y))) / length(y)
    )
  }))
  contrast <- data.frame(
    frame_gps = sum(arms$frame_gps), observed_gps = sum(arms$observed_gps),
    observed_difference = arms$observed_share[2] - arms$observed_share[1],
    lower_difference = arms$lower_share[2] - arms$upper_share[1],
    upper_difference = arms$upper_share[2] - arms$lower_share[1],
    uncertainty = "Finite-roster identification bounds; not a sampling CI or causal bound"
  )
  list(arms = arms, contrast = contrast)
}

wb_selection_extension <- function(d, out) {
  x <- wb_selection_frame(d$gp03)
  wb_save(x, "selection_frame", out)
  frame <- x[x$history_eligible, ]
  histories <- frame |>
    dplyr::group_by(q98, q03) |>
    dplyr::summarise(
      frame_gps = dplyr::n(), observed_gps = sum(!is.na(audited_outcome)),
      missing_gps = sum(is.na(audited_outcome)),
      observed_women = sum(audited_outcome == 1, na.rm = TRUE),
      female_share = if (sum(!is.na(audited_outcome)) > 0) mean(audited_outcome, na.rm = TRUE) else NA_real_,
      .groups = "drop"
    )
  wb_table(histories, "selection_history_outcomes", out)
  opening <- frame |>
    dplyr::group_by(q98) |>
    dplyr::summarise(
      history_frame_gps = dplyr::n(), women_open_2003 = sum(q03 == 0),
      open_share = mean(q03 == 0), .groups = "drop"
    )
  wb_table(opening, "selection_into_open_offices", out)
  reasons <- x |>
    dplyr::group_by(q98, q03, exclusion_reason) |>
    dplyr::summarise(gps = dplyr::n(), .groups = "drop")
  wb_table(reasons, "selection_exclusions", out)
  opened <- frame[frame$q03 == 0, ]
  bounds <- wb_binary_bounds(opened)
  wb_table(bounds$arms, "selection_missing_outcome_arms", out)
  wb_table(bounds$contrast, "selection_missing_outcome_bounds", out)
  common <- opened[stats::complete.cases(opened[c(
    "audited_outcome", "q98", "sc98", "st98", "sc03", "st03", "block"
  )]), ]
  stopifnot(setequal(common$gp_id, x$gp_id[x$strict_history03 & x$q03 == 0 & x$measurement_valid]))
  formulas <- c(
    "No adjustment" = "q98",
    "1998 caste strata and block" = "q98 + sc98 + st98 + factor(block)",
    "Also condition on 2003 caste quotas" = "q98 + sc98 + st98 + sc03 + st03 + factor(block)"
  )
  estimates <- dplyr::bind_rows(lapply(names(formulas), function(label) {
    dplyr::bind_rows(lapply(c("HC2", "HC3"), function(se) {
      wb_estimate(common, "audited_outcome", formulas[[label]], "q98", label, se_type = se)
    }))
  }))
  wb_table(estimates, "selection_adjustment_comparison", out)
  support <- dplyr::bind_rows(lapply(names(formulas), function(label) {
    wb_support(common, "audited_outcome", formulas[[label]], "q98", label)
  }))
  wb_table(support, "selection_adjustment_support", out)
  primary <- estimates[estimates$model == "No adjustment" & estimates$se_type == "HC2", ]
  independently <- with(common, mean(audited_outcome[q98 == 1]) - mean(audited_outcome[q98 == 0]))
  stopifnot(abs(primary$estimate - independently) < 1e-12)
  figure <- estimates[estimates$se_type == "HC2", ]
  figure$model <- factor(figure$model, levels = rev(names(formulas)))
  figure[c("estimate", "conf.low", "conf.high")] <-
    lapply(figure[c("estimate", "conf.low", "conf.high")], function(z) 100 * z)
  wb_plot(figure, "selection_adjustment", out,
    "WB follow-up officeholding: adjustment sensitivity",
    "Prior-quota association in percentage points (HC2 95% interval)"
  )
  invisible(list(frame = x, estimates = estimates, bounds = bounds))
}
