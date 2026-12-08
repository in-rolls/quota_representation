# Shared meta-analysis helpers for rural and urban supplementary synthesis.

urban_settings <- c("Mumbai", "Delhi", "Chandigarh", "Bengaluru")

appendix_meta <- function(inputs, correlation = 1, election_weights = "equal", unknown_correlation = 1) {
  stopifnot(
    election_weights %in% c("equal", "gls"),
    !anyDuplicated(inputs[c("setting", "period")])
  )

  joint <- if (identical(correlation, "empirical")) {
    readr::read_csv(here::here("data/results/short_term_joint_covariance.csv"), show_col_types = FALSE)
  } else {
    NULL
  }

  elections <- dplyr::bind_rows(lapply(split(inputs, inputs$setting), \(d) {
    m <- nrow(d)
    rho <- if (identical(correlation, "lower")) {
      if (m > 1L) -1 / (m - 1) else 0
    } else if (identical(correlation, "empirical")) {
      unknown_correlation
    } else {
      correlation
    }

    covariance <- rho * outer(d$standard_error, d$standard_error)
    diag(covariance) <- d$standard_error^2

    if (identical(correlation, "empirical") && d$setting[1L] %in% c("Rajasthan", "Uttar Pradesh")) {
      state   <- if (d$setting[1L] == "Rajasthan") "raj" else "up"
      periods <- strsplit(d$period, "--", fixed = TRUE)
      ids     <- vapply(periods, \(years) paste(c(state, substr(years, 3L, 4L)), collapse = "_"), character(1))
      pairs   <- expand.grid(first = ids, second = ids, stringsAsFactors = FALSE)
      index   <- match(paste(pairs$first, pairs$second), paste(joint$first, joint$second))
      stopifnot(!anyNA(index))
      covariance <- matrix(joint$covariance[index], m, m)
      stopifnot(isTRUE(all.equal(diag(covariance), d$standard_error^2, tolerance = 1e-10)))
      rho <- NA_real_
    }

    stopifnot(isSymmetric(covariance), min(eigen(covariance, symmetric = TRUE)$values) > -1e-12)

    a <- if (election_weights == "gls") {
      stopifnot(min(eigen(covariance, symmetric = TRUE)$values) > 0)
      precision <- solve(covariance, rep(1, m))
      drop(precision / sum(precision))
    } else {
      rep(1 / m, m)
    }

    d |>
      dplyr::mutate(
        election_weight  = a,
        rho              = rho,
        setting_estimate = sum(a * estimate),
        setting_variance = drop(crossprod(a, covariance %*% a))
      )
  }))

  settings <- elections |>
    dplyr::group_by(setting) |>
    dplyr::summarise(
      comparisons  = dplyr::n(),
      estimate     = dplyr::first(setting_estimate),
      sum_variance = sum(standard_error^2),
      sum_se       = sum(standard_error),
      rho          = dplyr::first(rho),
      variance     = dplyr::first(setting_variance),
      .groups      = "drop"
    )

  stopifnot(all(settings$variance > 0), nrow(settings) >= 3L)

  fit <- metafor::rma.uni(
    yi      = settings$estimate,
    vi      = unname(settings$variance),
    method  = "REML",
    test    = "adhoc",
    control = list(threshold = 1e-12, maxiter = 10000)
  )
  settings$weight <- as.numeric(weights(fit)) / 100

  list(
    settings  = settings,
    elections = elections,
    summary   = tibble::tibble(
      estimate       = as.numeric(stats::coef(fit)),
      standard_error = fit$se,
      conf_low       = fit$ci.lb,
      conf_high      = fit$ci.ub,
      settings       = fit$k,
      tau_squared    = fit$tau2,
      q              = fit$QE,
      i_squared      = fit$I2,
      df             = fit$k - 1,
      method         = "REML, modified Knapp-Hartung t(k-1)"
    )
  )
}

appendix_rural_gap <- function(settings) {
  stopifnot(all(settings$setting %in% c(urban_settings, "Rajasthan", "Uttar Pradesh", "West Bengal", "Bihar", "Tamil Nadu")))
  rural <- as.integer(!settings$setting %in% urban_settings)
  stopifnot(length(unique(rural)) == 2L, nrow(settings) > 2L)

  fit <- metafor::rma.uni(
    yi      = settings$estimate,
    vi      = unname(settings$variance),
    mods    = ~rural,
    method  = "REML",
    test    = "adhoc",
    control = list(threshold = 1e-12, maxiter = 10000)
  )

  tibble::tibble(
    estimate       = as.numeric(stats::coef(fit)[2L]),
    standard_error = fit$se[2L],
    conf_low       = fit$ci.lb[2L],
    conf_high      = fit$ci.ub[2L],
    p_value        = fit$pval[2L],
    urban_mean     = as.numeric(stats::coef(fit)[1L]),
    rural_mean     = sum(stats::coef(fit)),
    urban_settings = sum(rural == 0),
    rural_settings = sum(rural == 1),
    tau_squared    = fit$tau2,
    df             = fit$k - 2,
    method         = "REML rural indicator, modified Knapp-Hartung t(k-2)"
  )
}
