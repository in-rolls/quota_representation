# Shared inference, diagnostics, and aggregation helpers.

eligible_districts <- function(data, first, second, district) {
  p <- vapply(split(data, data[[district]]), function(d) {
    tab <- table(factor(d[[first]], levels = 0:1), factor(d[[second]], levels = 0:1))
    if (any(rowSums(tab) == 0) || any(colSums(tab) == 0)) {
      return(NA_real_)
    }
    suppressWarnings(chisq.test(tab, correct = FALSE)$p.value)
  }, numeric(1))
  list(selected = names(p)[!is.na(p) & p > 0.05], tested = sum(!is.na(p)), districts = length(p))
}

tidy_feols <- function(fit, term, vcov = NULL, ssc = MODEL_SSC) {
  fitted <- if (is.null(vcov)) fit else summary(fit, vcov = vcov, ssc = ssc)
  ci <- stats::confint(fitted)
  list(
    estimate = unname(stats::coef(fitted)[[term]]),
    standard_error = unname(fixest::se(fitted)[[term]]),
    p_value = unname(fixest::pvalue(fitted)[[term]]),
    conf_low = unname(ci[term, 1]),
    conf_high = unname(ci[term, 2]),
    n = stats::nobs(fitted)
  )
}

tidy_linear_contrast <- function(fit, weights, vcov = NULL, ssc = MODEL_SSC) {
  fitted <- if (is.null(vcov)) fit else summary(fit, vcov = vcov, ssc = ssc)
  estimate <- drop(t(weights) %*% coef(fitted))
  standard_error <- sqrt(drop(t(weights) %*% vcov(fitted) %*% weights))
  df <- fixest::degrees_freedom(fitted, "t")
  critical <- qt(0.975, df)
  list(
    estimate = estimate,
    standard_error = standard_error,
    df = df,
    p_value = 2 * pt(-abs(estimate / standard_error), df),
    conf_low = estimate - critical * standard_error,
    conf_high = estimate + critical * standard_error,
    n = nobs(fitted)
  )
}

tidy_lm_robust <- function(model, term, vcov_mat, df = stats::df.residual(model)) {
  ct <- lmtest::coeftest(model, vcov. = vcov_mat, df = df)
  ci <- lmtest::coefci(model, vcov. = vcov_mat, df = df, level = 0.95)
  list(
    estimate = unname(ct[term, "Estimate"]),
    standard_error = unname(ct[term, "Std. Error"]),
    p_value = unname(ct[term, 4]),
    conf_low = unname(ci[term, 1]),
    conf_high = unname(ci[term, 2]),
    df = df,
    n = nobs(model)
  )
}

run_boottest <- function(model, param, seed, clustid = "cluster_id", fe = "cluster_id", B = 9999L) {
  set.seed(seed)
  dqrng::dqset.seed(seed)
  boot <- fwildclusterboot::boottest(
    model,
    param = param, B = B, clustid = clustid, fe = fe,
    type = "rademacher", impose_null = TRUE, p_val_type = "two-tailed", conf_int = TRUE,
    sign_level = 0.05, engine = "R", sampling = "dqrng", nthreads = 1, maxiter = 100,
    ssc = fwildclusterboot::boot_ssc(
      adj = TRUE, fixef.K = "none", cluster.adj = TRUE, cluster.df = "conventional"
    )
  )
  stopifnot(boot$N == nobs(model), abs(boot$point_estimate - coef(model)[[param]]) < 1e-10)
  boot
}

mde_80 <- function(se) {
  (qnorm(0.975) + qnorm(0.80)) * se
}

fit_persistence <- function(d, y, seed = NA_integer_) {
  sample <- d |>
    dplyr::mutate(y = .data[[y]], block_id = as.integer(factor(block))) |>
    dplyr::filter(!is.na(y))

  model <- fixest::feols(
    y ~ exposed | block_id,
    data     = sample,
    vcov     = ~block_id,
    ssc      = MODEL_SSC,
    fixef.rm = "none"
  )
  stopifnot(stats::nobs(model) == nrow(sample), "exposed" %in% names(stats::coef(model)))

  est <- tidy_feols(model, "exposed")
  df  <- fixest::degrees_freedom(model, "t")

  block_support <- sample |>
    dplyr::summarise(n = dplyr::n(), mixed = dplyr::n_distinct(exposed) == 2L, .by = block)

  boot <- if (!is.na(seed)) {
    b <- run_boottest(model, "exposed", seed, clustid = "block_id", fe = "block_id")
    stopifnot(length(b$conf_int) == 2L, all(is.finite(b$conf_int)))
    b
  } else {
    NULL
  }

  tibble::tibble(
    n              = nrow(sample),
    treated_n      = sum(sample$exposed == 1),
    control_n      = sum(sample$exposed == 0),
    clusters       = nrow(block_support),
    mixed_clusters = sum(block_support$mixed),
    mixed_n        = sum(block_support$n[block_support$mixed]),
    treated_mean   = mean(sample$y[sample$exposed == 1]),
    control_mean   = mean(sample$y[sample$exposed == 0]),
    estimate       = est$estimate,
    standard_error = est$standard_error,
    df             = df,
    conf_low       = est$conf_low,
    conf_high      = est$conf_high,
    p_value        = est$p_value,
    bootstrap_seed = seed,
    bootstrap_p    = if (is.null(boot)) NA_real_ else boot$p_val,
    bootstrap_low  = if (is.null(boot)) NA_real_ else boot$conf_int[1],
    bootstrap_high = if (is.null(boot)) NA_real_ else boot$conf_int[2]
  )
}

sum_or_na <- function(x) {
  if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
}
