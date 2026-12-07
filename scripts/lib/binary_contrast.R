# Difference in win rates and Newcombe-Wilson interval for two independent groups.
# Uses base stats::prop.test() Wilson endpoints + metafor::escalc() rather than
# adding DescTools to renv.lock for a two-line score-interval combination.
appendix_binary <- function(data, setting, specification = "Unadjusted", add = .5) {
  stopifnot(!anyNA(data[c("female", "prior_quota")]),
    all(data$female %in% 0:1), all(data$prior_quota %in% 0:1))
  y1 <- data$female[data$prior_quota == 1]
  y0 <- data$female[data$prior_quota == 0]
  n1 <- length(y1)
  n0 <- length(y0)
  stopifnot(n1 > 1L, n0 > 1L)
  p1 <- mean(y1)
  p0 <- mean(y0)
  wilson <- function(y) suppressWarnings(stats::prop.test(sum(y), length(y), correct = FALSE)$conf.int)
  ci1 <- wilson(y1)
  ci0 <- wilson(y0)
  variance <- metafor::escalc(measure = "RD", ai = sum(y1), bi = n1 - sum(y1),
    ci = sum(y0), di = n0 - sum(y0), add = add, to = "all", addyi = FALSE,
    addvi = TRUE, drop00 = FALSE, vtype = "UB")
  tibble(setting, specification, estimate = p1 - p0,
    standard_error = sqrt(variance$vi),
    conf_low = p1 - p0 - sqrt((p1 - ci1[1])^2 + (ci0[2] - p0)^2),
    conf_high = p1 - p0 + sqrt((p0 - ci0[1])^2 + (ci1[2] - p1)^2),
    n = n1 + n0, df = NA_integer_,
    inference = "Newcombe-Wilson interval; half-cell regularized variance for synthesis")
}
