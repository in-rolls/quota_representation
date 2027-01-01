root <- "audits/up_returns"
expected <- read.csv(file.path(root, "comparison.csv"))
columns <- c("base", "five", "all")
baseline <- read.csv(file.path(root, "results/base/model_inference.csv"))
key <- c("state", "period", "sample", "fixed_effects", "outcome", "contrast", "variance")
stopifnot(nrow(baseline) == 108L, !anyDuplicated(baseline[key]))
values <- lapply(columns, function(scenario) {
  load_table <- function(name) {
    read.csv(file.path(root, "results", scenario, paste0(name, ".csv")))
  }
  x <- load_table("model_inference")
  z <- subset(x, state == "up" & period == "05_10" & fixed_effects &
    sample == "full" & variance == "cluster")
  counts <- subset(load_table("next_election_samples"), state == "up" & period == "05_10")
  stopifnot(nrow(counts) == 1L, counts$analysis_n == z$n,
            counts$linked == c(base = 41890, five = 41890, all = 42335)[scenario])
  stopifnot(nrow(x) == 108L, !anyDuplicated(x[key]))
  pairs <- merge(baseline, x, by = key)
  tested <- subset(pairs, !is.na(bootstrap_p.x))
  stopifnot(nrow(pairs) == 108L, nrow(tested) == 54L,
            all(tested$bootstrap_B.y == 9999),
            all(tested$bootstrap_seed.x == tested$bootstrap_seed.y),
            all((tested$bootstrap_p.x < .05) == (tested$bootstrap_p.y < .05)))
  tests <- unique(tested[c(setdiff(key, "variance"), "bootstrap_seed.x",
                           "bootstrap_p.x", "bootstrap_p.y")])
  stopifnot(nrow(tests) == 27L, !anyDuplicated(tests$bootstrap_seed.x),
            all(table(tested$bootstrap_seed.x, tested$variance) == 1L))
  parts <- load_table("short_term_pool_components")
  stopifnot(nrow(z) == 1, nrow(parts) == 6, sum(!is.na(x$bootstrap_p)) == 54)
  c(100 * z$estimate, z$n, 100 * mean(parts$estimate))
})
actual <- do.call(cbind, values)
stopifnot(identical(dim(actual), c(nrow(expected), 3L)),
          all(is.finite(actual)), max(abs(actual - as.matrix(expected[columns]))) < 1e-7)
print(expected, row.names = FALSE)
