root <- "audits/up_returns"
expected <- read.csv(file.path(root, "comparison.csv"))
columns <- c("base", "five", "all")
values <- lapply(columns, function(scenario) {
  load_table <- function(name) {
    read.csv(file.path(root, "results", scenario, paste0(name, ".csv")))
  }
  x <- load_table("model_inference")
  z <- subset(x, state == "up" & period == "05_10" & fixed_effects &
    sample == "full" & variance == "cluster")
  parts <- load_table("short_term_pool_components")
  stopifnot(nrow(z) == 1, nrow(parts) == 6, sum(!is.na(x$bootstrap_p)) == 54)
  c(100 * z$estimate, z$n, 100 * mean(parts$estimate))
})
actual <- do.call(cbind, values)
stopifnot(identical(dim(actual), c(nrow(expected), 3L)),
          all(is.finite(actual)), max(abs(actual - as.matrix(expected[columns]))) < 1e-7)
print(expected, row.names = FALSE)
