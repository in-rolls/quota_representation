# Compare the same specifications even if the export order changes.
old <- read.csv("data/results/model_inference.csv")
rerun <- read.csv("audits/up_returns/results/base/model_inference.csv")
key <- c("state", "period", "sample", "fixed_effects", "outcome", "contrast", "variance")
stopifnot(identical(names(old), names(rerun)), !anyDuplicated(old[key]),
          !anyDuplicated(rerun[key]), nrow(old) == 108L)
pairs <- merge(old, rerun, by = key, all = TRUE, suffixes = c(".old", ".new"))
stopifnot(nrow(pairs) == nrow(old), nrow(rerun) == nrow(old))
for (field in setdiff(names(old), c(key, "bootstrap_p", "bootstrap_low", "bootstrap_high"))) {
  stopifnot(identical(pairs[[paste0(field, ".old")]], pairs[[paste0(field, ".new")]]))
}
stopifnot(identical(is.na(pairs$bootstrap_p.old), is.na(pairs$bootstrap_p.new)))
tested <- subset(pairs, !is.na(bootstrap_p.old))
# The same draw is reported under both conventional standard-error methods.
stopifnot(all(table(tested$bootstrap_seed.old, tested$variance) == 1L))
key <- setdiff(key, "variance")
tested <- unique(tested[c(key, "bootstrap_seed.old", "bootstrap_p.old", "bootstrap_p.new")])
stopifnot(!anyDuplicated(tested$bootstrap_seed.old), sum(tested$state == "up") == 13L,
          sum(tested$state == "raj") == 14L)
delta <- abs(tested$bootstrap_p.old - tested$bootstrap_p.new)
# Ignore export rounding far below the resolution of 9,999 draws.
changed <- delta > 1e-10
stopifnot(nrow(tested) == 27L, sum(changed) == 5L, all(tested$state[changed] == "up"),
          tested$bootstrap_seed.old[which.max(delta)] == 120046L,
          abs(max(delta) - 0.00410041) < 1e-8,
          all((tested$bootstrap_p.old < .05) == (tested$bootstrap_p.new < .05)))
print(tested[changed, c(key, "bootstrap_seed.old", "bootstrap_p.old", "bootstrap_p.new")],
      row.names = FALSE)
cat("Largest absolute difference", max(delta), "\n")
