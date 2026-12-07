suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(fixest)
})
file <- here::here("data/inferred/rajasthan_2026/linked_winners.parquet")
seats <- read_parquet(file) |>
  mutate(block = interaction(district_key, block_key, drop = TRUE),
    score = winner_female_probability_from_name)

open <- filter(seats, !reserved_2026, !is.na(primary_reserved_woman))
compare <- function(d, label, y = "score", prior = "primary_reserved_woman") {
  d <- transmute(d, y = .data[[y]], prior = .data[[prior]], block) |> tidyr::drop_na()
  fit <- feols(y ~ prior | block, d, vcov = ~block, fixef.rm = "none")
  limits <- confint(fit)
  tibble(sample = label, outcome = y, n = nrow(d), blocks = n_distinct(d$block),
    mixed_blocks = sum(tapply(d$prior, droplevels(d$block), n_distinct) == 2),
    prior_open = sum(d$prior == 0), prior_reserved = sum(d$prior == 1),
    mean_open = mean(d$y[d$prior == 0]), mean_reserved = mean(d$y[d$prior == 1]),
    difference = unname(coef(fit)[1]), low = limits[1, 1], high = limits[1, 2])
}
fits <- bind_rows(compare(open, "Exact district, block and GP"),
  compare(filter(open, winner_latin_method == "source"), "Names printed in Latin script"),
  compare(filter(open, score < .4 | score > .6), "Exclude scores from 0.4 to 0.6"),
  compare(filter(seats, !reserved_2026), "Allow district changes in uniquely named blocks",
    prior = "prior_district_sensitivity"),
  compare(open, "Exact district, block and GP", "candidate_count"),
  compare(open, "Exact district, block and GP", "unopposed"))
readr::write_csv(fits, here::here("data/results/raj_2026_comparisons.csv"))
print(as.data.frame(fits), digits = 4, row.names = FALSE)

shown <- filter(fits, outcome == "score")
labels <- c("Exact district, block, and GP", "\\quad Names printed in Latin script",
  "\\quad Exclude scores from 0.4 to 0.6", "Allow district name to change")
rows <- sprintf("%s & %s & %d & $%.1f$ & $[%.1f, %.1f]$ \\\\", labels,
  format(shown$n, big.mark = ",", trim = TRUE), shown$mixed_blocks, 100 * shown$difference,
  100 * shown$low, 100 * shown$high)
writeLines(c("\\begin{tabular}{lrrrr}\\toprule",
  "Sample & Open seats & Blocks with both histories & Difference (pp) & 95\\% interval \\\\",
  "\\midrule", rows, "\\bottomrule\\end{tabular}"), here::here("tabs/raj_2026_comparisons.tex"))
