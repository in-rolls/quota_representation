source(here::here("scripts/31_additional_evidence.R"))

read_fits <- function(state) {
  read_csv(here::here("data/results", paste0(state, "_inference.csv")), show_col_types = FALSE) |>
    filter(variance == "cluster")
}
rural <- bind_rows(
  read_fits("haryana") |> filter(sample == "full", fixed_effects) |> mutate(state = "Haryana"),
  read_fits("uttarakhand") |> filter(specification == "Block FE") |> mutate(state = "Uttarakhand"),
  read_fits("jharkhand") |> filter(period == "All seats", specification == "Block FE") |>
    mutate(state = "Jharkhand", period = "2015-2022"),
  read_fits("telangana") |> filter(period == "All seats", specification == "Mandal FE") |>
    mutate(state = "Telangana", period = "2019-2025")
) |> transmute(state, period, n, estimate, low = bootstrap_low, high = bootstrap_high)

ward_comparison <- function(city, file, prior, later) {
  wards <- arrow::read_parquet(here::here("data/cities", file)) |>
    filter(.data[[paste0("treat_", later)]] == 0) |>
    transmute(female = .data[[paste0("female_winner_", later)]],
      prior_quota = .data[[paste0("treat_", prior)]]) |>
    tidyr::drop_na()
  appendix_binary(wards, city) |>
    transmute(state = setting, period = paste(prior, later, sep = "-"), n, estimate,
      low = conf_low, high = conf_high)
}
wards <- bind_rows(ward_comparison("Mumbai", "mum_07_12.parquet", 2007, 2012),
  ward_comparison("Kolkata", "kol_10_15.parquet", 2010, 2015))
rows <- function(d) {
  sprintf("%s & %s & %s & $%.1f$ & $[%.1f, %.1f]$ \\\\", d$state,
    sub("-", "--", d$period), format(d$n, big.mark = ",", trim = TRUE),
    100 * d$estimate, 100 * d$low, 100 * d$high)
}
stopifnot(nrow(rural) == 5L, identical(wards$n, c(113L, 91L)))
writeLines(c("\\begin{tabular}{llrrr}\\toprule",
  "Setting & Elections & Open seats & Difference (pp) & 95\\% interval \\\\",
  "\\midrule\\multicolumn{5}{l}{\\emph{Village council heads}} \\\\", rows(rural),
  "\\midrule\\multicolumn{5}{l}{\\emph{Municipal councilors}} \\\\", rows(wards),
  "\\bottomrule\\end{tabular}"), here::here("tabs/supplementary_elections.tex"))

writeLines(sprintf("\\newcommand{\\appMumbaiLaterEstimate}{%.1f}",
  100 * wards$estimate[wards$state == "Mumbai"]), here::here("tabs/mumbai_later_estimate.tex"))
