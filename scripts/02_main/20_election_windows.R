# 20_election_windows.R
# Links only the adjacent wave pairs needed for each lookback window (h = 1, 2, 3)
# to avoid 4-wave panel attrition. Produces:
#   - Figure 3: persistence at 1st, 2nd, and 3rd open elections (figs/election_windows.pdf)
#   - Figure 2 & Table D1: direct gain of two consecutive reserved terms (110) vs.
#     one (010), with a 9,999-draw block bootstrap on within-block sufficient statistics
#     (figs/consecutive_term_gain.pdf, tabs/consecutive_term_gain.tex,
#      tabs/election_window_numbers.tex)

library(arrow)
library(dplyr)
library(purrr)
library(tibble)
library(fixest)
library(ggplot2)
library(knitr)
library(kableExtra)
library(cli)
library(here)

source(here("scripts/lib/config.R"))

# 1. Load adjacent wave pairs and fit persistence windows (Figure 3) -----------

load_adjacent_pairs <- function(state, years) {
  key_prefix   <- if (state == "raj") "source_id_" else "key_"
  block_prefix <- if (state == "raj") "dist_samiti_" else "dist_block_"

  map(1:3, \(i) {
    a    <- years[i]
    b    <- years[i + 1L]
    file <- sprintf("%s_%02d_%02d.parquet", state, a %% 100L, b %% 100L)
    raw  <- read_parquet(election_panel_path(state, file))

    d <- raw[c(
      paste0(key_prefix, c(a, b)),
      paste0("treat_", c(a, b)),
      paste0("female_winner_", b),
      paste0(block_prefix, b)
    )]
    names(d) <- c(paste0("id", c(a, b)), paste0("q", c(a, b)), paste0("y", b), paste0("block", b))

    if (a == 2010L) {
      d$common_block <- if (state == "raj") {
        stopifnot(!anyNA(raw$district_std_2010), !anyNA(raw$samiti_std_2010))
        paste(raw$district_std_2010, raw$samiti_std_2010, sep = "::")
      } else {
        as.character(raw$dist_block_2010)
      }
    }

    stopifnot(!anyNA(d[1:2]), !anyDuplicated(d[[1]]), !anyDuplicated(d[[2]]))
    d
  })
}

cli_h1("Election windows and consecutive-term gain")

persistence_rows <- list()
direct_samples   <- list()

for (state in c("raj", "up")) {
  years <- c(2005L, 2010L, 2015L, if (state == "raj") 2020L else 2021L)
  pairs <- load_adjacent_pairs(state, years)

  for (start in 1:3) {
    window <- pairs[[start]]

    for (end in start:3) {
      if (end > start) {
        shared <- paste0(c("id", "q"), years[end])
        window <- inner_join(window, pairs[[end]], by = shared, relationship = "one-to-one")
      }

      h       <- end - start + 1L
      wave    <- years[start:(end + 1L)]
      history <- do.call(paste0, window[paste0("q", wave)])
      y       <- window[[paste0("y", tail(wave, 1L))]]
      block   <- window[[paste0("block", tail(wave, 1L))]]

      # Direct two-consecutive-terms (110) vs. one-term (010) sample
      if (h == 2L) {
        keep <- history %in% c("010", "110") & !is.na(y)
        direct_samples[[length(direct_samples) + 1L]] <- tibble(
          state   = state,
          year    = tail(wave, 1L),
          block   = window$common_block[keep],
          id      = window$id2010[keep],
          exposed = as.integer(history[keep] == "110"),
          y       = y[keep]
        )
      }

      # Persistence: reserved in start year, open for all h subsequent elections
      treated <- paste0("1", strrep("0", h))
      control <- strrep("0", h + 1L)
      keep    <- history %in% c(treated, control) & !is.na(y) & !is.na(block)

      sample_df <- tibble(
        y       = y[keep],
        block   = block[keep],
        treated = as.integer(history[keep] == treated)
      )
      fit <- feols(y ~ treated | block, sample_df, vcov = ~block, ssc = MODEL_SSC, fixef.rm = "none")
      ci  <- as.numeric(as.matrix(confint(fit, "treated")))
      stopifnot(nobs(fit) == nrow(sample_df), length(ci) == 2L)

      persistence_rows[[length(persistence_rows) + 1L]] <- tibble(
        state        = state,
        h            = h,
        start_year   = wave[1L],
        outcome_year = tail(wave, 1L),
        n            = nrow(sample_df),
        exposed_n    = sum(sample_df$treated),
        blocks       = n_distinct(sample_df$block),
        estimate     = 100 * unname(coef(fit)["treated"]),
        low          = 100 * ci[1L],
        high         = 100 * ci[2L]
      )
    }
  }
}

plot_data <- bind_rows(persistence_rows) |>
  mutate(
    state  = factor(state, c("raj", "up"), c("Rajasthan", "Uttar Pradesh")),
    window = paste0(c("First", "Second", "Third")[h], "   ", start_year, "-", outcome_year)
  )
stopifnot(nrow(plot_data) == 12L, !anyDuplicated(plot_data[c("state", "window")]))

p_windows <- ggplot(plot_data, aes(estimate, reorder(window, -h * 10000 - start_year))) +
  geom_vline(xintercept = 0, color = "grey65") +
  geom_errorbar(aes(xmin = low, xmax = high), orientation = "y", width = 0.16) +
  geom_point(size = 2) +
  facet_wrap(vars(state), scales = "free_y") +
  labs(x = "Difference in women's winning rates (percentage points)", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor.y = element_blank())

ggsave(here("figs/election_windows.pdf"), p_windows, width = 9, height = 3.2)
cli_alert_success("Wrote {.path figs/election_windows.pdf}")

# 2. Block-bootstrap consecutive-term gain (Figure 2, Table D1, macros) --------

# Within each block the FE slope weights the difference by n*p*(1-p).
# Resampling these sufficient statistics exactly reproduces refitting on whole blocks.
direct <- bind_rows(direct_samples)
stopifnot(!anyNA(direct), !anyDuplicated(direct[c("state", "year", "id")]))

block_stats <- direct |>
  group_by(state, year, block) |>
  summarise(
    n       = n(),
    treated = sum(exposed),
    xy      = sum((exposed - mean(exposed)) * y),
    xx      = sum((exposed - mean(exposed))^2),
    .groups = "drop"
  )

set.seed(11022026)
report <- list()
draws  <- list()

for (st in unique(block_stats$state)) {
  part    <- filter(block_stats, state == st)
  blocks  <- unique(part$block)
  weights <- rmultinom(9999L, length(blocks), rep(1, length(blocks)))

  for (yr in sort(unique(part$year))) {
    a   <- filter(part, year == yr)
    w   <- weights[match(a$block, blocks), , drop = FALSE]
    key <- paste(st, yr)

    draws[[key]] <- as.numeric(100 * crossprod(a$xy, w) / crossprod(a$xx, w))
    fit <- feols(y ~ exposed | block, filter(direct, state == st, year == yr))
    est <- 100 * sum(a$xy) / sum(a$xx)
    stopifnot(abs(est - 100 * coef(fit)[["exposed"]]) < 1e-8, all(is.finite(draws[[key]])))

    report[[key]] <- tibble(
      state    = st,
      year     = yr,
      one      = sum(a$n - a$treated),
      two      = sum(a$treated),
      estimate = est,
      low      = unname(quantile(draws[[key]], 0.025)),
      high     = unname(quantile(draws[[key]], 0.975))
    )

    cli_inform(
      "{toupper(st)} {yr} (two vs. one term): N = {report[[key]]$two}/{report[[key]]$one} | diff = {sprintf('%+.1f', est)} pp [{sprintf('%.1f', report[[key]]$low)}, {sprintf('%.1f', report[[key]]$high)}]"
    )
  }
}

out <- bind_rows(report)
stopifnot(nrow(out) == 4L)

pooled <- rowMeans(do.call(cbind, draws))
pool   <- c(mean(out$estimate), unname(quantile(pooled, c(0.025, 0.975))))
out    <- bind_rows(
  out,
  tibble(state = "Average", year = NA_integer_, one = NA_integer_, two = NA_integer_,
         estimate = pool[1L], low = pool[2L], high = pool[3L])
)

cli_inform(
  "Pooled consecutive-term gain = {sprintf('%+.1f', pool[1L])} pp [{sprintf('%.1f', pool[2L])}, {sprintf('%.1f', pool[3L])}]"
)

# 3. Export Table D1, macros, and Figure 2 -------------------------------------

fmt    <- function(x) sprintf("%.1f", x)
counts <- function(x) if_else(is.na(x), "---", format(x, big.mark = ",", trim = TRUE))

table_df <- out |>
  transmute(
    State             = recode(state, raj = "Rajasthan", up = "UP"),
    `Open election`   = if_else(is.na(year), "---", as.character(year)),
    `One term (GPs)`  = counts(one),
    `Two terms (GPs)` = counts(two),
    `Difference (pp)` = paste0("$", fmt(estimate), "$"),
    `95\\% interval`  = paste0("$[", fmt(low), ", ", fmt(high), "]$")
  )

tex <- kable(
  table_df,
  format   = "latex",
  booktabs = TRUE,
  escape   = FALSE,
  linesep  = "",
  align    = "llrrrr"
) |>
  row_spec(4L, hline_after = TRUE)

writeLines(trimws(strsplit(as.character(tex), "\n")[[1]], which = "right"), here("tabs/consecutive_term_gain.tex"))
writeLines(
  sprintf("\\newcommand{\\%s}{%s}", c("windowGain", "windowGainLow", "windowGainHigh"), fmt(pool)),
  here("tabs/election_window_numbers.tex")
)

display <- out |>
  mutate(
    pooled   = is.na(year),
    label    = if_else(
      pooled,
      "Average across states and elections",
      paste(recode(state, raj = "Rajasthan", up = "Uttar Pradesh"), year)
    ),
    position = if_else(pooled, n(), n() - row_number()),
    interval = sprintf("%.1f [%.1f, %.1f]", estimate, low, high)
  )

gain_plot <- ggplot(display, aes(estimate, position)) +
  geom_vline(xintercept = 0, color = FIG_STYLE$reference, linewidth = FIG_STYLE$reference_width, linetype = "dashed") +
  geom_segment(aes(x = low, xend = high, yend = position), linewidth = FIG_STYLE$interval_width, color = FIG_STYLE$interval) +
  geom_point(aes(shape = pooled), size = FIG_STYLE$point_size, color = FIG_STYLE$estimate) +
  geom_text(aes(label = fig_minus(interval)), x = 7.2, hjust = 0, size = FIG_STYLE$label_size, family = FIG_STYLE$family) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 18), guide = "none") +
  scale_y_continuous(breaks = display$position, labels = display$label, expand = expansion(add = 0.6)) +
  scale_x_continuous(breaks = seq(-2, 6, 2), labels = axis_minus, limits = c(-2.5, 12)) +
  labs(x = "Difference in women's winning rates after two consecutive\nreserved terms versus one (percentage points)", y = NULL) +
  theme_pub() +
  theme(panel.border = element_blank(), axis.ticks.y = element_blank(), axis.text.y = element_text(hjust = 0))

ggsave(here("figs/consecutive_term_gain.pdf"), gain_plot, width = FIG_WIDTH_FULL, height = 2.8, device = cairo_pdf)
cli_alert_success("Wrote {.path tabs/consecutive_term_gain.tex}, {.path tabs/election_window_numbers.tex}, and {.path figs/consecutive_term_gain.pdf}")
