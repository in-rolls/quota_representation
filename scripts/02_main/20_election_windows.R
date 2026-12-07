library(arrow)
library(dplyr)
library(fixest)
library(ggplot2)
library(here)
source(here("scripts/lib/config.R"))

# For an h-election lookback, link only the h adjacent pairs it requires.
# Each contrast uses all-open controls over that same window.
rows <- list()
overlaps <- list()
direct <- list()
for (state in c("raj", "up")) {
  years <- c(2005, 2010, 2015, if (state == "raj") 2020 else 2021)
  memberships <- list()
  pairs <- lapply(1:3, function(i) {
    a <- years[i]
    b <- years[i + 1]
    file <- sprintf("%s_%02d_%02d.parquet", state, a %% 100, b %% 100)
    raw <- read_parquet(election_panel_path(state, file))
    key <- if (state == "raj") "source_id_" else "key_"
    block <- if (state == "raj") "dist_samiti_" else "dist_block_"
    d <- raw[c(paste0(key, c(a, b)), paste0("treat_", c(a, b)),
               paste0("female_winner_", b), paste0(block, b))]
    names(d) <- c(paste0("id", c(a, b)), paste0("q", c(a, b)), paste0("y", b), paste0("block", b))
    if (a == 2010) {
      d$common_block <- if (state == "raj") {
        stopifnot(!anyNA(raw$district_std_2010), !anyNA(raw$samiti_std_2010))
        paste(raw$district_std_2010, raw$samiti_std_2010, sep = "::")
      } else as.character(raw$dist_block_2010)
    }
    stopifnot(!anyNA(d[1:2]), !anyDuplicated(d[[1]]), !anyDuplicated(d[[2]]))
    d
  })
  for (start in 1:3) {
    window <- pairs[[start]]
    for (end in start:3) {
      if (end > start) {
        shared <- paste0(c("id", "q"), years[end])
        window <- inner_join(window, pairs[[end]], by = shared, relationship = "one-to-one")
      }
      h <- end - start + 1
      wave <- years[start:(end + 1)]
      histories <- window[paste0("q", wave)]
      history <- do.call(paste0, histories)
      y <- window[[paste0("y", tail(wave, 1))]]
      block <- window[[paste0("block", tail(wave, 1))]]
      if (h == 2) {
        keep <- history %in% c("010", "110") & !is.na(y)
        direct[[length(direct) + 1]] <- data.frame(state, year = tail(wave, 1),
          block = window$common_block[keep], id = window$id2010[keep],
          exposed = as.integer(history[keep] == "110"), y = y[keep])
      }
      for (design in c("Persistence", "Consecutive reservations")) {
        treated <- if (design == "Persistence") paste0("1", strrep("0", h)) else paste0(strrep("1", h), "0")
        control <- strrep("0", h + 1)
        keep <- history %in% c(treated, control) & !is.na(y) & !is.na(block)
        d <- data.frame(y = y[keep], block = block[keep], treated = as.integer(history[keep] == treated))
        fit <- feols(y ~ treated | block, d, vcov = ~block, ssc = MODEL_SSC, fixef.rm = "none")
        ci <- as.numeric(as.matrix(confint(fit, "treated")))
        stopifnot(nobs(fit) == nrow(d), length(ci) == 2)
        label <- paste(design, start, end, sep = "_")
        memberships[[label]] <- window[keep, paste0("id", wave), drop = FALSE]
        rows[[length(rows) + 1]] <- data.frame(state, design, h, start_year = wave[1],
          outcome_year = tail(wave, 1), treated, control, n = nrow(d), exposed_n = sum(d$treated),
          blocks = n_distinct(d$block), estimate = 100 * unname(coef(fit)["treated"]),
          low = 100 * ci[1], high = 100 * ci[2])
      }
    }
  }
  # A shared election-record ID identifies a repeated GP in overlapping windows.
  for (labels in combn(names(memberships), 2, simplify = FALSE)) {
    x <- memberships[[labels[1]]]
    z <- memberships[[labels[2]]]
    id <- intersect(names(x), names(z))
    if (!length(id)) next
    overlap <- vapply(id, function(k) sum(x[[k]] %in% z[[k]]), integer(1))
    stopifnot(length(unique(overlap)) == 1)
    overlaps[[length(overlaps) + 1]] <- data.frame(state, first = labels[1], second = labels[2],
      repeated_gps = overlap[1], row.names = NULL)
  }
}
d <- bind_rows(rows)
write.csv(d, here("data/results/election_windows.csv"), row.names = FALSE)
write.csv(bind_rows(overlaps), here("data/results/election_window_overlap.csv"), row.names = FALSE)
plot_data <- d |>
  filter(design == "Persistence") |>
  mutate(state = factor(state, c("raj", "up"), c("Rajasthan", "Uttar Pradesh")),
         window = paste0(c("First", "Second", "Third")[h], "   ", start_year, "-", outcome_year))
stopifnot(nrow(plot_data) == 12, !anyDuplicated(plot_data[c("state", "window")]))
p <- ggplot(plot_data, aes(estimate, reorder(window, -h * 10000 - start_year))) +
  geom_vline(xintercept = 0, color = "grey65") +
  geom_errorbar(aes(xmin = low, xmax = high), orientation = "y", width = .16) +
  geom_point(size = 2) +
  facet_wrap(vars(state), scales = "free_y") +
  labs(x = "Difference in women's winning rates (percentage points)", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank())
ggsave(here("figs/election_windows.pdf"), p, width = 9, height = 3.2)

# Within each block the fixed-effect slope weights the difference by n*p*(1-p).
# Resampling these sufficient statistics exactly reproduces refitting on whole blocks.
direct <- bind_rows(direct)
stopifnot(!anyNA(direct), !anyDuplicated(direct[c("state","year","id")]))
stats <- direct |>
  group_by(state, year, block) |>
  summarise(n = n(), treated = sum(exposed), xy = sum((exposed - mean(exposed)) * y),
            xx = sum((exposed - mean(exposed))^2), .groups = "drop")
set.seed(11022026)
report <- draws <- list()
for (st in unique(stats$state)) {
  part <- filter(stats, state == st)
  blocks <- unique(part$block)
  weights <- rmultinom(9999, length(blocks), rep(1, length(blocks)))
  for (yr in sort(unique(part$year))) {
    a <- filter(part, year == yr)
    w <- weights[match(a$block, blocks), , drop = FALSE]
    key <- paste(st, yr)
    draws[[key]] <- as.numeric(100 * crossprod(a$xy, w) / crossprod(a$xx, w))
    fit <- feols(y ~ exposed | block, filter(direct, state == st, year == yr))
    est <- 100 * sum(a$xy) / sum(a$xx)
    stopifnot(abs(est - 100 * coef(fit)[["exposed"]]) < 1e-8, all(is.finite(draws[[key]])))
    report[[key]] <- data.frame(state = st, year = yr, one = sum(a$n-a$treated),
      two = sum(a$treated), estimate = est, low = quantile(draws[[key]], .025),
      high = quantile(draws[[key]], .975), row.names = NULL)
  }
}
out <- bind_rows(report)
pooled <- rowMeans(do.call(cbind, draws))
pool <- c(mean(out$estimate), unname(quantile(pooled, c(.025, .975))))
stopifnot(nrow(out) == 4)
out <- bind_rows(out, data.frame(state = "Average", year = NA, one = NA, two = NA,
                                  estimate = pool[1], low = pool[2], high = pool[3]))
write.csv(out, here("data/results/consecutive_term_gain.csv"), row.names = FALSE)
fmt <- function(x) sprintf("%.1f", x)
counts <- function(x) ifelse(is.na(x), "---", format(x, big.mark = ",", trim = TRUE))
lines <- sprintf("%s & %s & %s & %s & $%s$ & $[%s, %s]$ \\\\",
  recode(out$state, raj = "Rajasthan", up = "UP"), ifelse(is.na(out$year), "---", out$year),
  counts(out$one), counts(out$two), fmt(out$estimate), fmt(out$low), fmt(out$high))
writeLines(c("\\begin{tabular}{llrrrr}\\toprule",
  "State & Open election & One term (GPs) & Two terms (GPs) & Difference (pp) & 95\\% interval \\\\",
  "\\midrule", lines[1:4], "\\midrule", lines[5], "\\bottomrule\\end{tabular}"),
  here("tabs/consecutive_term_gain.tex"))
writeLines(sprintf("\\newcommand{\\%s}{%s}", c("windowGain","windowGainLow","windowGainHigh"), fmt(pool)),
  here("tabs/election_window_numbers.tex"))

display <- out |>
  mutate(pooled = is.na(year),
    label = if_else(pooled, "Average across states and elections",
      paste(recode(state, raj = "Rajasthan", up = "Uttar Pradesh"), year)),
    position = if_else(pooled, n(), n() - row_number()),
    interval = sprintf("%.1f [%.1f, %.1f]", estimate, low, high))
gain_plot <- ggplot(display, aes(estimate, position)) +
  geom_vline(xintercept = 0, color = FIG_STYLE$reference, linewidth = FIG_STYLE$reference_width, linetype = "dashed") +
  geom_segment(aes(x = low, xend = high, yend = position), linewidth = FIG_STYLE$interval_width, color = FIG_STYLE$interval) +
  geom_point(aes(shape = pooled), size = FIG_STYLE$point_size, color = FIG_STYLE$estimate) +
  geom_text(aes(label = fig_minus(interval)), x = 7.2, hjust = 0, size = FIG_STYLE$label_size, family = FIG_STYLE$family) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 18), guide = "none") +
  scale_y_continuous(breaks = display$position, labels = display$label, expand = expansion(add = .6)) +
  scale_x_continuous(breaks = seq(-2, 6, 2), labels = axis_minus, limits = c(-2.5, 12)) +
  labs(x = "Difference in women's winning rates after two consecutive\nreserved terms versus one (percentage points)", y = NULL) +
  theme_pub() + theme(panel.border = element_blank(), axis.ticks.y = element_blank(),
    axis.text.y = element_text(hjust = 0))
ggsave(here("figs/consecutive_term_gain.pdf"), gain_plot, width = FIG_WIDTH_FULL, height = 2.8, device = cairo_pdf)
