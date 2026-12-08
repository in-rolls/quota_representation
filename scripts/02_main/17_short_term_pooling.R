# 17_short_term_pooling.R
# Pools the six next-election Block-FE estimates across Rajasthan and UP using
# equation-level block influence scores for the full 6x6 joint covariance matrix
# (plus district clustering, sample-size weights, leave-one-out checks, and a
# 9,999-draw joint wild multiplier bootstrap).
#
# Outputs:
#   - figs/short_term_pooled.pdf (Figure 1)
#   - tabs/short_term_pooled.tex (Table C3)
#   - data/results/short_term_pooled.csv
#   - data/results/short_term_pooled_weights.csv
#   - data/results/short_term_joint_covariance.csv
#   - data/results/short_term_pool_components.csv
#   - data/results/short_term_pooled_figure.csv

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(fixest)
  library(ggplot2)
  library(knitr)
  library(cli)
  library(here)
  library(readr)
})

source(here("scripts/lib/config.R"))
source(here("scripts/lib/pooling.R"))

# 1. Main build: CSVs, Table C3, and Figure 1 ----------------------------------

build_short_term_pooling <- function() {
  cli_h1("Short-term pooling and joint block covariance")

  loaded    <- load_pool_panels()
  joint     <- pool_joint_scores(loaded$panels)
  district  <- pool_joint_scores(loaded$panels, "district")
  estimates <- joint$estimates

  for (i in seq_len(nrow(loaded$overlap))) {
    ov <- loaded$overlap[i, ]
    cli_inform("{toupper(ov$state)} overlap {ov$first} -> {ov$second}: {format(ov$shared_gps, big.mark = ',')} shared GPs")
  }

  existing <- read_csv("data/results/model_inference.csv", show_col_types = FALSE) |>
    filter(sample == "full", fixed_effects, variance == "cluster")
  existing <- existing[match(estimates$comparison, paste(existing$state, existing$period, sep = "_")), ]
  stopifnot(
    max(abs(existing$estimate - estimates$estimate)) < 1e-10,
    max(abs(existing$standard_error - estimates$standard_error)) < 1e-10,
    all(existing$n == estimates$n),
    all(existing$clusters == estimates$clusters)
  )

  w <- pool_weights(estimates)
  summaries <- list(
    pool_summary(joint, w, "Equal states and transitions"),
    pool_summary(joint, estimates$n / sum(estimates$n), "Analysis-sample weights"),
    pool_summary(district, w, "District clustering")
  )
  weights <- list(w, estimates$n / sum(estimates$n), w)

  for (state in unique(estimates$state)) {
    sw <- pool_weights(estimates, estimates$state != state)
    summaries[[length(summaries) + 1L]] <- pool_summary(
      joint, sw, paste("Omit", if (state == "raj") "Rajasthan" else "Uttar Pradesh")
    )
    weights[[length(weights) + 1L]] <- sw
  }

  for (id in estimates$comparison) {
    sw <- pool_weights(estimates, estimates$comparison != id)
    summaries[[length(summaries) + 1L]] <- pool_summary(joint, sw, paste("Omit", id))
    weights[[length(weights) + 1L]] <- sw
  }

  summary <- bind_rows(summaries)
  weight_table <- bind_rows(lapply(seq_along(weights), \(j) {
    data.frame(
      specification = summary$specification[j],
      comparison    = estimates$comparison,
      weight        = weights[[j]]
    )
  }))

  set.seed(5102026)
  boot <- matrix(NA_real_, 9999L, length(w))
  for (b in seq_len(nrow(boot))) {
    multiplier <- sample(c(-1, 1), nrow(joint$scores), replace = TRUE)
    boot[b, ] <- drop(crossprod(multiplier, joint$scores))
  }
  boot_average <- drop(boot %*% w)

  primary <- summary[1, ]
  bootstrap <- data.frame(
    specification  = "Joint wild multiplier bootstrap",
    estimate       = primary$estimate,
    standard_error = sd(boot_average),
    conf_low       = primary$estimate - unname(quantile(boot_average, 0.975)),
    conf_high      = primary$estimate - unname(quantile(boot_average, 0.025)),
    df             = NA_real_,
    control_mean   = primary$control_mean
  )
  summary <- bind_rows(summary, bootstrap)

  cli_inform(
    "Pooled average = {sprintf('%+.1f', 100 * primary$estimate)} pp (95% CI [{sprintf('%.1f', 100 * primary$conf_low)}, {sprintf('%.1f', 100 * primary$conf_high)}]) | bootstrap CI [{sprintf('%.1f', 100 * bootstrap$conf_low)}, {sprintf('%.1f', 100 * bootstrap$conf_high)}]"
  )

  covariance <- expand.grid(first = estimates$comparison, second = estimates$comparison, stringsAsFactors = FALSE)
  covariance$covariance          <- as.vector(joint$covariance)
  covariance$correlation         <- as.vector(cov2cor(joint$covariance))
  covariance$district_covariance <- as.vector(district$covariance)

  write_csv(summary,      "data/results/short_term_pooled.csv")
  write_csv(weight_table, "data/results/short_term_pooled_weights.csv")
  write_csv(covariance,   "data/results/short_term_joint_covariance.csv")
  write_csv(estimates,    "data/results/short_term_pool_components.csv")

  fmt <- function(x) format_number(100 * x)
  labels <- summary$specification
  for (j in seq_len(nrow(estimates))) {
    labels <- sub(
      estimates$comparison[j],
      paste(
        if (estimates$state[j] == "raj") "Rajasthan" else "UP",
        paste(2000L + as.integer(strsplit(estimates$period[j], "_", fixed = TRUE)[[1]]), collapse = "--")
      ),
      labels,
      fixed = TRUE
    )
  }

  table_df <- tibble::tibble(
    `Average or inference method` = labels,
    Estimate                      = fmt(summary$estimate),
    `95\\% interval`              = paste0("[", fmt(summary$conf_low), ", ", fmt(summary$conf_high), "]")
  )
  tex <- kable(
    table_df,
    format    = "latex",
    booktabs  = TRUE,
    escape    = FALSE,
    linesep   = "",
    align     = "lrr"
  )
  writeLines(trimws(strsplit(as.character(tex), "\n")[[1]], which = "right"), "tabs/short_term_pooled.tex")

  plot_data <- estimates |>
    mutate(
      conf_low  = estimate - qt(0.975, clusters - 1) * standard_error,
      conf_high = estimate + qt(0.975, clusters - 1) * standard_error,
      label     = paste(
        if_else(state == "raj", "Rajasthan", "Uttar Pradesh"),
        vapply(strsplit(period, "_", fixed = TRUE), \(x) paste(2000L + as.integer(x), collapse = " to "), character(1))
      ),
      pooled    = FALSE
    )

  plot_data <- bind_rows(
    primary |> mutate(label = "Average across states and elections", pooled = TRUE),
    plot_data
  ) |>
    mutate(
      position = rev(seq_len(n())),
      display  = paste0(fmt(estimate), " [", fmt(conf_low), ", ", fmt(conf_high), "]")
    )

  plot <- ggplot(plot_data, aes(x = 100 * estimate, y = position)) +
    geom_vline(xintercept = 0, color = FIG_STYLE$reference, linewidth = FIG_STYLE$reference_width, linetype = "dashed") +
    geom_segment(
      aes(x = 100 * conf_low, xend = 100 * conf_high, yend = position),
      linewidth = FIG_STYLE$interval_width,
      color     = FIG_STYLE$interval
    ) +
    geom_point(aes(shape = pooled), size = FIG_STYLE$point_size, color = FIG_STYLE$estimate) +
    geom_text(
      aes(label = fig_minus(display)),
      x      = 6.2,
      hjust  = 0,
      size   = FIG_STYLE$label_size,
      family = FIG_STYLE$family
    ) +
    scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 18), guide = "none") +
    scale_y_continuous(breaks = plot_data$position, labels = plot_data$label, expand = expansion(add = 0.6)) +
    scale_x_continuous(breaks = seq(-6, 6, 2), labels = axis_minus, limits = c(-6, 10.7)) +
    labs(x = "Effect on women winning the next open election (percentage points)", y = NULL) +
    theme_pub() +
    theme(
      panel.border = element_blank(),
      axis.ticks.y = element_blank(),
      axis.text.y  = element_text(hjust = 0),
      plot.margin  = margin(5, 5, 5, 5)
    )

  ggsave("figs/short_term_pooled.pdf", plot, width = FIG_WIDTH_FULL, height = 3.3, device = cairo_pdf)
  write_csv(plot_data, "data/results/short_term_pooled_figure.csv")

  cli_alert_success("Wrote {.path tabs/short_term_pooled.tex} and {.path figs/short_term_pooled.pdf}")
  invisible(list(loaded = loaded, joint = joint, district = district, summary = summary))
}

if (sys.nframe() == 0L) build_short_term_pooling()
