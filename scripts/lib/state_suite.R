# Parameterized runner for supplementary rural state extensions.
# Eliminates 6x copy-pasted scripts (Bihar, Haryana, Uttarakhand, Tamil Nadu, Jharkhand, Telangana).

write_state_assignment_diagnostics <- function(panels, prefix, dict, chi_caption, chi_label,
                                               rotation_notes, balance_vars) {
  transitions <- dplyr::bind_rows(lapply(names(panels), function(name) {
    p <- panels[[name]]
    p$data |>
      dplyr::count(prior = .data[[p$prior]], current = .data[[p$current]]) |>
      dplyr::group_by(prior) |>
      dplyr::mutate(share_of_prior = n / sum(n)) |>
      dplyr::ungroup() |>
      dplyr::mutate(period = name, .before = 1)
  }))
  write.csv(transitions, here::here("data/results", paste0(prefix, "_transitions.csv")), row.names = FALSE)

  chi <- dplyr::bind_rows(lapply(names(panels), function(name) {
    p <- panels[[name]]
    mat <- table(factor(p$data[[p$prior]], 0:1), factor(p$data[[p$current]], 0:1))
    test <- chisq.test(mat)
    data.frame(Comparison = name, statistic = unname(test$statistic), p.value = test$p.value, n = sum(mat))
  }))
  chi |>
    dplyr::mutate(statistic = round(statistic, 2), p.value = signif(p.value, 2)) |>
    knitr::kable(
      format = "latex", booktabs = TRUE,
      col.names = c("Comparison", "Chi-Squared", "P-Value", "GPs"),
      caption = chi_caption, label = chi_label
    ) |>
    kableExtra::kable_styling(latex_options = c("hold_position"), font_size = 8) |>
    kableExtra::save_kable(here::here("data/results", paste0(prefix, "_chi_sq.tex")))

  rotation <- lapply(panels, function(p) {
    fixest::feols(as.formula(paste(p$current, "~", p$prior)),
      data = p$data, vcov = as.formula(paste0("~dist_block_", p$year)),
      ssc = MODEL_SSC, fixef.rm = "none"
    )
  })
  aer_etable(rotation,
    file = here::here("data/results", paste0(prefix, "_treatment_reg.tex")),
    dict = dict, headers = list(names(panels)), notes = rotation_notes
  )

  balance <- dplyr::bind_rows(lapply(names(panels), function(name) {
    p <- panels[[name]]
    prior_year <- if (!is.null(p$prior_year)) p$prior_year else sub("treat_", "", p$prior)
    dplyr::bind_rows(lapply(balance_vars, function(v) {
      var <- paste0(v, "_", prior_year)
      d <- p$data[!is.na(p$data[[var]]), ]
      test <- t.test(d[[var]] ~ d[[p$current]])
      data.frame(
        period = name, variable = var,
        quota_mean = mean(d[[var]][d[[p$current]] == 1]),
        open_mean = mean(d[[var]][d[[p$current]] == 0]),
        p_value = test$p.value, n = nrow(d)
      )
    }))
  }))
  write.csv(balance, here::here("data/results", paste0(prefix, "_balance_electoral.csv")), row.names = FALSE)
}

run_caste_transition_state <- function(cfg) {
  message("=== ", cfg$title, " ===")
  panels <- cfg$panels
  write_state_assignment_diagnostics(
    panels = panels, prefix = cfg$prefix, dict = cfg$dict,
    chi_caption = cfg$chi_caption, chi_label = cfg$chi_label,
    rotation_notes = cfg$rotation_notes, balance_vars = cfg$balance_vars
  )

  open_seats <- lapply(panels, function(p) {
    d <- p$data[p$data[[p$current]] == 0 & !is.na(p$data[[paste0("female_winner_", p$year)]]), ]
    d$cluster_id <- as.integer(factor(d[[paste0("dist_block_", p$year)]]))
    d$transition_id <- as.integer(factor(d$caste_transition))
    d
  })
  support <- dplyr::bind_rows(lapply(names(panels), function(name) {
    p <- panels[[name]]
    open_seats[[name]] |>
      dplyr::group_by(caste_transition) |>
      dplyr::summarise(
        open_seats = dplyr::n(),
        prior_quota = sum(.data[[p$prior]] == 1),
        no_prior_quota = sum(.data[[p$prior]] == 0),
        .groups = "drop"
      ) |>
      dplyr::mutate(period = name, .before = 1)
  }))
  write.csv(support, here::here("data/results", paste0(cfg$prefix, "_support.csv")), row.names = FALSE)

  extra_out <- if (!is.null(cfg$extra_open_hook)) cfg$extra_open_hook(panels, open_seats) else NULL

  models <- list()
  rows <- list()
  test_index <- 0L
  for (name in names(panels)) {
    p <- panels[[name]]
    data <- open_seats[[name]]
    outcome <- paste0("female_winner_", p$year)
    for (spec in names(cfg$specs)) {
      fe <- cfg$specs[[spec]]
      formula <- as.formula(paste(outcome, "~", p$prior, if (length(fe)) paste("|", paste(fe, collapse = " + ")) else ""))
      model <- fixest::feols(formula, data = data, vcov = ~cluster_id, ssc = MODEL_SSC, fixef.rm = "none")
      stopifnot(nobs(model) == nrow(data))
      models[[paste(name, spec)]] <- model
      test_index <- test_index + 1L
      seed <- cfg$seed_fn(name, spec, test_index)
      boot <- if (length(fe)) run_boottest(model, p$prior, seed) else NULL
      treated <- data[[p$prior]] == 1
      for (variance in c("cluster", "HC1")) {
        vc <- if (variance == "cluster") ~cluster_id else "hetero"
        est <- tidy_feols(model, p$prior, vcov = vc, ssc = MODEL_SSC)
        rows[[length(rows) + 1L]] <- data.frame(
          state = cfg$state_code, period = name, specification = spec, outcome,
          contrast = p$prior, variance, n = est$n, clusters = dplyr::n_distinct(data$cluster_id),
          left_n = sum(treated), right_n = sum(!treated),
          left_mean = mean(data[[outcome]][treated]), right_mean = mean(data[[outcome]][!treated]),
          estimate = est$estimate, standard_error = est$standard_error,
          p_value = est$p_value, conf_low = est$conf_low, conf_high = est$conf_high,
          bootstrap_seed = if (is.null(boot)) NA_integer_ else seed,
          bootstrap_B = if (is.null(boot)) NA_integer_ else boot$boot_iter,
          bootstrap_p = if (is.null(boot)) NA_real_ else boot$p_val,
          bootstrap_low = if (is.null(boot)) NA_real_ else boot$conf_int[1],
          bootstrap_high = if (is.null(boot)) NA_real_ else boot$conf_int[2]
        )
      }
    }
  }
  inference <- dplyr::bind_rows(rows)
  if (!is.null(cfg$post_inference_check)) cfg$post_inference_check(inference, extra_out)
  write.csv(inference, here::here("data/results", paste0(cfg$prefix, "_inference.csv")), row.names = FALSE)

  aer_etable(models,
    file = here::here("data/results", paste0(cfg$prefix, "_short_term.tex")),
    dict = cfg$dict, keep = "%treat_",
    headers = cfg$short_term_headers(names(models)),
    notes = cfg$short_term_notes
  )

  placebo <- lapply(panels, function(p) {
    outcome <- paste0("female_winner_", p$prior_year)
    d <- p$data[p$data[[p$prior]] == 0 & !is.na(p$data[[outcome]]), ]
    block <- paste0("dist_block_", p$year)
    fixest::feols(as.formula(paste0(outcome, " ~ ", p$current, " | ", block, " + caste_transition")),
      data = d, vcov = as.formula(paste("~", block)), ssc = MODEL_SSC, fixef.rm = "none"
    )
  })
  aer_etable(placebo,
    file = here::here("data/results", paste0(cfg$prefix, "_placebo.tex")),
    dict = if (!is.null(cfg$placebo_dict)) cfg$placebo_dict else cfg$dict,
    headers = list(names(panels)), notes = cfg$placebo_notes
  )

  fig <- cfg$build_plot(inference)
  ggplot2::ggsave(here::here("figs", paste0(cfg$prefix, "_short_term_coefplot.pdf")), fig,
    width = cfg$fig_width, height = cfg$fig_height, device = cairo_pdf
  )
  invisible(inference)
}

run_eligible_district_state <- function(cfg) {
  message("=== ", cfg$title, " ===")
  panels <- cfg$panels
  write_state_assignment_diagnostics(
    panels = panels, prefix = cfg$prefix, dict = cfg$dict,
    chi_caption = cfg$chi_caption, chi_label = cfg$chi_label,
    rotation_notes = cfg$rotation_notes, balance_vars = cfg$balance_vars
  )

  with_sample <- function(panel, data, sample) {
    panel$data <- data
    panel$sample <- sample
    panel
  }
  samples <- list()
  support <- list()
  for (name in names(panels)) {
    p <- panels[[name]]
    open_mask <- if (!is.null(cfg$open_mask_fn)) cfg$open_mask_fn(p) else p$data[[p$current]] == 0
    open <- p$data[open_mask & !is.na(p$data[[paste0("female_winner_", p$year)]]), ]
    if (name %in% cfg$estimated) samples[[paste(name, "full")]] <- with_sample(p, open, "full")
    e <- eligible_districts(p$data, p$prior, p$current, paste0("district_", p$year))
    restricted <- open[open[[paste0("district_", p$year)]] %in% e$selected, ]
    support[[name]] <- data.frame(
      period = name, districts = e$districts, tested = e$tested,
      retained = length(e$selected), open_n = nrow(open), restricted_n = nrow(restricted)
    )
    if (name %in% cfg$estimated && nrow(restricted) > 0 && length(unique(restricted[[p$prior]])) == 2) {
      samples[[paste(name, "restricted")]] <- with_sample(p, restricted, "restricted")
    }
  }
  if (!is.null(cfg$extra_samples_fn)) samples <- cfg$extra_samples_fn(samples, panels, with_sample)
  write.csv(dplyr::bind_rows(support), here::here("data/results", paste0(cfg$prefix, "_restriction_support.csv")), row.names = FALSE)

  models <- list()
  rows <- list()
  test_index <- 0L
  for (id in names(samples)) {
    s <- samples[[id]]
    outcome <- paste0("female_winner_", s$year)
    block <- paste0("dist_block_", s$year)
    data <- s$data
    data$cluster_id <- as.integer(factor(data[[block]]))
    for (use_fe in c(FALSE, TRUE)) {
      formula <- as.formula(paste(outcome, "~", s$prior, if (use_fe) "| cluster_id" else ""))
      model <- fixest::feols(formula, data = data, vcov = ~cluster_id, ssc = MODEL_SSC, fixef.rm = "none")
      stopifnot(nobs(model) == nrow(data))
      models[[paste(id, if (use_fe) "FE" else "No FE")]] <- model
      test_index <- test_index + 1L
      seed <- cfg$seed_fn(id, s, use_fe, test_index)
      boot <- if (use_fe) run_boottest(model, s$prior, seed) else NULL
      treated <- data[[s$prior]] == 1
      for (variance in c("cluster", "HC1")) {
        vc <- if (variance == "cluster") ~cluster_id else "hetero"
        est <- tidy_feols(model, s$prior, vcov = vc, ssc = MODEL_SSC)
        rows[[length(rows) + 1L]] <- data.frame(
          state = cfg$state_code, period = sub(" .*", "", id), sample = s$sample,
          fixed_effects = use_fe, outcome, contrast = s$prior, variance,
          n = est$n, clusters = dplyr::n_distinct(data$cluster_id),
          left_n = sum(treated), right_n = sum(!treated),
          left_mean = mean(data[[outcome]][treated]), right_mean = mean(data[[outcome]][!treated]),
          estimate = est$estimate, standard_error = est$standard_error,
          p_value = est$p_value, conf_low = est$conf_low, conf_high = est$conf_high,
          bootstrap_seed = if (is.null(boot)) NA_integer_ else seed,
          bootstrap_B = if (is.null(boot)) NA_integer_ else boot$boot_iter,
          bootstrap_p = if (is.null(boot)) NA_real_ else boot$p_val,
          bootstrap_low = if (is.null(boot)) NA_real_ else boot$conf_int[1],
          bootstrap_high = if (is.null(boot)) NA_real_ else boot$conf_int[2]
        )
      }
    }
  }
  inference <- dplyr::bind_rows(rows)
  write.csv(inference, here::here("data/results", paste0(cfg$prefix, "_inference.csv")), row.names = FALSE)

  aer_etable(models,
    file = here::here("data/results", paste0(cfg$prefix, "_short_term.tex")),
    dict = c(cfg$dict, cluster_id = "(District, Block)"), keep = "%treat_",
    headers = list(sub(" (No FE|FE)$", "", names(models)), sub(".* ", "", sub(" No FE$", " NoFE", names(models)))),
    notes = cfg$short_term_notes
  )

  placebo <- lapply(panels[cfg$estimated], function(p) {
    prior_year <- sub("treat_", "", p$prior)
    d <- p$data[p$data[[p$prior]] == 0 & !is.na(p$data[[paste0("female_winner_", prior_year)]]), ]
    block <- paste0("dist_block_", p$year)
    fixest::feols(as.formula(paste0("female_winner_", prior_year, " ~ ", p$current, " | ", block)),
      data = d, vcov = as.formula(paste("~", block)), ssc = MODEL_SSC, fixef.rm = "none"
    )
  })
  aer_etable(placebo,
    file = here::here("data/results", paste0(cfg$prefix, "_placebo.tex")),
    dict = cfg$dict, headers = list(cfg$estimated), notes = cfg$placebo_notes
  )

  plot_data <- inference |>
    dplyr::filter(variance == "cluster", fixed_effects) |>
    dplyr::mutate(
      label = cfg$plot_label_fn(period, sample, left_n),
      low = dplyr::coalesce(bootstrap_low, conf_low),
      high = dplyr::coalesce(bootstrap_high, conf_high)
    )
  fig <- ggplot2::ggplot(plot_data, ggplot2::aes(x = estimate, y = reorder(label, estimate))) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = low, xmax = high), orientation = "y", width = 0.2, color = COLORS_PUB[1]) +
    ggplot2::geom_point(size = 2, color = COLORS_PUB[1]) +
    ggplot2::labs(x = cfg$plot_xlab, y = NULL) +
    theme_pub()
  ggplot2::ggsave(here::here("figs", paste0(cfg$prefix, "_short_term_coefplot.pdf")), fig,
    width = FIG_WIDTH_FULL, height = FIG_HEIGHT * 0.6, device = cairo_pdf
  )
  invisible(inference)
}
