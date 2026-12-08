# 15_bootstrap_inference.R
# Unified inference and 9,999-draw wild cluster bootstrap engine for both
# next-election (short-term) and 4-wave cumulative reservation-history models,
# in full samples and restricted-district samples (chi-squared p > 0.05).
#
# Usage:
#   Rscript --vanilla scripts/02_main/15_bootstrap_inference.R               # full run
#   Rscript --vanilla scripts/02_main/15_bootstrap_inference.R --tables-only # rebuild .tex from CSV
#
# Outputs:
#   - data/results/model_inference.csv
#   - data/model_bootstrap.rds
#   - tabs/short_term_bootstrap.tex
#   - tabs/cumulative_contrasts.tex (Table D2)

library(arrow)
library(dplyr)
library(fixest)
library(fwildclusterboot)
library(kableExtra)
library(cli)
library(here)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/utils.R"))
setFixest_nthreads(1)

# 1. LaTeX table exporter ------------------------------------------------------

write_inference_tables <- function(inference) {
  primary <- inference |>
    filter(fixed_effects, variance == "cluster", sample %in% c("full", "restricted"))

  for (histories in c(FALSE, TRUE)) {
    data <- primary |>
      filter(grepl("-", contrast) == histories)

    display <- data |>
      transmute(
        State          = recode(state, raj = "Rajasthan", up = "UP"),
        Elections      = paste0("20", sub("_", "--20", period)),
        Sample         = sample,
        History        = contrast,
        `N (L/R)`      = paste0(left_n, "/", right_n),
        `Mixed blocks` = common_clusters,
        Estimate       = format_number(100 * estimate),
        `Cluster CI`   = sprintf("[%.1f, %.1f]", 100 * conf_low, 100 * conf_high),
        `Bootstrap CI` = sprintf("[%.1f, %.1f]", 100 * bootstrap_low, 100 * bootstrap_high),
        MDE            = format_number(100 * mde_80)
      )

    if (histories) display$Elections <- NULL else display$History <- NULL

    file <- if (histories) "cumulative_contrasts" else "short_term_bootstrap"
    caption <- if (histories) {
      "Reservation-History Contrasts: Support, Inference, and Precision"
    } else {
      "Next-Election Estimates: Support, Inference, and Precision"
    }

    support_note <- if (histories) {
      sizes <- distinct(data, state, sample, n)
      paste(
        "Model samples:",
        paste(
          paste(
            recode(sizes$state, raj = "Rajasthan", up = "UP"),
            sizes$sample,
            format(sizes$n, big.mark = ",", trim = TRUE)
          ),
          collapse = "; "
        ),
        "."
      )
    } else {
      "L/R counts denote prior quota/non-quota offices. The model sample is their sum."
    }

    tex <- knitr::kable(
      display,
      format    = "latex",
      booktabs  = TRUE,
      row.names = FALSE,
      caption   = caption,
      label     = file
    ) |>
      kable_styling(font_size = 8, latex_options = "scale_down") |>
      footnote(
        general = paste(
          "Estimates, 95% intervals, and approximate minimum detectable effects (MDEs) are in percentage points.",
          "All models include block fixed effects and cluster by block.",
          "Mixed blocks contain both compared groups; L/R counts refer to the left/right groups in each contrast.",
          support_note,
          "Bootstrap intervals use 9,999 null-imposed wild cluster draws.",
          "MDEs use a normal approximation at 80% power and two-sided 5% size."
        ),
        threeparttable = TRUE
      )

    out_path <- here("tabs", paste0(file, ".tex"))
    writeLines(trimws(strsplit(as.character(tex), "\n")[[1]], which = "right"), out_path)
    cli_alert_success("Wrote {.path tabs/{file}.tex}")
  }
}

if ("--tables-only" %in% commandArgs(trailingOnly = TRUE)) {
  write_inference_tables(read.csv(here("data/results/model_inference.csv")))
  quit(save = "no")
}

# 2. Estimation + wild cluster bootstrap runner --------------------------------

source(here("scripts/lib/inference.R"))

bootstrap_results <- list()
inference_rows    <- list()
test_index        <- 0L

fit_inference <- function(data, state, period, sample, outcome, treatment, block,
                          cumulative = FALSE, bootstrap = TRUE) {
  required <- c(outcome, treatment, block)
  data <- data[complete.cases(data[, required]), , drop = FALSE]
  if (nrow(data) == 0L) return(invisible(NULL))

  # fwildclusterboot extracts cluster labels through a numeric model frame.
  data[[block]] <- as.integer(factor(data[[block]]))

  contrasts <- if (cumulative) {
    list(
      `111-000` = c("treat_2005", "treat_2010", "treat_2015", "treat_2005:treat_2010", "treat_2005:treat_2015", "treat_2010:treat_2015", "treat_2005:treat_2010:treat_2015"),
      `111-001` = c("treat_2005", "treat_2010", "treat_2005:treat_2010", "treat_2005:treat_2015", "treat_2010:treat_2015", "treat_2005:treat_2010:treat_2015"),
      `101-001` = c("treat_2005", "treat_2005:treat_2015"),
      `011-001` = c("treat_2010", "treat_2010:treat_2015")
    )
  } else {
    setNames(list(treatment), treatment)
  }

  rhs <- paste(treatment, collapse = if (cumulative) " * " else " + ")

  for (use_fe in c(FALSE, TRUE)) {
    formula <- as.formula(paste(outcome, "~", rhs, if (use_fe) paste("|", block) else ""))
    model <- feols(
      formula,
      data     = data,
      vcov     = as.formula(paste("~", block)),
      ssc      = MODEL_SSC,
      fixef.rm = "none"
    )
    stopifnot(nobs(model) == nrow(data))

    for (contrast in names(contrasts)) {
      terms <- contrasts[[contrast]]
      if (!all(terms %in% names(coef(model)))) {
        stop("Unsupported contrast: ", state, " ", period, " ", sample, " ", contrast)
      }

      if (cumulative) {
        history <- do.call(paste0, data[treatment])
        sides   <- strsplit(contrast, "-", fixed = TRUE)[[1]]
        left    <- history == sides[1]
        right   <- history == sides[2]
      } else {
        left  <- data[[treatment]] == 1
        right <- data[[treatment]] == 0
      }

      left_blocks  <- unique(data[[block]][left])
      right_blocks <- unique(data[[block]][right])
      weights      <- as.numeric(names(coef(model)) %in% terms)
      estimate     <- sum(coef(model) * weights)

      test_index <<- test_index + 1L
      seed <- 120000L + test_index
      boot <- NULL
      id   <- paste(state, period, sample, if (use_fe) "FE" else "NoFE", contrast, sep = "_")

      if (use_fe && bootstrap) {
        cli_inform("Wild cluster bootstrap: {id} (seed = {seed}, B = 9,999)")
        set.seed(seed)
        dqrng::dqset.seed(seed)

        run_bootstrap <- function() {
          boottest(
            model,
            param       = terms,
            R           = rep(1, length(terms)),
            r           = 0,
            B           = 9999,
            clustid     = block,
            fe          = block,
            type        = "rademacher",
            impose_null = TRUE,
            p_val_type  = "two-tailed",
            conf_int    = TRUE,
            sign_level  = 0.05,
            engine      = "R",
            sampling    = "dqrng",
            nthreads    = 1,
            maxiter     = 100,
            ssc         = boot_ssc(adj = TRUE, fixef.K = "none", cluster.adj = TRUE, cluster.df = "conventional")
          )
        }

        boot <- run_bootstrap()
        if (length(bootstrap_results) == 0L) {
          set.seed(seed)
          dqrng::dqset.seed(seed)
          repeated <- run_bootstrap()
          stopifnot(
            identical(boot$p_val, repeated$p_val),
            identical(boot$conf_int, repeated$conf_int),
            identical(boot$t_boot, repeated$t_boot)
          )
          cli_alert_success("Verified seeded bootstrap reproducibility on {id}")
        }

        stopifnot(
          abs(boot$point_estimate - estimate) < 1e-10,
          length(boot$conf_int) == 2L,
          all(is.finite(boot$conf_int)),
          boot$conf_int[1] < boot$conf_int[2],
          boot$N == nobs(model)
        )
        bootstrap_results[[id]] <<- boot
      }

      for (variance in c("cluster", "HC1")) {
        vc  <- if (variance == "cluster") as.formula(paste("~", block)) else "hetero"
        est <- tidy_linear_contrast(model, weights, vcov = vc, ssc = MODEL_SSC)
        ci  <- if (is.null(boot)) c(NA_real_, NA_real_) else as.numeric(boot$conf_int)

        inference_rows[[length(inference_rows) + 1L]] <<- data.frame(
          state,
          period,
          sample,
          fixed_effects   = use_fe,
          outcome,
          contrast,
          variance,
          n               = est$n,
          clusters        = n_distinct(data[[block]]),
          left_n          = sum(left),
          right_n         = sum(right),
          left_clusters   = length(left_blocks),
          right_clusters  = length(right_blocks),
          common_clusters = length(intersect(left_blocks, right_blocks)),
          left_mean       = mean(data[[outcome]][left]),
          right_mean      = mean(data[[outcome]][right]),
          estimate        = est$estimate,
          standard_error  = est$standard_error,
          p_value         = est$p_value,
          conf_low        = est$conf_low,
          conf_high       = est$conf_high,
          mde_80          = mde_80(est$standard_error),
          bootstrap_seed  = if (!is.null(boot)) seed else NA_integer_,
          bootstrap_B     = if (is.null(boot)) NA_integer_ else boot$boot_iter,
          bootstrap_p     = if (is.null(boot)) NA_real_ else boot$p_val,
          bootstrap_low   = ci[1],
          bootstrap_high  = ci[2]
        )
      }
    }
  }
}

# 3. Run short-term and 4-wave cumulative models -------------------------------

cli_h1("Bootstrap inference (short-term + 4-wave cumulative)")

for (state in c("raj", "up")) {
  panels <- if (state == "raj") c("05_10", "10_15", "15_20") else c("05_10", "10_15", "15_21")

  for (panel in panels) {
    years     <- paste0("20", strsplit(panel, "_")[[1]])
    treatment <- paste0("treat_", years[1])
    current   <- paste0("treat_", years[2])
    outcome   <- paste0("female_winner_", years[2])
    district  <- paste0(if (state == "raj") "district_std_" else "district_name_canonical_", years[2])
    block     <- paste0(if (state == "raj") "dist_samiti_" else "dist_block_", years[2])

    data <- as.data.frame(
      read_analysis_parquet(election_panel_path(state, paste0(state, "_", panel, ".parquet")))
    )
    open <- data[!is.na(data[[current]]) & data[[current]] == 0, ]
    elig <- eligible_districts(data, treatment, current, district)

    cli_inform(
      "{toupper(state)} {panel}: {length(elig$selected)}/{elig$districts} districts pass transition chi-sq p > 0.05"
    )

    fit_inference(open, state, panel, "full", outcome, treatment, block)
    fit_inference(open[open[[district]] %in% elig$selected, ], state, panel, "restricted", outcome, treatment, block)
  }

  end      <- if (state == "raj") "2020" else "2021"
  panel    <- if (state == "raj") "05_20" else "05_21"
  district <- if (state == "raj") "district_std_2015" else "district_name_canonical_2015"
  block    <- paste0(if (state == "raj") "dist_samiti_" else "dist_block_", end)
  outcome  <- paste0("female_winner_", end)
  current  <- paste0("treat_", end)

  data <- as.data.frame(
    read_analysis_parquet(election_panel_path(state, paste0(state, "_", panel, ".parquet")))
  )
  open        <- data[!is.na(data[[current]]) & data[[current]] == 0, ]
  transitions <- list(c("2005", "2010"), c("2010", "2015"), c("2015", end))
  eligible    <- lapply(transitions, \(years) {
    eligible_districts(data, paste0("treat_", years[1]), paste0("treat_", years[2]), district)$selected
  })
  retained <- Reduce(intersect, eligible[1:2])

  cli_inform(
    "{toupper(state)} {panel} (4-way): {length(retained)} districts pass both 05->10 and 10->15 p > 0.05"
  )

  fit_inference(open, state, panel, "full", outcome, c("treat_2005", "treat_2010", "treat_2015"), block, TRUE)
  fit_inference(
    open[open[[district]] %in% retained, ],
    state, panel, "restricted", outcome, c("treat_2005", "treat_2010", "treat_2015"), block, TRUE
  )
}

inference <- bind_rows(inference_rows)
write.csv(inference, here("data/results/model_inference.csv"), row.names = FALSE)
saveRDS(bootstrap_results, here("data/model_bootstrap.rds"))

write_inference_tables(inference)
cli_alert_success("Saved model_inference.csv, model_bootstrap.rds, and contrast tables")
