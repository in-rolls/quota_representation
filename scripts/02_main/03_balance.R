# 03_balance.R
# Descriptive Census balance tests (Welch t-tests, standardized differences,
# pooled logistic LRT, and block-FE clustered Wald tests) across Rajasthan and UP.

library(readr)
library(dplyr)
library(arrow)
library(tidyr)
library(purrr)
library(here)
library(fixest)

source(here("scripts/lib/config.R"))
source(here("scripts/lib/utils.R"))
source(here("scripts/lib/census.R"))

balance_vars <- as.list(CENSUS_BALANCE)

compute_lr_p <- function(data, treatment_var, covariates) {
  fml <- reformulate(covariates, treatment_var)
  mod <- tryCatch(
    glm(fml, data = data, family = binomial(link = "logit")),
    error = \(e) NULL
  )
  if (is.null(mod)) return(NA_real_)

  null_mod <- glm(reformulate("1", treatment_var), data = data, family = binomial(link = "logit"))
  lr_stat <- anova(null_mod, mod, test = "LRT")$Deviance[2]
  if (is.na(lr_stat)) NA_real_ else 1 - pchisq(lr_stat, df = length(covariates))
}

compute_std_diff <- function(x, treated) {
  m1 <- mean(x[treated == 1], na.rm = TRUE)
  m0 <- mean(x[treated == 0], na.rm = TRUE)
  s1 <- sd(x[treated == 1], na.rm = TRUE)
  s0 <- sd(x[treated == 0], na.rm = TRUE)
  pooled_sd <- sqrt((s1^2 + s0^2) / 2)
  if (is.na(pooled_sd) || pooled_sd == 0) NA_real_ else abs(m1 - m0) / pooled_sd
}

compute_balance_stats <- function(data, treat_y1, treat_y2, state) {
  avail_vars <- intersect(names(balance_vars), names(data))
  stopifnot(length(avail_vars) > 0L)

  complete_df <- data |>
    filter(!is.na(.data[[treat_y1]]), !is.na(.data[[treat_y2]])) |>
    drop_na(all_of(avail_vars))
  stopifnot(nrow(complete_df) >= 100L)

  treated <- complete_df[[treat_y1]]

  ttest_results <- map(avail_vars, \(v) {
    vals <- complete_df[[v]]
    p_val <- tryCatch(t.test(vals ~ treated)$p.value, error = \(e) NA_real_)
    tibble(
      Variable = balance_vars[[v]],
      var_name = v,
      Mean_Treat = mean(vals[treated == 1], na.rm = TRUE),
      Mean_Control = mean(vals[treated == 0], na.rm = TRUE),
      p_ttest = p_val,
      std_diff = compute_std_diff(vals, treated)
    )
  }) |>
    list_rbind()

  p_lr <- compute_lr_p(complete_df, treat_y1, avail_vars)

  block_prefix <- if (state == "raj") "dist_samiti_" else "dist_block_"
  block <- paste0(block_prefix, sub("treat_", "", treat_y2))
  joint <- feols(
    as.formula(paste(treat_y1, "~", paste(avail_vars, collapse = " + "), "|", block)),
    data = complete_df,
    vcov = as.formula(paste("~", block)),
    ssc = MODEL_SSC,
    fixef.rm = "none"
  )
  p_block <- wald(joint, keep = avail_vars, print = FALSE)$p

  list(
    ttest_results = ttest_results,
    n_total = nrow(complete_df),
    p_lr = p_lr,
    p_block = p_block
  )
}

write_balance_table <- function(stats_list, state_label, label, headers, out_file) {
  fmt <- function(x, digits = 1) {
    ifelse(is.na(x), "--", sprintf(paste0("%.", digits, "f"), x))
  }

  s1 <- stats_list[[1]]
  s2 <- stats_list[[2]]
  s3 <- stats_list[[3]]

  body_rows <- map_chr(seq_len(nrow(s1$ttest_results)), \(i) {
    format_panel <- function(st) {
      row <- st$ttest_results[i, ]
      scale <- if (row$var_name %in% CENSUS_BALANCE_PERCENT) 100 else 1
      paste(
        fmt(row$Mean_Treat * scale),
        fmt(row$Mean_Control * scale),
        format_p_value(row$p_ttest),
        sep = " & "
      )
    }
    paste0(
      s1$ttest_results$Variable[i], " & ",
      format_panel(s1), " & ",
      format_panel(s2), " & ",
      format_panel(s3), " \\\\"
    )
  })

  header_row <- paste0(
    "& \\multicolumn{3}{c}{", headers[1], "} & ",
    "\\multicolumn{3}{c}{", headers[2], "} & ",
    "\\multicolumn{3}{c}{", headers[3], "} \\\\"
  )

  tex <- c(
    "\\begin{table}[htbp]",
    paste0("\\caption{", state_label, ": Balance Tests for Quota Assignment}"),
    paste0("\\label{", label, "}"),
    "{\\centering\\scriptsize",
    "\\begin{tabular}{@{}lrrr rrr rrr@{}}",
    "\\toprule",
    header_row,
    "\\cmidrule(lr){2-4} \\cmidrule(lr){5-7} \\cmidrule(lr){8-10}",
    "Variable & Quota & Open & p & Quota & Open & p & Quota & Open & p \\\\",
    "\\midrule",
    body_rows,
    "\\midrule",
    paste0("N & \\multicolumn{3}{c}{", s1$n_total, "} & \\multicolumn{3}{c}{", s2$n_total, "} & \\multicolumn{3}{c}{", s3$n_total, "} \\\\"),
    paste0("Joint p (LR) & \\multicolumn{3}{c}{", format_p_value(s1$p_lr), "} & \\multicolumn{3}{c}{", format_p_value(s2$p_lr), "} & \\multicolumn{3}{c}{", format_p_value(s3$p_lr), "} \\\\"),
    paste0("Joint p (block) & \\multicolumn{3}{c}{", format_p_value(s1$p_block), "} & \\multicolumn{3}{c}{", format_p_value(s2$p_block), "} & \\multicolumn{3}{c}{", format_p_value(s3$p_block), "} \\\\"),
    "\\bottomrule",
    "\\end{tabular}",
    "\\par}",
    "",
    "\\vspace{0.5ex}",
    paste0(
      "\\parbox{\\linewidth}{\\scriptsize \\emph{Notes:} Balance tests for quota assignment across all ",
      state_label,
      " panels. ``Quota'' = GPs reserved for women in base year; ``Open'' = GPs not reserved. Covariates from the 2001 Census Village Directory (SHRUG). Availability is the percentage of GPs with an observed facility in at least one linked village; absence requires complete observed coverage. Counts per 1k use GP population. Maternity/child centers are maternity and child welfare centers. Water-source code sums are excluded because they do not identify facility counts or availability. p-values from t-tests. Joint p (LR) is a descriptive pooled logistic likelihood ratio test. Joint p (block) is a Wald test with district-samiti/block fixed effects and standard errors clustered at that level. These are balance diagnostics, not randomization inference.}"
    ),
    "\\end{table}"
  )

  writeLines(tex, here("tabs", out_file))
}

specs <- tribble(
  ~id,         ~state, ~period, ~y1,          ~y2,
  "raj_05_10", "raj",  "05_10", "treat_2005", "treat_2010",
  "raj_10_15", "raj",  "10_15", "treat_2010", "treat_2015",
  "raj_15_20", "raj",  "15_20", "treat_2015", "treat_2020",
  "up_05_10",  "up",   "05_10", "treat_2005", "treat_2010",
  "up_10_15",  "up",   "10_15", "treat_2010", "treat_2015",
  "up_15_21",  "up",   "15_21", "treat_2015", "treat_2021"
)

balance_results <- pmap(specs, \(id, state, period, y1, y2) {
  path <- here("data", state, paste0("shrug_gp_", state, "_", period, "_block.parquet"))
  panel <- read_parquet(path) |> census_balance_covariates()
  compute_balance_stats(panel, y1, y2, state)
}) |>
  set_names(specs$id)

write_balance_table(
  balance_results[c("raj_05_10", "raj_10_15", "raj_15_20")],
  state_label = "Rajasthan",
  label = "tab:balance_raj_2005_2010",
  headers = c("2005$\\rightarrow$2010", "2010$\\rightarrow$2015", "2015$\\rightarrow$2020"),
  out_file = "balance_raj.tex"
)

write_balance_table(
  balance_results[c("up_05_10", "up_10_15", "up_15_21")],
  state_label = "Uttar Pradesh",
  label = "tab:balance_up_2005_2010",
  headers = c("2005$\\rightarrow$2010", "2010$\\rightarrow$2015", "2015$\\rightarrow$2021"),
  out_file = "balance_up.tex"
)

imap(balance_results, \(res, id) {
  mutate(res$ttest_results, comparison = id, n = res$n_total, joint_p = res$p_block)
}) |>
  list_rbind() |>
  write_csv(here("data/results/census_balance.csv"))
