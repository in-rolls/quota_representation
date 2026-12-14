#!/usr/bin/env Rscript
# Audit GP-head records and published links in pinned local_elections.
# Writes data/results/rural_coverage.csv.

suppressPackageStartupMessages({
  library(arrow)
  library(cli)
  library(dplyr)
  library(here)
  library(stringr)
  library(tibble)
  library(tidyr)
  library(yaml)
})

git_out <- function(repo, args) {
  out <- system2("git", c("-C", repo, args), stdout = TRUE, stderr = TRUE)
  status <- attr(out, "status")
  if (!is.null(status) && status != 0L) {
    cli_abort("git command failed: {.code git {paste(args, collapse = ' ')}}")
  }
  paste(out, collapse = "\n")
}

read_pinned_parquet <- function(repo, rel, expected_blob, col_select = NULL) {
  path <- file.path(repo, rel)
  actual <- trimws(git_out(repo, c("hash-object", path)))
  if (!identical(actual, expected_blob)) {
    cli_abort("{.path {rel}} differs from the pinned national release")
  }
  if (is.null(col_select)) {
    read_parquet(path)
  } else {
    read_parquet(path, col_select = all_of(col_select))
  }
}

maharashtra_candidates <- function(repo, ref) {
  read_supp <- function(name) {
    rel <- paste0("data/maharashtra/release/", name, ".parquet")
    expected <- trimws(git_out(repo, c("rev-parse", paste0(ref, ":", rel))))
    read_pinned_parquet(repo, rel, expected)
  }

  seats <- read_supp("sarpanch_results")
  stopifnot(!anyDuplicated(seats$seat_event_id))
  links <- read_supp("gp_link_candidates")

  groups <- links |> distinct(.data$from_year, .data$to_year)
  rows <- lapply(seq_len(nrow(groups)), function(i) {
    a <- groups$from_year[i]
    b <- groups$to_year[i]
    grp <- links |> filter(.data$from_year == a, .data$to_year == b)
    kept <- grp |> filter(.data$disposition == "candidate")

    prior <- seats[match(kept$from_event_ids, seats$seat_event_id), ]
    later <- seats[match(kept$to_event_ids, seats$seat_event_id), ]
    stopifnot(all(prior$year == a), all(later$year == b))

    scored <- prior[later$reserved_woman == 0 & !is.na(later$winner_woman_from_candidates), ]
    count_disp <- function(val) sum(grp$disposition == val, na.rm = TRUE)

    tibble(
      record = "candidate_links",
      state = "maharashtra",
      from_year = as.integer(a),
      to_year = as.integer(b),
      state_source = "local_elections_maharashtra",
      exact_name_pairs = nrow(grp),
      ambiguous_endpoint_pairs = count_disp("ambiguous_endpoint"),
      conflicting_quota_pairs = count_disp("conflicting_quota"),
      intervening_event_pairs = count_disp("intervening_event"),
      intervening_general_pairs = sum(coalesce(grp$intervening_general_ids != "", FALSE)),
      intervening_by_election_pairs = sum(coalesce(grp$intervening_by_election_ids != "", FALSE)),
      unresolved_event_order_pairs = count_disp("unresolved_event_order"),
      pairs_without_observed_interruption = nrow(kept),
      prior_reserved_sex_field = sum(scored$reserved_woman == 1, na.rm = TRUE),
      prior_open_sex_field = sum(scored$reserved_woman == 0, na.rm = TRUE)
    )
  })
  bind_rows(rows)
}

main <- function() {
  cli_h1("11_rural_coverage: audit GP-head records and links in local_elections")
  manifest <- read_yaml(here("data/manifest.yaml"))
  national <- manifest$upstream$local_elections
  repo <- normalizePath(file.path(here(), national$sibling), mustWork = TRUE)

  tree_lines <- strsplit(git_out(repo, c("ls-tree", "-r", national$ref, "data/master")), "\n")[[1]]
  blobs <- setNames(
    vapply(tree_lines, function(ln) strsplit(strsplit(ln, "\t")[[1]][1], " +")[[1]][3], character(1)),
    vapply(tree_lines, function(ln) strsplit(ln, "\t")[[1]][2], character(1))
  )

  read_master <- function(name, col_select = NULL) {
    rel <- paste0("data/master/", name, ".parquet")
    read_pinned_parquet(repo, rel, blobs[[rel]], col_select = col_select)
  }

  master_files <- names(blobs)[grepl("master_.*\\.parquet$", names(blobs)) & !grepl("extras", names(blobs))]
  states <- sub("^master_", "", sub("\\.parquet$", "", basename(master_files)))

  cols <- c("tier", "year", "row_id", "election_type", "reserved_woman", "quality_flags", "winner", "source_repo")
  frames <- list()
  rows <- list()

  for (st in states) {
    df <- read_master(paste0("master_", st), col_select = cols) |>
      filter(.data$tier == "gp_head") |>
      select(-"tier")
    if (nrow(df) == 0L) {
      rows[[length(rows) + 1L]] <- tibble(record = "no_gp_head", state = st, gp_head_rows = 0L)
      next
    }
    frames[[length(frames) + 1L]] <- df |>
      mutate(
        election_type = as.character(.data$election_type),
        quality_flags = as.character(.data$quality_flags),
        winner = as.character(.data$winner),
        reserved_woman = as.integer(.data$reserved_woman),
        state = st
      )
  }

  heads <- bind_rows(frames)
  stopifnot(!anyDuplicated(heads$row_id))

  extras <- read_master("master_extras") |>
    filter(.data$column %in% c("winner_woman", "winner_woman_probability"), .data$row_id %in% heads$row_id) |>
    mutate(value = suppressWarnings(as.numeric(.data$value))) |>
    pivot_wider(id_cols = "row_id", names_from = "column", values_from = "value")

  heads <- heads |> left_join(extras, by = "row_id", relationship = "one-to-one")
  stopifnot(all(na.omit(heads$winner_woman) %in% c(0, 1)))
  stopifnot(all(na.omit(heads$winner_woman_probability) >= 0 & na.omit(heads$winner_woman_probability) <= 1))

  uncertain <- str_detect(coalesce(heads$quality_flags, ""), "gender_not_stated|reservation_source_conflict")
  heads <- heads |>
    mutate(
      quota = if_else(uncertain, NA_integer_, .data$reserved_woman),
      is_by = coalesce(tolower(.data$election_type) == "by election", FALSE)
    )

  elec_rows <- heads |>
    group_by(.data$state, .data$year) |>
    summarise(
      record = "election",
      to_year = first(.data$year),
      state_source = paste(sort(unique(na.omit(.data$source_repo))), collapse = "|"),
      gp_head_rows = sum(!.data$is_by),
      by_election_rows = sum(.data$is_by),
      known_reservations = sum(!is.na(.data$quota[!.data$is_by])),
      named_winners = sum(!is.na(.data$winner[!.data$is_by])),
      winner_sex_field = sum(!is.na(.data$winner_woman[!.data$is_by])),
      winner_name_probability = sum(!is.na(.data$winner_woman_probability[!.data$is_by])),
      .groups = "drop"
    ) |>
    select(-"year")
  rows[[length(rows) + 1L]] <- elec_rows

  links <- read_master("supplemental_seat_links") |>
    filter(.data$tier == "gp_head") |>
    mutate(from_year = as.integer(.data$from_year), to_year = as.integer(.data$to_year))

  head_idx <- setNames(seq_len(nrow(heads)), heads$row_id)
  pair_groups <- links |> distinct(.data$state, .data$from_year, .data$to_year)

  trans_rows <- lapply(seq_len(nrow(pair_groups)), function(i) {
    st <- pair_groups$state[i]
    a <- pair_groups$from_year[i]
    b <- pair_groups$to_year[i]
    slug <- gsub(" ", "_", tolower(st))
    pair <- links |> filter(.data$state == st, .data$from_year == a, .data$to_year == b)

    stopifnot(!anyDuplicated(pair$from_row_id), !anyDuplicated(pair$to_row_id))
    stopifnot(all(pair$from_row_id %in% heads$row_id), all(pair$to_row_id %in% heads$row_id))
    prior <- heads[head_idx[pair$from_row_id], ]
    later <- heads[head_idx[pair$to_row_id], ]
    stopifnot(all(prior$year == a & prior$state == slug), all(later$year == b & later$state == slug))

    valid <- !prior$is_by & !later$is_by & coalesce(later$quota == 0L, FALSE)
    arm_stats <- function(val) {
      grp <- later[valid & coalesce(prior$quota == val, FALSE), ]
      list(
        n = nrow(grp),
        sex = sum(!is.na(grp$winner_woman)),
        scores = sum(!is.na(grp$winner_woman_probability)),
        mean_score = if (slug == "haryana" && b %in% c(2005L, 2010L, 2016L)) {
          mean(grp$winner_woman_probability, na.rm = TRUE)
        } else {
          NA_real_
        }
      )
    }
    res <- arm_stats(1L)
    opn <- arm_stats(0L)

    tibble(
      record = "transition",
      state = slug,
      from_year = a,
      to_year = b,
      published_links = nrow(pair),
      prior_reserved_later_without_womens_quota = res$n,
      prior_reserved_sex_field = res$sex,
      prior_reserved_name_scores = res$scores,
      prior_open_later_without_womens_quota = opn$n,
      prior_open_sex_field = opn$sex,
      prior_open_name_scores = opn$scores,
      prior_reserved_mean_name_score = res$mean_score,
      prior_open_mean_name_score = opn$mean_score
    )
  })
  rows[[length(rows) + 1L]] <- bind_rows(trans_rows)
  rows[[length(rows) + 1L]] <- maharashtra_candidates(repo, national$ref)

  col_order <- c(
    "record", "state", "gp_head_rows", "to_year", "state_source", "by_election_rows",
    "known_reservations", "named_winners", "winner_sex_field", "winner_name_probability",
    "from_year", "published_links", "prior_reserved_later_without_womens_quota",
    "prior_reserved_sex_field", "prior_reserved_name_scores",
    "prior_open_later_without_womens_quota", "prior_open_sex_field", "prior_open_name_scores",
    "prior_reserved_mean_name_score", "prior_open_mean_name_score",
    "exact_name_pairs", "ambiguous_endpoint_pairs", "conflicting_quota_pairs",
    "intervening_event_pairs", "intervening_general_pairs", "intervening_by_election_pairs",
    "unresolved_event_order_pairs", "pairs_without_observed_interruption"
  )

  result <- bind_rows(rows) |>
    select(all_of(col_order)) |>
    arrange(.data$state, .data$to_year, .data$record)

  out_fmt <- result |>
    mutate(across(
      c("prior_reserved_mean_name_score", "prior_open_mean_name_score"),
      ~ if_else(is.na(.x), "", sprintf("%.6f", .x))
    ))
  out_path <- here("data/results/rural_coverage.csv")
  write.csv(out_fmt, out_path, row.names = FALSE, na = "", quote = FALSE)
  cli_alert_success("Wrote {nrow(result)} rows to {.path data/results/rural_coverage.csv}")
}

if (sys.nframe() == 0L) main()
