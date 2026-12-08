# Shared cross-election pooling and 4-wave persistence panel loaders.

# 1. Cross-wave geographic clustering and influence-score pooling --------------

pool_geography <- function(data, state, year, level) {
  district <- data[[paste0(if (state == "raj") "district_std_" else "district_name_canonical_", year)]]
  if (level == "district") return(tolower(district))
  block <- data[[paste0(if (state == "raj") "samiti_std_" else "block_name_canonical_", year)]]
  ifelse(is.na(district) | is.na(block), NA_character_, tolower(paste(district, block, sep = "_")))
}

# Places joined by any seat link share one cluster, so a district carved out of
# several others (Pratapgarh, 2008) clusters with all of them. A cluster takes
# the name no link leads away from, the latest spelling of a renamed place.
pool_aliases <- function(edges) {
  edges <- unique(edges[complete.cases(edges), ])
  nodes <- sort(unique(c(edges$old, edges$new)))
  group <- setNames(seq_along(nodes), nodes)

  repeat {
    updated <- group
    for (k in seq_len(nrow(edges))) {
      updated[c(edges$old[k], edges$new[k])] <- min(updated[c(edges$old[k], edges$new[k])])
    }
    if (identical(updated, group)) break
    group <- updated
  }

  renamed <- edges$old[edges$old != edges$new]
  canonical <- vapply(split(nodes, group), \(members) {
    final <- setdiff(members, renamed)
    if (length(final)) final[1L] else members[1L]
  }, character(1))

  data.frame(original = nodes, canonical = unname(canonical[as.character(group)]))
}

load_pool_panels <- function() {
  panels    <- list()
  geography <- list()
  overlap   <- list()

  for (state in c("raj", "up")) {
    periods <- c("05_10", "10_15", if (state == "raj") "15_20" else "15_21")
    years   <- c(2005L, 2010L, 2015L, if (state == "raj") 2020L else 2021L)

    raw <- lapply(periods, \(period) {
      read_analysis_parquet(election_panel_path(state, paste0(state, "_", period, ".parquet")))
    })

    maps <- setNames(
      lapply(c("block", "district"), \(level) {
        edges <- dplyr::bind_rows(lapply(seq_along(raw), \(j) {
          pairs <- unique(data.frame(
            old = pool_geography(raw[[j]], state, years[j], level),
            new = pool_geography(raw[[j]], state, years[j + 1L], level)
          ))
          pairs[complete.cases(pairs), ]
        }))
        pool_aliases(edges)
      }),
      c("block", "district")
    )

    for (level in names(maps)) {
      geography[[paste(state, level)]] <- dplyr::mutate(maps[[level]], state = state, level = level)
    }

    for (j in seq_along(raw)) {
      data  <- raw[[j]]
      year  <- years[j + 1L]
      block <- data[[paste0(if (state == "raj") "dist_samiti_" else "dist_block_", year)]]

      d <- data.frame(
        y          = data[[paste0("female_winner_", year)]],
        x          = data[[paste0("treat_", years[j])]],
        open       = data[[paste0("treat_", year)]] == 0,
        block      = block,
        prior_id   = data[[paste0(if (state == "raj") "source_id_" else "key_", years[j])]],
        outcome_id = data[[paste0(if (state == "raj") "source_id_" else "key_", year)]]
      )

      for (level in names(maps)) {
        key <- pool_geography(data, state, year, level)
        d[[paste0("cluster_", level)]] <- paste(
          state,
          maps[[level]]$canonical[match(key, maps[[level]]$original)],
          sep = ":"
        )
        stopifnot(all(!is.na(maps[[level]]$canonical[match(key[!is.na(key)], maps[[level]]$original)])))
      }

      d <- d[which(d$open & complete.cases(d[, c("y", "x", "block")])), ]
      stopifnot(
        !anyDuplicated(d$outcome_id),
        !anyDuplicated(d$prior_id),
        dplyr::n_distinct(d$block) == dplyr::n_distinct(d$cluster_block),
        !any(grepl(":NA$", d$cluster_block)),
        !any(grepl(":NA$", d$cluster_district))
      )

      d$state      <- state
      d$period     <- periods[j]
      d$comparison <- paste(state, periods[j], sep = "_")
      panels[[d$comparison[1L]]] <- d
    }

    for (j in 1:2) {
      a      <- panels[[paste(state, periods[j], sep = "_")]]
      b      <- panels[[paste(state, periods[j + 1L], sep = "_")]]
      shared <- match(a$outcome_id, b$prior_id)
      keep   <- !is.na(shared)
      stopifnot(
        all(a$cluster_block[keep] == b$cluster_block[shared[keep]]),
        all(a$cluster_district[keep] == b$cluster_district[shared[keep]])
      )
      overlap[[paste(state, j)]] <- data.frame(
        state      = state,
        first      = periods[j],
        second     = periods[j + 1L],
        shared_gps = sum(keep)
      )
    }
  }

  list(panels = panels, geography = dplyr::bind_rows(geography), overlap = dplyr::bind_rows(overlap))
}

pool_joint_scores <- function(panels, level = "block") {
  cluster      <- paste0("cluster_", level)
  all_clusters <- sort(unique(unlist(lapply(panels, `[[`, cluster))))
  scores       <- matrix(0, length(all_clusters), length(panels), dimnames = list(all_clusters, names(panels)))
  rows         <- list()

  for (id in names(panels)) {
    d   <- panels[[id]]
    fit <- fixest::feols(
      y ~ x | block,
      d,
      vcov     = as.formula(paste("~", cluster)),
      ssc      = MODEL_SSC,
      fixef.rm = "none",
      demeaned = TRUE
    )

    x         <- drop(fit$X_demeaned)
    influence <- x * stats::residuals(fit) / sum(x^2)
    grouped   <- rowsum(influence, d[[cluster]], reorder = TRUE)
    # Equation-specific finite-sample corrections preserve the original marginal SEs.
    correction <- unname(fixest::se(fit)["x"]) / sqrt(sum(grouped^2))
    scores[rownames(grouped), id] <- grouped[, 1L] * correction

    rows[[id]] <- data.frame(
      comparison     = id,
      state          = d$state[1L],
      period         = d$period[1L],
      estimate       = unname(stats::coef(fit)["x"]),
      standard_error = unname(fixest::se(fit)["x"]),
      n              = nrow(d),
      clusters       = dplyr::n_distinct(d[[cluster]]),
      control_mean   = mean(d$y[d$x == 0]),
      correction     = correction
    )
  }

  list(estimates = dplyr::bind_rows(rows), scores = scores, covariance = crossprod(scores))
}

pool_weights <- function(estimates, keep = rep(TRUE, nrow(estimates))) {
  w      <- numeric(nrow(estimates))
  states <- unique(estimates$state[keep])
  for (state in states) {
    selected    <- keep & estimates$state == state
    w[selected] <- 1 / length(states) / sum(selected)
  }
  w
}

pool_summary <- function(joint, weights, specification) {
  stopifnot(all(weights >= 0), abs(sum(weights) - 1) < 1e-12)
  estimate       <- sum(weights * joint$estimates$estimate)
  standard_error <- sqrt(drop(crossprod(weights, joint$covariance %*% weights)))
  df             <- min(joint$estimates$clusters[weights > 0]) - 1L

  data.frame(
    specification  = specification,
    estimate       = estimate,
    standard_error = standard_error,
    conf_low       = estimate - stats::qt(0.975, df) * standard_error,
    conf_high      = estimate + stats::qt(0.975, df) * standard_error,
    df             = df,
    control_mean   = sum(weights * joint$estimates$control_mean)
  )
}

# 2. 4-wave persistence panel specs and loader ---------------------------------

persistence_specs <- tibble::tribble(
  ~profile,           ~history, ~first_index, ~label,
  "quota2005",        "1000",   2L,           "Quota in 2005",
  "quota2010",        "0100",   3L,           "Quota in 2010; open in 2005",
  "quota2005and2010", "1100",   3L,           "Quotas in 2005 and 2010"
)

load_persistence_panel <- function(state) {
  years <- c(2005L, 2010L, 2015L, if (state == "raj") 2020L else 2021L)
  file  <- paste0(state, if (state == "raj") "_05_20.parquet" else "_05_21.parquet")
  raw   <- read_analysis_parquet(election_panel_path(state, file))

  id <- if (state == "raj") raw$source_id_2005 else raw$gp_id
  block <- if (state == "raj") {
    dplyr::if_else(
      is.na(raw$district_std_2005) | is.na(raw$samiti_std_2005),
      NA_character_,
      paste(raw$district_std_2005, raw$samiti_std_2005, sep = "::")
    )
  } else {
    raw$dist_block_2005
  }

  d <- tibble::tibble(id = as.character(id), block = block)
  for (j in seq_along(years)) {
    d[[paste0("q", j)]] <- raw[[paste0("treat_", years[j])]]
    d[[paste0("y", j)]] <- raw[[paste0("female_winner_", years[j])]]
  }

  stopifnot(
    !anyDuplicated(d$id),
    !anyNA(d$id),
    !anyNA(d$block),
    all(unlist(d[paste0("q", 1:4)]) %in% 0:1),
    all(is.na(unlist(d[paste0("y", 1:4)])) | unlist(d[paste0("y", 1:4)]) %in% 0:1)
  )

  d$history <- do.call(paste0, d[paste0("q", 1:4)])
  list(data = d, years = years)
}
