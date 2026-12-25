# Guard and debias top-8 placing probabilities for locked forecasts (citiusdata#67).
#
# WHY THIS EXISTS.
# The locked pre-Games forecast file
# `glasgow2026_entrylist_predictions_20260727T213901.parquet` was generated at
# 2026-07-27T21:39:01 AEST (11:39:01 UTC) -- 2h20m before `peteowen1/citius`
# commit 73ef6a4e (2026-07-27T13:59:23 UTC) fixed the `-1e300` foul-sentinel
# bug in `.rank_desc()`.
#
# Under pre-73ef6a4e `.rank_desc()`, fouled/DNF/NM athletes received
# `key = -1e300 + jitter` where a double's ULP (~1e284) annihilated `jitter` in
# (0, 1e-9). Every fouled athlete therefore tied at rank `K + 1` (K = count of
# clean finishers). Whenever K <= 7 in a field of n > 8 athletes (i.e. at least
# n - 7 fouls), every fouled athlete received rank <= 8, crediting all n
# athletes with a top-8 finish instead of 8 and adding +(n - 8) excess on that
# draw. In fields of 9-12 athletes this pushed sum(p_top8) to 8.001-8.411
# (worst: Men's Decathlon, n = 10, sum = 8.4112).
#
# WHY NOT RE-SIMULATE THE LOCKED FORECAST.
# The Games ended on 2026-08-01 and the model, corpus and calibration have
# evolved since 2026-07-27. Re-running predict_glasgow_entries.R would overwrite
# an immutable pre-Games forecast with post-Games code.
#
# EXACT ANALYTICAL DEBIASING.
# In `simulate_event()`, `foul_prob` is a scalar per event drawn i.i.d. across
# entrants and independent of performance. Comparing pre-73ef6a4e and
# post-73ef6a4e `.rank_desc()` on identical draws:
#   1. Clean finishers (not fouled) receive identical ranks in both versions.
#   2. When K >= 8 (fewer than n - 7 fouls), fouled athletes rank > 8 in both.
#   3. When K <= 7 (M = n - K >= n - 7 fouls), pre-73ef6a4e credits all M
#      fouled athletes with rank <= 8, whereas post-73ef6a4e randomly awards
#      8 - K of the M fouled athletes a top-8 rank -- a total excess of n - 8
#      distributed uniformly over the M fouled athletes.
# Because fouls are exchangeable across all n athletes independent of ability,
# every athlete i in the event carries the exact same expected excess:
#
#   E[p_top8_buggy[i] - p_top8_fixed[i]] = (sum(p_top8_buggy) - 8) / n
#
# This is an exact uniform additive shift, NOT proportional scaling (which
# would bias favourites downward and outsiders upward). Moreover, in any finite
# simulation sample of S draws with C draws having K <= 7, excess = (n - 8)*C/S
# while every athlete has p_top8_buggy[i] >= C/S = excess / (n - 8) > excess/n,
# so subtracting excess/n stays strictly inside (0, 1).
#
# Pure base R: works on both data.table and data.frame with no extra imports.

#' Remove exact pre-73ef6a4e foul-tie excess from `p_top8` per event
#'
#' Idempotent on clean events (fields of size <= `top_n`, or fields where
#' `sum(p_top8)` already equals `min(top_n, n)` within `fix_tol`). Aborts loudly
#' if a table shows a deficit (`sum(p_top8) < target - tol`), non-finite values,
#' out-of-range probabilities, or an excess that would violate `[0, 1]` or
#' `p_top8 >= p_medal` -- those cannot come from the uniform foul-tie bug and
#' must not be papered over.
#'
#' @param dt A `data.table` or `data.frame` with `event_id` and `p_top8`
#'   (or `paste0("p_top", top_n)`).
#' @param top_n Integer placing cutoff (default `8L`).
#' @param tol Tolerance for invariants that must hold without repair.
#' @param fix_tol Minimum positive excess above `top_n` that triggers debiasing.
#' @return Copy of `dt` with debiased `p_top8` and a `data.frame` attribute
#'   `"repaired"` listing each modified event (`event_id`, `n`, `sum_before`,
#'   `sum_after`, `delta`).
citius_debias_foul_tie_top8 <- function(dt, top_n = 8L, tol = 1e-3, fix_tol = 1e-6) {
  top_n <- as.integer(top_n)
  col <- paste0("p_top", top_n)
  if (!is.data.frame(dt) || !nrow(dt)) {
    stop("prediction table is empty -- refusing to pass vacuously")
  }
  if (!"event_id" %in% names(dt)) stop("missing required column: event_id")
  if (!col %in% names(dt)) stop(sprintf("missing required column: %s", col))
  if (anyNA(dt[["event_id"]])) stop("event_id contains NA")

  out <- if (inherits(dt, "data.table") && requireNamespace("data.table", quietly = TRUE)) {
    data.table::copy(dt)
  } else {
    dt
  }

  p_all <- out[[col]]
  if (!is.numeric(p_all) || any(!is.finite(p_all))) {
    stop(sprintf("%s contains non-finite or non-numeric values", col))
  }
  if (any(p_all < -1e-9 | p_all > 1 + 1e-9)) {
    stop(sprintf("%s contains values outside [0, 1]", col))
  }

  has_medal <- "p_medal" %in% names(out) && is.numeric(out[["p_medal"]])
  groups <- split(seq_len(nrow(out)), out[["event_id"]], drop = TRUE)
  repaired_rows <- list()

  for (ev in names(groups)) {
    idx <- groups[[ev]]
    n <- length(idx)
    target <- min(top_n, n)
    p <- p_all[idx]
    s <- sum(p)
    excess <- s - target

    if (excess < -tol) {
      stop(sprintf(
        "%s: sum(%s) = %.6f is below min(%d, %d) = %d (deficit %.6f cannot come from foul ties)",
        ev, col, s, top_n, n, target, -excess
      ))
    }
    if (n <= top_n && abs(excess) > tol) {
      stop(sprintf(
        "%s: sum(%s) = %.6f in a field of %d <= %d (expected %d)",
        ev, col, s, n, top_n, target
      ))
    }

    if (n > top_n && excess > fix_tol) {
      if (excess > (n - top_n) + tol) {
        stop(sprintf(
          "%s: sum(%s) = %.6f exceeds physical foul-tie maximum %d",
          ev, col, s, n
        ))
      }
      delta <- excess / n
      p_new <- p - delta
      if (any(p_new < -1e-6 | p_new > 1 + 1e-6)) {
        stop(sprintf(
          "%s: uniform foul-tie debias (delta = %.6f) pushes %s outside [0, 1] (range [%.6f, %.6f])",
          ev, delta, col, min(p_new), max(p_new)
        ))
      }
      if (has_medal) {
        pm <- out[["p_medal"]][idx]
        fin_m <- is.finite(pm)
        if (any(fin_m) && any(p_new[fin_m] < pm[fin_m] - 1e-6)) {
          stop(sprintf(
            "%s: uniform foul-tie debias (delta = %.6f) pushes %s below p_medal",
            ev, delta, col
          ))
        }
      }
      p_new <- pmin(1, pmax(0, p_new))
      p_all[idx] <- p_new
      repaired_rows[[length(repaired_rows) + 1L]] <- data.frame(
        event_id = ev,
        n = n,
        sum_before = s,
        sum_after = sum(p_new),
        delta = delta,
        stringsAsFactors = FALSE
      )
    }
  }

  if (inherits(out, "data.table") && requireNamespace("data.table", quietly = TRUE)) {
    data.table::set(out, j = col, value = p_all)
  } else {
    out[[col]] <- p_all
  }

  rep_df <- if (length(repaired_rows)) {
    do.call(rbind, repaired_rows)
  } else {
    data.frame(
      event_id = character(0), n = integer(0),
      sum_before = numeric(0), sum_after = numeric(0), delta = numeric(0),
      stringsAsFactors = FALSE
    )
  }
  attr(out, "repaired") <- rep_df
  out
}

#' Assert placing probability sums and monotonicity per event
#'
#' Read-only guard for freshly simulated or post-repair prediction tables.
#' Checks `sum(p_gold) == 1`, `sum(p_medal) == min(3, n)`, and
#' `sum(p_top8) == min(top_n, n)` (for whichever columns are in `cols`), plus
#' `[0, 1]` bounds and `p_gold <= p_medal <= p_top8`.
#'
#' @param dt A `data.table` or `data.frame` with `event_id` and probability cols.
#' @param top_n Integer placing cutoff (default `8L`).
#' @param tol Maximum allowed deviation of an event sum from its exact target.
#' @param cols Character vector of placing columns to check (defaults to all
#'   present among `p_gold`, `p_medal`, `paste0("p_top", top_n)`).
#' @return Invisibly `TRUE`; stops on the first violation.
citius_assert_placing_sums <- function(dt, top_n = 8L, tol = 1e-3, cols = NULL) {
  top_n <- as.integer(top_n)
  top_col <- paste0("p_top", top_n)
  if (!is.data.frame(dt) || !nrow(dt)) {
    stop("prediction table is empty -- placing-sum guard cannot pass vacuously")
  }
  if (!"event_id" %in% names(dt) || anyNA(dt[["event_id"]])) {
    stop("event_id is missing or contains NA")
  }

  known <- c("p_gold", "p_medal", top_col)
  if (is.null(cols)) {
    cols <- intersect(known, names(dt))
  } else {
    miss <- setdiff(cols, names(dt))
    if (length(miss)) stop(sprintf("missing required column(s): %s", paste(miss, collapse = ", ")))
  }
  if (!length(cols)) stop("no placing probability columns found to check")

  targets <- stats::setNames(c(1L, 3L, top_n), known)
  for (col in cols) {
    v <- dt[[col]]
    if (!is.numeric(v) || any(!is.finite(v))) {
      stop(sprintf("%s contains non-finite or non-numeric values", col))
    }
    if (any(v < -1e-9 | v > 1 + 1e-9)) {
      stop(sprintf("%s contains values outside [0, 1]", col))
    }
  }

  groups <- split(seq_len(nrow(dt)), dt[["event_id"]], drop = TRUE)
  bad <- character(0)
  for (ev in names(groups)) {
    idx <- groups[[ev]]
    n <- length(idx)
    for (col in cols) {
      want <- min(targets[[col]], n)
      got <- sum(dt[[col]][idx])
      if (abs(got - want) > tol) {
        bad <- c(bad, sprintf("%s %s: sum=%.6f, expected %d (n=%d)", ev, col, got, want, n))
      }
    }
    if (all(c("p_gold", "p_medal") %in% cols) &&
        any(dt[["p_gold"]][idx] > dt[["p_medal"]][idx] + 1e-6)) {
      bad <- c(bad, sprintf("%s: p_gold exceeds p_medal", ev))
    }
    if (all(c("p_medal", top_col) %in% cols) &&
        any(dt[["p_medal"]][idx] > dt[[top_col]][idx] + 1e-6)) {
      bad <- c(bad, sprintf("%s: p_medal exceeds %s", ev, top_col))
    }
  }
  if (length(bad)) {
    stop(sprintf(
      "placing-probability invariant failed on %d check(s):\n  %s",
      length(bad), paste(utils::head(bad, 10L), collapse = "\n  ")
    ))
  }
  invisible(TRUE)
}
